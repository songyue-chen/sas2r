test_that("inconclusive focused reviews cannot weaken clean helper consumers", {
  for (verdict in c("review_unavailable", "repair_required")) {
    fx <- repair_workflow_fixture(n = 2L, failures = integer())
    fx$state <- stage_workflow_revision(fx$state, "p01",
      sub("x$value + 1", "sas_sum(x$value, 1)", fx$fixed$p01, fixed = TRUE),
      "reviewed_no_material_finding")
    fx$state <- stage_workflow_revision(fx$state, "p02", "x <- lib_read('raw', 'input')",
                                      "reviewed_no_material_finding")
    ref <- file.path(fx$root, "reference.rds")
    saveRDS(data.frame(id = 1:2, value = 91:92), ref)
    fx$state$comparison_rules <- list(references = list(work.out1 = ref))
    old_path <- fx$state$runtime$helpers
    helper <- 'sas_sum <- function(...) 99'
    fx$state$fixer_llm <- recording_fixer(function(req) valid_program_fix_response(
      code = fx$fixed$p02, bundle_helper_patch = list(path = "sas2r-helpers.R",
        content = helper, reason = "repair helper")))
    fx$state$reviewer_llm <- recording_reviewer(function(req) {
      text <- paste(vapply(req$messages, function(m) as.character(m$content), ""), collapse = "\n")
      if (grepl("Focused source review", text, fixed = TRUE))
        return(valid_program_review_response(verdict = verdict))
      if (req$component_id == "p01") return(material_review_response(
        sas_evidence = "value = value + 1", r_evidence = "shared sum helper replaces the source addition with 99"))
      valid_program_review_response()
    })
    result <- run_bundle_pipeline(fx$state)
    expect_identical(result$runtime$helpers, old_path)
    expect_identical(result$selected_attempt$attempt_id, "bundle_attempt_001")
    expect_identical(component_review_verdict(result$histories$p01), "reviewed_no_material_finding")
    events <- current_component_evidence(result$histories$p01)$events
    focused <- Filter(function(x) identical(x$type, "source_mismatch_review"), events)
    # A repair verdict beside no finding is not an answer: it is sent back
    # and, repeated, recorded as a review that did not come about.
    expect_identical(focused[[1L]]$verdict, "review_unavailable")
    expect_length(result$diagnostics$rejected_repairs, 1L)
    rejected <- result$diagnostics$rejected_repairs[[1L]]$revisions$p01
    rejection <- Filter(function(x) identical(x$type, "repair_rejected"), events)[[1L]]
    expect_identical(rejected$evidence_revision_id, rejection$candidate_revision_id)
    expect_identical(rejected$artifact_revision_id, rejection$candidate_artifact_revision_id)
    expect_true(file.exists(rejected$r_path))
  }
})

# Rebuild ordinary source bindings after a project edit, as generation does.
edited_repair_workflow <- function(fx, ids = fx$ids) {
  project <- sas_project(fx$root, config = fx$state$config)
  state <- new_migration_state(project, fx$state$paths$root, config = fx$state$config)
  for (cid in ids) {
    rev <- fx$state$selected_revisions[[cid]]
    b <- rev$binding
    sas <- component_source_text(state$graph, cid)
    b <- new_component_binding(migration_hash(sas), b$r_hash, b$helper_hash,
                               b$prompt_skill_hash, b$dependency_closure_hash)
    rev$binding <- rev$contract$binding <- b
    rev$contract$sas_text <- sas
    state$selected_revisions[[cid]] <- rev
    state$histories[[cid]] <- record_completed_review(new_component_evidence_history(cid, b))
  }
  state$output_contracts <- infer_output_contracts(project,
    overrides = list(datasets = paste0("work.out", as.integer(sub("p", "", ids)))))
  state
}

test_that("saved selections can be replaced after source edits and removals", {
  fx <- repair_workflow_fixture(n = 2L, failures = integer())
  first <- run_bundle_attempt(fx$state, sequence = 1L)
  before <- assess_final_outputs(fx$state$output_contracts, first, fx$state$graph, fx$state$histories)
  select_attempt(fx$state$paths, first, before)
  writeLines(c('libname extra "x";', component_source_text(fx$state$graph, "p01")),
             file.path(fx$root, "p01.sas"))
  edited <- edited_repair_workflow(fx)
  second <- run_bundle_attempt(edited, sequence = 2L)
  after <- assess_final_outputs(edited$output_contracts, second, edited$graph, edited$histories)
  expect_false(identical(first$population_checks$p02[[1L]]$unit_id,
                         second$population_checks$p02[[1L]]$unit_id))
  expect_identical(select_attempt(edited$paths, second, after)$attempt_id, "bundle_attempt_002")
  unlink(file.path(fx$root, "p02.sas"))
  removed <- edited_repair_workflow(fx, "p01")
  third <- run_bundle_attempt(removed, sequence = 3L)
  final <- assess_final_outputs(removed$output_contracts, third, removed$graph, removed$histories)
  expect_identical(select_attempt(removed$paths, third, final)$attempt_id, "bundle_attempt_003")
})

test_that("new findings on identical saved code update its evidence after JSON reload", {
  fx <- repair_workflow_fixture(n = 1L, failures = integer(), value_errors = 1L)
  attempt <- run_bundle_attempt(fx$state, sequence = 1L)
  assessment <- assess_final_outputs(fx$state$output_contracts, attempt, fx$state$graph, fx$state$histories)
  select_attempt(fx$state$paths, attempt, assessment)
  h <- record_completed_review(fx$state$histories$p01, verdict = "repair_required",
    findings = list(list(severity = "material", sas_evidence = "value = value + 1", r_evidence = "value + 9")))
  after <- assess_final_outputs(fx$state$output_contracts, attempt, fx$state$graph, list(p01 = h))
  selected <- select_attempt(fx$state$paths, attempt, after)
  expect_identical(component_review_verdict(selected$assessment$evidence_histories$p01), "repair_required")
})

test_that("a missing generated intermediate is repaired at its declared writer", {
  fx <- repair_workflow_fixture(n = 2L, failures = integer(), chain = TRUE)
  fx$state <- stage_workflow_revision(fx$state, "p01",
    sub("'out1'", "'out_one'", fx$fixed$p01, fixed = TRUE), "reviewed_no_material_finding")
  fx$state$output_contracts <- infer_output_contracts(fx$state$project,
    overrides = list(datasets = "work.out2"))
  result <- run_bundle_pipeline(fx$state)
  expect_identical(vapply(result$repairs, `[[`, "", "component_id"), "p01")
  expect_identical(result$selected_revisions$p01$r_code, fx$fixed$p01)
  expect_identical(result$status, "migration_ready")
  request <- fx$state$fixer_llm$requests()[[1L]]
  text <- paste(vapply(request$messages, function(m) as.character(m$content), ""), collapse = "\n")
  expect_match(text, "work.out1", fixed = TRUE)
})

test_that("a reader lookup failure cannot blame an already recorded producer output", {
  fx <- repair_workflow_fixture(n = 2L, failures = integer(), chain = TRUE)
  fx$state <- stage_workflow_revision(fx$state, "p02", paste(
    "sas2r_libname_assign('work', 'wrong-folder')", fx$fixed$p02, sep = "\n"), "reviewed_no_material_finding")
  result <- run_bundle_pipeline(fx$state)
  expect_identical(vapply(result$repairs, `[[`, "", "component_id"), "p02")
  expect_identical(result$selected_revisions$p01$r_code, fx$fixed$p01)
  expect_identical(result$status, "migration_ready")
  request <- fx$state$fixer_llm$requests()[[1L]]
  text <- paste(vapply(request$messages, function(m) as.character(m$content), ""), collapse = "\n")
  expect_match(text, "attempt recorded work/out1.rds", fixed = TRUE)
  expect_match(text, "reader", fixed = TRUE)
})

test_that("an unresolved upstream reference cannot hide a downstream source defect", {
  fx <- repair_workflow_fixture(n = 2L, failures = integer(), chain = TRUE, value_errors = 2L)
  ref <- file.path(fx$root, "reference.rds")
  saveRDS(data.frame(id = 1:3, value = 90:92), ref)
  fx$state$comparison_rules <- list(references = list(work.out1 = ref, work.out2 = ref))
  fx$state$reviewer_llm <- recording_reviewer(function(req) {
    text <- paste(vapply(req$messages, function(m) as.character(m$content), ""), collapse = "\n")
    if (req$component_id == "p02" && grepl("value + 9", text, fixed = TRUE))
      material_review_response(sas_evidence = "value = value + 1", r_evidence = "value + 9")
    else valid_program_review_response()
  })
  result <- run_bundle_pipeline(fx$state)
  expect_identical(vapply(result$repairs, `[[`, "", "component_id"), "p02")
  expect_identical(result$selected_revisions$p01$r_code, fx$fixed$p01)
  expect_identical(result$selected_revisions$p02$r_code, fx$fixed$p02)
  expect_identical(result$status, "blocked")
})

test_that("all missing artifacts from one writer reach one repair request", {
  fx <- repair_workflow_fixture(n = 1L, failures = integer())
  writeLines("data work.out1 work.out2; set raw.input; value=value+1; run;", file.path(fx$root, "p01.sas"))
  state <- edited_repair_workflow(fx)
  state$output_contracts <- infer_output_contracts(state$project,
    overrides = list(datasets = c("work.out1", "work.out2")))
  state <- stage_workflow_revision(state, "p01", "x <- lib_read('raw', 'input')", "reviewed_no_material_finding")
  attempt <- run_bundle_attempt(state, sequence = 1L)
  assessment <- assess_final_outputs(state$output_contracts, attempt, state$graph, state$histories)
  queue <- bundle_repair_queue(state, attempt, assessment, list(failures = list()))
  expect_length(queue$p01$checks$errors, 2L)
  expect_match(queue$p01$checks$check_id, "artifact:work.out1", fixed = TRUE)
  expect_match(queue$p01$checks$check_id, "artifact:work.out2", fixed = TRUE)
})

test_that("focused-review reassessment reuses immutable target observations", {
  fx <- repair_workflow_fixture(n = 1L, failures = integer())
  ref <- file.path(fx$root, "reference.rds")
  saveRDS(data.frame(id = 1:2, value = 90:91), ref)
  fx$state$comparison_rules <- list(references = list(work.out1 = ref))
  calls <- 0L
  original <- assess_dataset_target
  local_mocked_bindings(assess_dataset_target = function(...) { calls <<- calls + 1L; original(...) })
  result <- run_bundle_pipeline(fx$state)
  expect_equal(calls, 1L)
  expect_identical(result$status, "blocked")
})

mismatch_workflow <- function(n, chain = FALSE, envir = parent.frame()) {
  fx <- repair_workflow_fixture(n, failures = integer(), chain = chain, envir = envir)
  ref <- file.path(fx$root, "reference.rds")
  saveRDS(data.frame(id = 1:3, value = 91:93), ref)
  fx$state$comparison_rules <- list(references = stats::setNames(
    rep(list(ref), n), paste0("work.out", seq_len(n))))
  fx$state
}

review_timeout <- function() {
  stop(structure(list(message = "\033[33mTimeout\033[39m reading /api/review"),
    class = c("sas2r_llm_timeout", "error", "condition")))
}

test_that("failed mismatch reviews are visible and retried on resume, completed ones are reused", {
  withr::local_options(sas2r.agent_backoff_base = 0)
  state <- mismatch_workflow(2L)
  state$reviewer_llm <- recording_reviewer(function(req) {
    if (req$component_id == "p02") review_timeout()
    valid_program_review_response()
  })
  fingerprint <- migration_resume_fingerprint(state)
  result <- run_bundle_pipeline(state)
  write_migration_report(result)
  report <- jsonlite::read_json(result$paths$report_json)
  expect_match(report$status_reason, "no_source_grounded_repair.*unavailable.*p02")
  expect_true(any(grepl("mismatch review unavailable.*p02", unlist(report$outcome$details))))
  expect_null(report$diagnostics$agent_degraded)
  expect_identical(report$component_evidence$p02$review_status, "reviewed_no_material_finding")
  expect_identical(report$component_evidence$p02$review_observations[[1]]$reason,
    "Timeout reading /api/review")
  failed <- report$diagnostics$source_mismatch_review_unavailable$p02
  expect_identical(failed$attempt_id, "bundle_attempt_001")
  expect_identical(failed$targets, "work.out2")
  expect_identical(failed$reason, "Timeout reading /api/review")
  expect_false(any(grepl("\\u001b", readLines(file.path(state$paths$logs, "llm_log.jsonl")), fixed = TRUE)))

  write_migration_checkpoint(result, fingerprint)
  fresh <- new_migration_state(state$project, state$paths$root, config = state$config)
  fresh$output_contracts <- state$output_contracts
  fresh$comparison_rules <- state$comparison_rules
  fresh$fixer_llm <- state$fixer_llm
  seen <- character()
  fresh$reviewer_llm <- recording_reviewer(function(req) {
    seen <<- c(seen, req$component_id)
    valid_program_review_response()
  })
  recovered <- run_bundle_pipeline(restore_migration_checkpoint(fresh, fingerprint))
  expect_identical(seen, "p02")
  expect_false(grepl("upstream_failed_columns", fresh$reviewer_llm$requests()[[1]]$messages[[2]]$content))
  expect_length(recovered$diagnostics$source_mismatch_review_unavailable, 0L)
  expect_identical(recovered$status_reason, "no_source_grounded_repair")
})

test_that("consecutive provider failures stop the pass and identify skipped reviews", {
  withr::local_options(sas2r.agent_backoff_base = 0, sas2r.agent_transient_retry_limit = 0L)
  state <- mismatch_workflow(3L)
  state$reviewer_llm <- recording_reviewer(function(req) review_timeout())
  result <- run_bundle_pipeline(state)
  expect_length(state$reviewer_llm$requests(), 2L)
  expect_identical(result$diagnostics$stop_reason, "source_mismatch_review_unavailable")
  expect_false(grepl("no_source_grounded_repair", result$status_reason))
  failed <- result$diagnostics$source_mismatch_review_unavailable
  expect_named(failed, c("p01", "p02", "p03"))
  expect_false(failed$p02$skipped)
  expect_true(failed$p03$skipped)
  expect_match(failed$p03$reason, "Skipped.*provider")
  expect_identical(failed$p03$targets, "work.out3")
})

test_that("one prolonged transport outage stops the remaining mismatch requests", {
  state <- mismatch_workflow(2L)
  calls <- 0L
  local_mocked_bindings(run_agent = function(...) {
    calls <<- calls + 1L
    list(status = "timed_out", failure_seconds = 620,
      error = list(class = "sas2r_llm_timeout", message = "provider timed out"))
  })
  result <- run_bundle_pipeline(state)
  expect_identical(calls, 1L)
  failed <- result$diagnostics$source_mismatch_review_unavailable
  expect_false(failed$p01$skipped)
  expect_true(failed$p02$skipped)
})

test_that("a prolonged thrown timeout also stops further mismatch reviews", {
  state <- mismatch_workflow(2L)
  attempt <- run_bundle_attempt(state, sequence = 1L)
  assessment <- assess_final_outputs(state$output_contracts, attempt, state$graph,
    state$histories, state$comparison_rules)
  elapsed <- 0
  review <- review_bundle_mismatches
  environment(review) <- list2env(list(
    proc.time = function() c(elapsed = elapsed),
    review_program_revision = function(...) {
      elapsed <<- elapsed + 900
      review_timeout()
    }
  ), parent = environment(review))
  result <- review(state, attempt, assessment, 0L)
  failed <- result$diagnostics$source_mismatch_review_unavailable
  expect_identical(failed$p01$reason, "Timeout reading /api/review")
  expect_true(failed$p02$skipped)
  expect_identical(elapsed, 900)
})

test_that("inconclusive model answers do not trigger a provider outage", {
  state <- mismatch_workflow(3L)
  state$reviewer_llm <- recording_reviewer(function(req)
    valid_program_review_response(verdict = "review_unavailable"))
  result <- run_bundle_pipeline(state)
  expect_length(state$reviewer_llm$requests(), 3L)
  expect_identical(result$diagnostics$stop_reason, "source_mismatch_review_unavailable")
})

test_that("upstream comparison patterns inform but do not suppress downstream investigations", {
  state <- mismatch_workflow(2L, chain = TRUE)
  attempt <- run_bundle_attempt(state, sequence = 1L)
  assessment <- assess_final_outputs(state$output_contracts, attempt, state$graph,
    state$histories, state$comparison_rules)
  reviewed <- review_bundle_mismatches(state, attempt, assessment, 0L)
  requests <- state$reviewer_llm$requests()
  expect_length(requests, 2L)
  text <- requests[[2L]]$messages[[2L]]$content
  expect_match(text, 'upstream_failed_columns.*work[.]out1.*value')
  expect_false(grepl("reference.rds", text, fixed = TRUE))
  assessment$targets$work.out1$differences$digest$vars$var <- "flag"
  changed <- review_bundle_mismatches(reviewed, attempt, assessment, 0L)
  events <- Filter(function(x) identical(x$type, "source_mismatch_review"),
    current_component_evidence(changed$histories$p02)$events)
  expect_length(unique(vapply(events, `[[`, "", "context_key")), 2L)
})
