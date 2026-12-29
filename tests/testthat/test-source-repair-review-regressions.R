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
