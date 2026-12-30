runtime_callee_fixture <- function(caller_fault = FALSE, nested = FALSE, source_abort = FALSE,
                                   fault = NULL, with_h = FALSE, bad_column = FALSE, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "macros"))
  writeLines(if (nested) '%wrapper(label=Sensor reading);' else '%empty_frame(label=Sensor reading);',
    file.path(root, "main.sas"))
  if (nested) writeLines("%macro wrapper(label=); %empty_frame(label=&label); %mend;",
    file.path(root, "macros", "wrapper.sas"))
  writeLines(c("%macro empty_frame(label=);", "data work.empty_frame;",
    'attrib measure label="&label" length=8;', "if 0;", "run;", "%mend;"),
    file.path(root, "macros", "empty_frame.sas"))
  if (source_abort) writeLines("%macro empty_frame(label=); %abort cancel; %mend;",
    file.path(root, "macros", "empty_frame.sas"))
  if (bad_column) {
    writeLines("%empty_frame(column=measure);", file.path(root, "main.sas"))
    writeLines(c("%macro empty_frame(column=);", "data work.empty_frame;",
      "length measure 8; keep &column; if 0; run;", "%mend;"), file.path(root, "macros", "empty_frame.sas"))
  }
  if (with_h) {
    writeLines("%macro h(); %put Synthetic helper; %mend;", file.path(root, "macros", "h.sas"))
    writeLines(c("%h();", readLines(file.path(root, "main.sas"))), file.path(root, "main.sas"))
  }
  project <- sas_project(file.path(root, "main.sas"),
    config = list(macro_search_path = file.path(root, "macros")))
  state <- new_migration_state(project, file.path(root, "migration"))
  correct <- paste(c('empty_frame <- function(label = "") {',
    "  x <- data.frame(measure = numeric())",
    '  attr(x$measure, "label") <- label',
    '  lib_write(x, "work", "empty_frame")', "}"), collapse = "\n")
  fault <- fault %||% 'if (grepl("[\\\\r\\\\n]", label)) stop(paste0("record", "_value_", 77123))'
  faulty <- sub("  x <-", paste0("  ", fault, "\n  x <-"), correct, fixed = TRUE)
  fixed <- list(macro__empty_frame = correct, main = 'empty_frame(label = "Sensor reading")')
  if (bad_column) {
    fixed$main <- 'empty_frame(column = "measure")'
    fixed$macro__empty_frame <- paste('empty_frame <- function(column = "") {',
      '  x <- data.frame(measure = numeric())',
      '  x <- dplyr::select(x, dplyr::all_of(column))',
      '  lib_write(x, "work", "empty_frame")', '}', sep = "\n")
  }
  if (source_abort) fixed$macro__empty_frame <- 'empty_frame <- function(label = "") stop("Source-required abort")'
  if (nested) {
    fixed$macro__wrapper <- 'wrapper <- function(label = "") empty_frame(label = label)'
    fixed$main <- 'wrapper(label = "Sensor reading")'
  }
  if (with_h) {
    fixed$macro__h <- "h <- function() invisible(NULL)"
    fixed$main <- paste("h()", fixed$main, sep = "\n")
  }
  code <- fixed
  if (bad_column) {
    code$main <- 'empty_frame(column = "bad_col")'
  } else if (caller_fault) {
    code$main <- 'empty_frame(label = "Sensor reading", extra = 1)'
  } else if (!source_abort) code$macro__empty_frame <- faulty
  for (cid in names(code)) {
    path <- file.path(root, paste0(cid, ".R"))
    writeLines(code[[cid]], path)
    sas <- component_source_text(state$graph, cid)
    binding <- new_component_binding(migration_hash(sas), migration_hash(code[[cid]]),
      migration_hash("helpers"), migration_hash("review"), migration_hash("closure"))
    macro <- component_macro_contract(project, state$graph, cid)
    staged <- if (isTRUE(macro$standalone)) paste0("R/macros/", macro$name, ".R") else paste0(cid, ".R")
    state$selected_revisions[[cid]] <- list(component_id = cid, revision_id = "r1",
      r_code = code[[cid]], r_path = path, staged_file = staged, binding = binding,
      contract = list(component_id = cid, staged_file = staged,
        sas_text = sas, binding = binding, macro_contract = macro))
    state$histories[[cid]] <- record_completed_review(new_component_evidence_history(cid, binding))
  }
  state$output_contracts <- infer_output_contracts(project, overrides = list(datasets = "work.empty_frame"))
  state$reviewer_llm <- recording_reviewer(function(req) {
    text <- request_task_text(req)
    if (req$component_id == "macro__empty_frame" && grepl(fault, text, fixed = TRUE))
      return(material_review_response(sas_evidence = 'attrib measure label="&label"; if 0;',
        r_evidence = paste('This R operation prevents the source-required empty dataset:', fault),
        affected_outputs = "work.empty_frame"))
    valid_program_review_response()
  })
  state$fixer_llm <- recording_fixer(function(req) valid_program_fix_response(fixed[[req$component_id]]))
  list(state = state, fixed = fixed, root = root)
}

test_that("a macro call reported by R needs deeper live frames before deferring its caller", {
  fx <- runtime_callee_fixture(fault = 'dplyr::filter(data.frame(x = 1), .data[[.env$label]] > 0)')
  state <- fx$state
  frames <- c("eval", "empty_frame", "filter.data.frame", "dplyr_quosures", "quos")
  defer <- function(call = fx$fixed$main, stack = frames, message = "object '.env' not found") {
    state$selected_revisions$main$r_code <- call
    smoke <- list(failed_callee_component_id = "macro__empty_frame",
      condition = list(call = call, call_names = stack, message = message))
    smoke_failure_in_callee(state, "main", smoke)
  }
  expect_true(defer())
  expect_false(defer(stack = NULL))
  expect_false(defer(stack = c("eval", "empty_frame")))
  expect_false(defer(stack = c(frames, "empty_frame")))
  expect_false(defer("empty_frame(extra = 1)", "eval", "unused argument (extra = 1)"))
  expect_false(defer("empty_frame(missing_arg)", message = "object 'missing_arg' not found"))
  expect_false(defer('sqrt("shared")'))
  state$selected_revisions$macro__empty_frame$r_code <- "empty_frame <- function(label) tolower(label)"
  expect_false(defer("empty_frame()", c("eval", "empty_frame", "tolower"),
    'argument "label" is missing, with no default'))
  state <- fx$state
  state$max_bundle_repairs_per_component <- 1L
  state$diagnostics$bundle_repair$repair_counts <- list(main = 1L)
  expect_false(defer())
})

test_that("a crash inside a macro waits for bundle review without spending a caller repair", {
  skip_if_not_installed("dplyr")
  # A previously selected macro can predate the qualified pronoun lint.
  fx <- runtime_callee_fixture(fault = 'dplyr::filter(data.frame(x = 1), dplyr::.data[["x"]] > 0)')
  state <- process_program_component(fx$state, "main")
  smoke <- state$selected_revisions$main$smoke
  expect_false(smoke$passed)
  expect_false(smoke$deferred)
  expect_identical(smoke$failed_callee_component_id, "macro__empty_frame")
  expect_true(smoke$deferred_callee_diagnosis)
  expect_equal(state$repair_counts$main %||% 0L, 0L)
  expect_length(state$fixer_llm$requests(), 0L)
  expect_identical(package_bug_evidence(state, NULL, "Translation")[[1L]]$facts$kind, "data_mask_pronoun")
  result <- run_bundle_pipeline(state, max_bundle_repair_rounds = 1L)
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "macro__empty_frame")
  expect_identical(result$selected_revisions$main$r_code, fx$fixed$main)
  expect_true(result$attempt$passed)
  expect_length(state$fixer_llm$requests(), 1L)
  prompts <- vapply(state$reviewer_llm$requests(), request_task_text, "")
  expect_true(any(grepl('"condition_kind":"data_mask_pronoun"', prompts, fixed = TRUE)))
  write_migration_report(result)
  report <- jsonlite::read_json(result$paths$report_json)
  events <- report$component_evidence$main$revisions[[1L]]$events
  expect_true(any(vapply(events, function(e) identical(e$type, "program_repair_deferred") &&
    grepl("macro__empty_frame", e$reason, fixed = TRUE), logical(1))))
})

test_that("a bad call site is still fixed during program smoke", {
  fx <- runtime_callee_fixture(caller_fault = TRUE)
  state <- process_program_component(fx$state, "main")
  expect_identical(state$selected_revisions$main$r_code, fx$fixed$main)
  expect_true(state$selected_revisions$main$smoke$passed)
  expect_length(state$fixer_llm$requests(), 1L)
  prompt <- request_task_text(state$fixer_llm$requests()[[1L]])
  expect_match(prompt, '"failed_callee_component_id": "macro__empty_frame"', fixed = TRUE)
  expect_match(prompt, '"condition_kind": "unused_argument"', fixed = TRUE)
})

test_that("a clean callee review returns a bad column argument to the caller", {
  skip_if_not_installed("dplyr")
  fx <- runtime_callee_fixture(bad_column = TRUE)
  state <- process_program_component(fx$state, "main")
  expect_true(state$selected_revisions$main$smoke$deferred_callee_diagnosis)
  expect_length(state$fixer_llm$requests(), 0L)
  result <- run_bundle_pipeline(state, max_bundle_repair_rounds = 1L)
  first <- result$diagnostics$bundle_repair$attempts$bundle_attempt_001
  expect_identical(first$callee_reviews$macro__empty_frame$verdict, "reviewed_no_material_finding")
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "main")
  expect_identical(result$selected_revisions$macro__empty_frame$r_code, fx$fixed$macro__empty_frame)
  expect_true(result$attempt$passed)
  expect_length(state$fixer_llm$requests(), 1L)
  prompt <- request_task_text(state$fixer_llm$requests()[[1L]])
  expect_match(prompt, '"failed_component_id": "main"', fixed = TRUE)
  expect_match(prompt, '"failed_callee_component_id": "macro__empty_frame"', fixed = TRUE)
  expect_match(prompt, '"condition_kind": "subscript_out_of_bounds"', fixed = TRUE)
})

test_that("a caller can still be repaired when bundle repair is disabled", {
  skip_if_not_installed("dplyr")
  fx <- runtime_callee_fixture(bad_column = TRUE)
  fx$state$max_bundle_repair_rounds <- 0L
  state <- process_program_component(fx$state, "main")
  expect_true(state$selected_revisions$main$smoke$passed)
  expect_identical(state$selected_revisions$main$r_code, fx$fixed$main)
})

test_that("a shared expression does not localize a failure to the macro", {
  fx <- runtime_callee_fixture(fault = "sqrt('shared')")
  state <- stage_workflow_revision(fx$state, "main",
    paste(fx$fixed$main, "sqrt('shared')", sep = "\n"), "reviewed_no_material_finding")
  state <- process_program_component(state, "main")
  expect_length(state$fixer_llm$requests(), 1L)
})

test_that("thrown callee review failures retain safe diagnostic details", {
  fx <- runtime_callee_fixture(caller_fault = TRUE)
  state <- fx$state
  attr(state$reviewer_llm, "audit_redactor") <- new_llm_audit_redactor("private-test-value")
  local_mocked_bindings(review_program_revision = function(...) {
    stop("\033[31mtimeout\033[0m private-test-value sk-ant-abcdefghijklmnopqrstuv")
  })
  condition <- list(call = 'empty_frame(label = "Sensor reading", extra = 1)',
    call_names = c("empty_frame", "PRIVATE_RECORD"))
  result <- review_bundle_callees(state, list(attempt_id = "attempt"),
    list(failures = list(main = condition)), 0L)
  review <- result$diagnostic$callee_reviews$macro__empty_frame
  expect_identical(review$verdict, "review_unavailable")
  expect_identical(review$failure_class, "sas2r_llm_timeout")
  expect_match(review$reason, "timeout")
  expect_false(grepl("\033|private-test-value|sk-ant-", review$reason))
  expect_identical(result$diagnostic$failed_callees$main, "macro__empty_frame")
  expect_null(runtime_callee_component(state, "main", list(call_names = "PRIVATE_RECORD")))
})

test_that("an error handler cannot masquerade as a related project macro named h", {
  fx <- runtime_callee_fixture(with_h = TRUE, fault = '1 + "a"')
  result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
  first <- result$diagnostics$bundle_repair$attempts$bundle_attempt_001
  expect_identical(names(first$callee_reviews), "macro__empty_frame")
  expect_false("h" %in% first$failures$main$call_names)
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "macro__empty_frame")
  expect_true(result$attempt$passed)
  expect_identical(result$selected_revisions$macro__h$r_code, fx$fixed$macro__h)
})

test_that("a genuinely failing project macro named h remains a callee candidate", {
  fx <- runtime_callee_fixture(with_h = TRUE)
  fx$state$selected_revisions$macro__h$r_code <- 'h <- function() stop("synthetic")'
  attempt <- run_bundle_attempt(fx$state, sequence = 1L)
  expect_identical(runtime_callee_component(fx$state, "main", attempt$condition), "macro__h")
  expect_equal(sum(attempt$condition$call_names == "h"), 1L)
})

test_that("a real callee failure repairs the source-defective macro and preserves its caller", {
  fx <- runtime_callee_fixture()
  result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "macro__empty_frame")
  expect_identical(result$selected_revisions$main$r_code, fx$fixed$main)
  expect_identical(result$selected_revisions$macro__empty_frame$r_code, fx$fixed$macro__empty_frame)
  expect_true(result$attempt$passed)
  expect_equal(nrow(result$attempts), 2L)
  first <- result$diagnostics$bundle_repair$attempts$bundle_attempt_001
  expect_identical(first$failures$main$message, "record_value_77123")
  expect_identical(first$failures$main$component_id, "main")
  expect_identical(first$callee_reviews$macro__empty_frame$caller, "main")
  expect_identical(first$callee_reviews$macro__empty_frame$verdict, "repair_required")
  expect_length(fx$state$fixer_llm$requests(), 1L)
  requests <- c(fx$state$reviewer_llm$requests(), fx$state$fixer_llm$requests())
  expect_false(any(grepl("record_value_77123", vapply(requests, request_task_text, ""), fixed = TRUE)))
  output <- readRDS(file.path(result$attempt$attempt_dir, "work", "empty_frame.rds"))
  expect_equal(nrow(output), 0L)
  expect_identical(attr(output$measure, "label"), "Sensor reading")
})

test_that("nested runtime calls can identify the inner macro without rewriting its callers", {
  fx <- runtime_callee_fixture(nested = TRUE)
  result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "macro__empty_frame")
  expect_identical(result$selected_revisions$macro__wrapper$r_code, fx$fixed$macro__wrapper)
  expect_identical(result$selected_revisions$main$r_code, fx$fixed$main)
  expect_true(result$attempt$passed)
})

runtime_fault_sites <- list(
  arithmetic = '1 + "a"',
  dplyr = 'dplyr::mutate(data.frame(x = 1), y = missing_var)',
  local_helper = '.check <- function(x) stop(paste0("record", "_value_", 77123)); .check(label)',
  invented_read = 'lib_read("work", "not_there")')
for (site in names(runtime_fault_sites)) {
  test_that(paste("macro errors in", site, "route through the live call names"), {
    if (site == "dplyr") skip_if_not_installed("dplyr")
    fx <- runtime_callee_fixture(nested = TRUE, fault = runtime_fault_sites[[site]])
    result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
    expect_identical(vapply(result$repairs, "[[", "", "component_id"), "macro__empty_frame")
    expect_identical(result$selected_revisions$main$r_code, fx$fixed$main)
    expect_identical(result$selected_revisions$macro__wrapper$r_code, fx$fixed$macro__wrapper)
    expect_true(result$attempt$passed)
    first <- result$diagnostics$bundle_repair$attempts$bundle_attempt_001
    expect_true(all(c("wrapper", "empty_frame") %in% first$failures$main$call_names))
    expect_identical(first$callee_reviews$macro__empty_frame$caller, "main")
    expect_false(any(grepl("record_value_77123|Sensor reading", first$failures$main$call_names)))
    requests <- c(fx$state$reviewer_llm$requests(), fx$state$fixer_llm$requests())
    expect_false(any(grepl("record_value_77123", vapply(requests, request_task_text, ""), fixed = TRUE)))
  })
}

test_that("source-required macro failure remains blocked rather than being removed", {
  fx <- runtime_callee_fixture(source_abort = TRUE)
  result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
  expect_length(result$repairs, 0L)
  expect_false(result$attempt$passed)
  expect_identical(result$selected_revisions$macro__empty_frame$r_code, fx$fixed$macro__empty_frame)
  expect_identical(result$status, "blocked")
  expect_identical(result$diagnostics$bundle_repair$attempts$bundle_attempt_001$
    callee_reviews$macro__empty_frame$verdict, "reviewed_no_material_finding")
})

test_that("a function call does not blame a faithful macro for an incorrect caller", {
  fx <- runtime_callee_fixture(caller_fault = TRUE)
  result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "main")
  expect_identical(result$selected_revisions$macro__empty_frame$r_code, fx$fixed$macro__empty_frame)
  expect_true(result$attempt$passed)
  first <- result$diagnostics$bundle_repair$attempts$bundle_attempt_001
  expect_identical(first$callee_reviews$macro__empty_frame$verdict, "reviewed_no_material_finding")
  expect_length(fx$state$fixer_llm$requests(), 1L)
})

test_that("callee investigation reuses source review and respects budget and unavailable calls", {
  fx <- runtime_callee_fixture(caller_fault = TRUE)
  state <- fx$state
  attempt <- run_bundle_attempt(state, sequence = 1L)
  diagnostic <- collect_bundle_diagnostics(state, attempt)
  first <- review_bundle_callees(state, attempt, diagnostic, 0L)
  second <- review_bundle_callees(first$state, attempt, diagnostic, 0L)
  expect_true(second$diagnostic$callee_reviews$macro__empty_frame$reused)
  expect_length(state$reviewer_llm$requests(), 1L)
  first$state$usage_budget$max_calls <- 0L
  expect_length(review_bundle_callees(first$state, attempt, diagnostic, 0L)$diagnostic$callee_reviews, 0L)
  expect_null(runtime_callee_component(state, "main", list()))
  # Missing and dynamic call forms have no uniquely established callee.
  for (code in c("stop('failure')", "missing()", "get('empty_frame')(label)", "base::stop('failure')")) {
    condition <- execution_condition(tryCatch(eval(parse(text = code)), error = identity))
    expect_null(runtime_callee_component(state, "main", condition))
  }
})

test_that("an unavailable extra review preserves completed evidence while the caller is repaired", {
  fx <- runtime_callee_fixture(caller_fault = TRUE)
  fx$state$reviewer_llm <- recording_reviewer(function(req) {
    if (req$component_id == "macro__empty_frame")
      return(valid_program_review_response(verdict = "review_unavailable", static_runnability = "unknown"))
    valid_program_review_response()
  })
  original <- fx$state$histories$macro__empty_frame
  result <- run_bundle_pipeline(fx$state, max_bundle_repair_rounds = 1L)
  expect_identical(result$histories$macro__empty_frame, original)
  expect_identical(result$diagnostics$bundle_repair$attempts$bundle_attempt_001$
    callee_reviews$macro__empty_frame$verdict, "review_unavailable")
  expect_identical(vapply(result$repairs, "[[", "", "component_id"), "main")
  expect_true(result$attempt$passed)
})

test_that("a pending macro repair is not erased or re-reviewed during callee investigation", {
  fx <- runtime_callee_fixture()
  state <- fx$state
  state$histories$macro__empty_frame <- record_completed_review(state$histories$macro__empty_frame,
    verdict = "repair_required", findings = material_review_response()$data$findings)
  attempt <- run_bundle_attempt(state, sequence = 1L)
  diagnostic <- collect_bundle_diagnostics(state, attempt)
  result <- review_bundle_callees(state, attempt, diagnostic, 0L)
  expect_identical(result$state$histories$macro__empty_frame, state$histories$macro__empty_frame)
  expect_length(state$reviewer_llm$requests(), 0L)
  expect_length(result$diagnostic$callee_reviews, 0L)
})

test_that("a non-actionable extra review does not replace completed macro evidence", {
  fx <- runtime_callee_fixture(caller_fault = TRUE)
  fx$state$reviewer_llm <- recording_reviewer(material_review_response(
    unresolved_dependencies = "unresolved_source"))
  original <- fx$state$histories$macro__empty_frame
  attempt <- run_bundle_attempt(fx$state, sequence = 1L)
  result <- review_bundle_callees(fx$state, attempt, collect_bundle_diagnostics(fx$state, attempt), 0L)
  expect_identical(result$state$histories$macro__empty_frame, original)
  expect_identical(result$diagnostic$callee_reviews$macro__empty_frame$verdict, "repair_required")
  # This is a full source review, so a completed clean review can also recover
  # evidence that was unavailable before this investigation.
  fx$state$histories$macro__empty_frame <- record_review_unavailable(original)
  fx$state$reviewer_llm <- recording_reviewer(valid_program_review_response())
  recovered <- review_bundle_callees(fx$state, attempt, collect_bundle_diagnostics(fx$state, attempt), 0L)
  expect_identical(component_review_verdict(recovered$state$histories$macro__empty_frame),
    "reviewed_no_material_finding")
})

test_that("regex bracket notices are advisory and respect the selected engine", {
  pattern <- "[\\r\\n]"
  expect_true(grepl(pattern, "Sensor reading"))
  expect_false(grepl("[\r\n]", "Sensor reading"))
  expect_false(grepl(pattern, "Sensor reading", perl = TRUE))
  code <- function(fun, pattern, args = "") paste0(fun, "(", deparse(pattern), ', "text"', args, ")")
  for (fun in c("grep", "grepl", "base::grepl", "regexpr", "gregexpr", "regexec", "gregexec")) {
    lint <- lint_r_code(code(fun, pattern))
    expect_true("regex_bracket_escape" %in% lint$kind)
    expect_identical(lint$level[lint$kind == "regex_bracket_escape"], "warn")
  }
  for (text in c(code("grepl", pattern, ", perl = TRUE"), code("grepl", pattern, ", fixed = TRUE"),
      code("grepl", "[\r\n]"), code("grepl", "[rn]"), code("grepl", "\\r\\n"),
      code("other::grepl", pattern), 'grepl(pattern, "text")', code("grepl", pattern, ", perl = mode"))) {
    expect_false("regex_bracket_escape" %in% lint_r_code(text)$kind, info = text)
  }
  for (letter in c("r", "n", "t", "s", "d", "w", "S", "D", "W")) {
    bracket <- paste0("[\\", letter, "]")
    expect_true(grepl(bracket, letter))
    for (fun in c("grepl", "sub", "gsub")) {
      text <- if (fun == "grepl") code(fun, bracket) else code(fun, bracket, ', "replacement"')
      expect_true("regex_bracket_escape" %in% lint_r_code(text)$kind)
    }
  }
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(code("grepl", pattern), path)
  checked <- check_program_revision(path)
  expect_true(checked$pass)
  expect_true(any(grepl("regex_bracket_escape", checked$warnings, fixed = TRUE)))
})
