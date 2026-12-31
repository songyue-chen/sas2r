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
