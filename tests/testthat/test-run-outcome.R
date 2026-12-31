test_that("a styled message in an older saved record is shown as plain text", {
  # Records saved before the child process stopped styling its output can
  # still carry terminal codes; the run outcome must not print them.
  attempts <- list(incomplete_attempt_ids = character(), completed_attempts = list(list(
    kind = "bundle", passed = FALSE, attempt_id = "bundle_attempt_001",
    stdout_path = "bundle_stdout.log", stderr_path = "bundle_stderr.log",
    condition = list(component_id = "p01",
                     message = "\033[38;5;255m`flag` must be size 2 or 1, not 0.\033[39m"))))
  outcome <- migration_run_outcome(list(), list(status = "blocked", diagnostics = list()), attempts)
  lines <- migration_outcome_lines(outcome)
  expect_true(any(grepl("Bundle execution stopped in p01 (bundle_attempt_001): `flag` must be size",
                        lines, fixed = TRUE)))
  expect_false(any(grepl("\033", lines, fixed = TRUE)))
})

test_that("only deferred inputs of completed components are grouped in the selected bundle", {
  warning <- function(cid, kind, detail) list(kind = kind, detail = detail, affected = cid,
    blocks_execution = FALSE, file = NA_character_, line = NA_integer_, action = "Check inputs.")
  warnings <- list(warning("a", "input_deferred", "work.temp (deferred)"),
    warning("a", "macro_data_flow_deferred", "a.sas unresolved macro"),
    warning("b", "input_deferred", "work.skipped (deferred)"),
    warning("a", "input_deferred", "raw.external (deferred)"))
  report <- list(status = "needs_review", diagnostics = list(readiness = list(warnings = warnings)))
  bundle <- list(kind = "bundle", attempt_id = "bundle_attempt_001", executed_component_ids = "a", passed = TRUE)
  lines <- function(attempt, selected = attempt) migration_run_outcome(list(selected_attempt = selected),
    report, list(completed_attempts = list(attempt), incomplete_attempt_ids = character()))$details
  details <- lines(bundle)
  expect_length(details, 3L)
  expect_true(any(grepl("2 .*bundle_attempt_001", details)))
  expect_true(any(grepl("work.skipped", details, fixed = TRUE)))
  expect_true(any(grepl("raw.external", details, fixed = TRUE)))
  expect_length(lines(bundle, NULL), 4L)
  expect_length(lines(bundle, c(bundle, list(run_id = "another_run"))), 4L)
  bundle$passed <- FALSE
  expect_length(lines(bundle), 4L)
})
