test_that("only usable callers or a final deferral wake a shared macro", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "macros"))
  dir.create(file.path(root, "programs"))
  writeLines(c("macros:", "  search_path: [macros]"), file.path(root, "_sas2r.yml"))
  writeLines("%macro calc(x); %put &x; %mend;", file.path(root, "macros", "calc.sas"))
  callers <- paste0("p", 1:4)
  for (cid in callers) writeLines("%calc(1);", file.path(root, "programs", paste0(cid, ".sas")))
  graph <- sas_project(file.path(root, "programs"))$graph
  macro <- "macro__calc"
  selected <- list(macro__calc = "calc <- function(x) x")
  waiting <- build_program_smoke_plan(graph, macro, selected)$waiting_on
  expect_setequal(waiting, callers)
  hashes <- c(macro__calc = "m1")
  wakes <- function(id, code) {
    current <- selected
    current[[id]] <- code
    changed <- hashes
    changed[[id]] <- "new"
    macro %in% requeue_components(graph, hashes, changed, macro,
      list(macro__calc = waiting), selected_revisions = current)
  }
  expect_true(wakes("p1", "calc(1)"))
  scoped <- "x <- 1; calc(x)"
  for (cid in callers[1:3]) {
    expect_false(wakes(cid, scoped))
    selected[[cid]] <- scoped
    hashes[[cid]] <- "new"
  }
  expect_true(wakes("p4", "calc(1)"))
  expect_true(wakes("p4", scoped))
  selected$p4 <- scoped
  final <- build_program_smoke_plan(graph, macro, selected)
  expect_identical(final$reason, "caller_context_required")
  expect_length(final$waiting_on, 0L)
})

test_that("macro warnings summarize completed callers without asserting branch execution", {
  graph <- list(nodes = tibble::tibble(component_id = c("library", "nested", "a", "b"),
    type = c("macro", "macro", "source_unit", "source_unit")))
  warning <- function(affected, detail, blocks = FALSE) list(kind = "macro_data_flow_deferred",
    affected = affected, blocks_execution = blocks, detail = detail, file = NA_character_,
    line = NA_integer_, action = "Check source.")
  readiness <- list(warnings = list(
    warning(c("library", "nested", "a", "b"), "shared"),
    warning("library", "no caller"),
    warning(c("library", "a", "unknown"), "unknown caller"),
    warning(c("library", "a"), "blocking", TRUE)))
  bundle <- list(kind = "bundle", attempt_id = "bundle_1", run_id = "run_1", passed = TRUE,
    executed_component_ids = c("a", "b"))
  lines <- function(attempt) migration_run_outcome(list(graph = graph, selected_attempt = bundle),
    list(status = "needs_review", diagnostics = list(readiness = readiness)),
    list(completed_attempts = list(attempt), incomplete_attempt_ids = character()))$details
  grouped <- lines(bundle)
  expanded <- grep("^macro_data_flow_deferred:", grouped, value = TRUE)
  expect_length(expanded, 3L)
  expect_match(grouped[1], "deferred 1 .*bundle_1")
  expect_match(grouped[1], "branch")
  expect_false(any(grepl("shared", grouped)))
  expect_true(all(grepl("no caller|unknown caller|blocking", expanded)))
  bundle$executed_component_ids <- "a"
  expect_true(any(grepl("shared", lines(bundle))))
})

test_that("setup review retains SAS and separates downstream R from bundle review", {
  root <- withr::local_tempdir()
  writeLines(c("proc format;", "value flag 1='Yes';", "run;"), file.path(root, "autoexec.sas"))
  writeLines("data work.result; x=1; format x flag.; run;", file.path(root, "main.sas"))
  project <- sas_project(file.path(root, "main.sas"))
  binding <- new_component_binding("source", "code", "helpers", "prompt", "dependencies")
  rev <- list(component_id = "setup", revision_id = "r1", r_code = "invisible(NULL)",
    contract = new_behavioral_contract("setup", binding = binding), binding = binding)
  history <- new_component_evidence_history("setup", binding)
  reviewer <- recording_reviewer(valid_program_review_response())
  ctx <- list(project = project, selected_revisions = list(setup = rev))
  first <- review_program_revision(rev, ctx, reviewer, history = history)
  ctx$selected_revisions$main <- list(revision_id = "r2", r_code = "downstream <- 1")
  cached <- review_program_revision(rev, ctx, reviewer, history = first$history)
  expect_true(isTRUE(cached$reused))
  expect_length(reviewer$requests(), 1L)
  review_program_revision(rev, ctx, reviewer, history = history)
  read <- function(language) utils::tail(reviewer$requests(), 1L)[[1]]$tools$read_dependency_context$call(
    list(component_id = "main", language = language))
  expect_match(read("sas")$code, "format x flag.", fixed = TRUE)
  expect_identical(read("r")$error, "outside_setup_review")
  writeLines("data work.result; x=2; format x flag.; run;", file.path(root, "main.sas"))
  expect_null(review_program_revision(rev, ctx, reviewer, history = first$history, reuse_only = TRUE))
  ctx$phase <- "bundle"
  bundle <- review_program_revision(rev, ctx, reviewer, history = first$history)
  expect_identical(read("r")$code, "downstream <- 1")
  ctx$selected_revisions$main$r_code <- "downstream <- 2"
  expect_null(review_program_revision(rev, ctx, reviewer, history = bundle$history, reuse_only = TRUE))
})

test_that("settlement rechecks a draft when its staged file changes", {
  state <- repair_workflow_fixture(n = 1L, failures = integer())$state
  draft <- review_component_revision(check_component_revision(state, "p01"), "p01")
  expect_true(draft$state$selected_revisions$p01$checks$pass)
  initial <- draft$review
  initial$history <- NULL
  initial$draft_check_key <- draft_check_key(draft$state, "p01")
  writeLines("# sas2r:untranslated", draft$state$selected_revisions$p01$r_path)
  settled <- process_program_component(draft$state, "p01", execute = FALSE,
    max_program_repair_rounds = 0L, initial_review = initial)
  expect_false(settled$selected_revisions$p01$checks$pass)
  expect_match(settled$selected_revisions$p01$checks$errors, "untranslated_source")
  expect_true("review_unavailable:r1" %in% settled$events)
})
