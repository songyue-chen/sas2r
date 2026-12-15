test_that("generated LIBNAMEs retain configured fallbacks and genuine source rebindings", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "programs"))
  configured <- file.path(root, "configured"); dir.create(configured)
  other <- file.path(root, "other"); dir.create(other)
  source <- file.path(root, "programs", "plot.sas")
  writeLines('libname analysis "data/analysis"; data work.out; set analysis.derived; run;', source)
  config <- list(libraries = list(analysis = list(path = configured, engine = "rds")))
  p <- sas_project(source, config = config)
  bad <- 'sas2r_libname_assign("analysis", "data/analysis")'
  good <- sprintf('sas2r_libname_assign("analysis", %s)', deparse(configured))
  expect_match(check_component_library_assignments(bad, p, "plot"), "preflight selected", fixed = TRUE)
  expect_match(check_component_library_assignments(paste0("sas2r::", bad), p, "plot"), "preflight selected", fixed = TRUE)
  expect_length(check_component_library_assignments(good, p, "plot"), 0)
  expect_match(render_component_libraries(p, "plot"), sprintf('sas2r_libname_assign("analysis", %s,',
    deparse(normalizePath(configured, winslash = "/"))), fixed = TRUE)
  # Named arguments and harmless path syntax still use physical resolution.
  equivalent <- sprintf('sas2r_libname_assign(read_path = %s, libref = "analysis")', deparse(file.path(root, "programs", "..", "configured")))
  expect_length(check_component_library_assignments(equivalent, p, "plot"), 0)
  expect_length(check_component_library_assignments('sas2r_libname_assign(lib, path)', p, "plot"), 0)
  code_file <- withr::local_tempfile(fileext = ".R"); writeLines(bad, code_file)
  checks <- check_program_revision(code_file, contract = list(component_id = "plot"), project = p)
  expect_false(checks$pass)
  expect_match(checks$errors, "library_binding", fixed = TRUE)

  writeLines(c(sprintf('libname analysis %s;', deparse(configured)),
    'data work.first; set analysis.derived; run;',
    sprintf('libname analysis %s;', deparse(other)),
    'data work.second; set analysis.derived; run;'), source)
  p <- sas_project(source, config = config)
  both <- paste(good, sprintf('sas2r_libname_assign("analysis", %s)', deparse(other)), sep = "\n")
  expect_length(check_component_library_assignments(both, p, "plot"), 0)
})

test_that("a contradictory path is corrected before the generated consumer executes", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "programs"))
  input <- file.path(root, "input"); dir.create(input)
  output <- file.path(root, "analysis"); dir.create(output)
  saveRDS(data.frame(value = 1:3), file.path(input, "data.rds"))
  writeLines('libname analysis "&ANALYSIS_PATH"; data analysis.derived; set raw.data; run;', file.path(root, "programs", "derive.sas"))
  writeLines('libname analysis "data/analysis"; data work.result; set analysis.derived; retain marker 1; run;', file.path(root, "programs", "plot.sas"))
  config <- list(libraries = list(raw = list(path = input, engine = "rds"), analysis = list(path = output, engine = "rds")))
  n <- 0L
  llm <- recording_reviewer(function(req) {
    if (req$agent == "reviewer") return(valid_program_review_response())
    n <<- n + 1L
    path <- if (n == 1L) "data/analysis" else output
    valid_program_translation_response(paste0('sas2r_libname_assign("analysis", ', deparse(path), ')\n',
      'x <- lib_read("analysis", "derived"); x$marker <- rep(1, nrow(x)); lib_write(x, "work", "result")'))
  })
  result <- sas_translate(file.path(root, "programs"), file.path(root, "run"), config = config,
    llm = llm, outputs = "work.result", max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L)
  expect_identical(n, 2L)
  expect_identical(result$status, "migration_ready")
  report <- read_json_record(result$report_json_path)
  expect_match(report$component_evidence$plot$mechanical_retry$errors, "library_binding")
  messages <- vapply(llm$requests(), function(request)
    paste(vapply(request$messages, `[[`, "", "content"), collapse = "\n"), "")
  expect_true(any(grepl("preflight selected", messages, fixed = TRUE)))
})

test_that("the assignment check uses autoexec reference bindings", {
  root <- withr::local_tempdir()
  lib <- file.path(root, "analysis"); dir.create(lib)
  writeLines(sprintf('libname analysis %s;', deparse(lib)), file.path(root, "autoexec.sas"))
  writeLines('data work.out; set analysis.derived; run;', file.path(root, "consumer.sas"))
  project <- sas_project(root)
  bindings <- component_library_bindings(project, "consumer")
  expect_true(nrow(bindings) > 0L)
  expect_true(all(bindings$kind == "reference" & bindings$status == "bound"))
  expect_length(check_component_library_assignments(sprintf('sas2r_libname_assign("analysis", %s)',
    deparse(lib)), project, "consumer"), 0L)
  expect_match(check_component_library_assignments('sas2r_libname_assign("analysis", "wrong")',
    project, "consumer"), "preflight selected", fixed = TRUE)
})

test_that("conditional source bindings do not justify rejecting a literal assignment", {
  root <- withr::local_tempdir()
  lib <- file.path(root, "conditional"); dir.create(lib)
  source <- file.path(root, "consumer.sas")
  writeLines(c('%macro never_called;', sprintf('libname analysis %s;', deparse(lib)),
    '%mend;', 'data work.out; set analysis.derived; run;'), source)
  project <- sas_project(source)
  bindings <- component_library_bindings(project, "consumer")
  expect_true(any(bindings$status == "conditionally_bound"))
  expect_length(check_component_library_assignments('sas2r_libname_assign("analysis", "another")',
    project, "consumer"), 0L)
})

test_that("ordinary reads and writes do not resolve assignment bindings", {
  root <- withr::local_tempdir()
  source <- file.path(root, "consumer.sas")
  writeLines('data work.out; x=1; run;', source)
  project <- sas_project(source)
  testthat::local_mocked_bindings(effective_librefs = function(project) stop("unexpected registry walk"))
  code <- 'x <- lib_read("raw", "input"); lib_write(x, "work", "out")'
  expect_length(check_component_library_assignments(code, project, "consumer"), 0L)
})

test_that("assignment bindings follow the authoritative resolver when availability changes", {
  root <- withr::local_tempdir()
  fallback <- file.path(root, "configured"); dir.create(fallback)
  source_path <- file.path(root, "later")
  source <- file.path(root, "consumer.sas")
  writeLines(c(sprintf('libname analysis %s;', deparse(source_path)),
    'data work.out; set analysis.derived; run;'), source)
  project <- sas_project(source, config = list(libraries = list(analysis = fallback)))
  code <- sprintf('sas2r_libname_assign("analysis", %s)', deparse(source_path))
  expect_match(check_component_library_assignments(code, project, "consumer"), "preflight selected", fixed = TRUE)
  dir.create(source_path)
  # The same registry now resolves the accessible source directory; a memoized
  # projection would retain the earlier configured fallback incorrectly.
  expect_length(check_component_library_assignments(code, project, "consumer"), 0L)
})

test_that("a LIBNAME the plan resolved needs its call in the R of the unit that states it", {
  root <- withr::local_tempdir()
  one <- file.path(root, "one"); dir.create(one)
  two <- file.path(root, "two"); dir.create(two)
  start <- file.path(root, "start"); dir.create(start)
  writeLines(sprintf('libname start %s;', deparse(start)), file.path(root, "autoexec.sas"))
  writeLines(c(sprintf('libname one %s;', deparse(one)),
    '%macro late;', sprintf('libname two %s;', deparse(two)), '%mend;',
    'data one.out; set start.x; run;',
    'libname gone "/no/such/folder";'), file.path(root, "prog.sas"))
  project <- sas_project(root)
  call_for <- function(libref, path) sprintf('sas2r_libname_assign("%s", %s)', libref, deparse(path))
  body <- 'x <- lib_read("start", "x"); lib_write(x, "one", "out")'

  # The statement the plan resolved is the only one asked for: the one inside
  # a macro definition and the one with no folder are not.
  missing <- check_component_library_assignments(body, project, "prog")
  expect_length(missing, 1L)
  expect_match(missing, "lint_error [library_binding]", fixed = TRUE)
  expect_match(missing, "no sas2r_libname_assign() call for one", fixed = TRUE)
  expect_match(missing, sprintf('sas2r_libname_assign("one", %s,',
    deparse(normalizePath(one, winslash = "/"))), fixed = TRUE)
  expect_length(check_component_library_assignments(
    paste(call_for("one", one), body, sep = "\n"), project, "prog"), 0L)
  expect_length(check_component_library_assignments(
    paste(call_for("ONE", one), body, sep = "\n"), project, "prog"), 0L)
  # A call inside a branch or a function still names the library.
  expect_length(check_component_library_assignments(paste0(
    "if (TRUE) { sas2r::", call_for("one", one), " }\n", body), project, "prog"), 0L)
  # A libref held in a variable cannot be compared, so nothing is asked.
  expect_length(check_component_library_assignments(
    paste('for (lib in libs) sas2r_libname_assign(lib, paths[[lib]])', body, sep = "\n"),
    project, "prog"), 0L)
  # The same holds for a call made through do.call() or a handed-on helper.
  expect_length(check_component_library_assignments(
    paste(sprintf('do.call(sas2r_libname_assign, list("one", %s))', deparse(one)), body, sep = "\n"),
    project, "prog"), 0L)
  expect_length(check_component_library_assignments(
    paste('bind <- sas2r_libname_assign', sprintf('bind("one", %s)', deparse(one)), body, sep = "\n"),
    project, "prog"), 0L)
  # Code that does not parse has its own error.
  expect_length(check_component_library_assignments("x <- (", project, "prog"), 0L)

  # Nothing is asked of the startup unit: its R is never run, and autoexec.R
  # performs its LIBNAME statements.
  expect_length(check_component_library_assignments("invisible(NULL)", project, "setup"), 0L)
  expect_length(check_component_library_assignments(call_for("start", start), project, "setup"), 0L)

  code_file <- withr::local_tempfile(fileext = ".R"); writeLines(body, code_file)
  checks <- check_program_revision(code_file, contract = list(component_id = "prog"), project = project)
  expect_false(checks$pass)
  expect_match(paste(checks$errors, collapse = "\n"), "no sas2r_libname_assign() call for one", fixed = TRUE)
})

test_that("a LIBNAME that leaves the configured library in force needs no call", {
  root <- withr::local_tempdir()
  configured <- file.path(root, "configured"); dir.create(configured)
  config <- list(libraries = list(analysis = list(path = configured, engine = "rds")))
  body <- 'x <- lib_read("analysis", "derived"); lib_write(x, "work", "out")'
  source <- file.path(root, "plot.sas")
  # The folder the statement names is not there, so the configured one is read.
  writeLines('libname analysis "data/analysis"; data work.out; set analysis.derived; run;', source)
  project <- sas_project(source, config = config)
  bindings <- component_library_bindings(project, "plot")
  expect_true(any(bindings$kind == "statement" & bindings$status == "bound" &
    bindings$selection_origin != "source"))
  expect_length(check_component_library_assignments(body, project, "plot"), 0L)
  # CLEAR puts the configured library back, which the startup already set.
  writeLines('libname analysis clear; data work.out; set analysis.derived; run;', source)
  project <- sas_project(source, config = config)
  expect_true(any(component_library_bindings(project, "plot")$action == "clear"))
  expect_length(check_component_library_assignments(body, project, "plot"), 0L)
})

test_that("a missing LIBNAME call is sent back to the translator before any review", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "programs"))
  input <- file.path(root, "input"); dir.create(input)
  saveRDS(data.frame(value = 1:3), file.path(input, "data.rds"))
  writeLines(sprintf('libname raw %s; data work.result; set raw.data; retain marker 1; run;', deparse(input)),
    file.path(root, "programs", "copy.sas"))
  n <- 0L
  llm <- recording_reviewer(function(req) {
    if (req$agent == "reviewer") return(valid_program_review_response())
    n <<- n + 1L
    valid_program_translation_response(paste0(
      if (n > 1L) sprintf('sas2r_libname_assign("raw", %s)\n', deparse(input)),
      'x <- lib_read("raw", "data"); x$marker <- rep(1, nrow(x)); lib_write(x, "work", "result")'))
  })
  result <- sas_translate(file.path(root, "programs"), file.path(root, "run"),
    config = list(libraries = list(raw = list(path = input, engine = "rds"))),
    llm = llm, outputs = "work.result", max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L)
  expect_identical(n, 2L)
  expect_identical(result$status, "migration_ready")
  report <- read_json_record(result$report_json_path)
  expect_match(report$component_evidence$copy$mechanical_retry$errors,
    "no sas2r_libname_assign() call for raw", fixed = TRUE)
})

test_that("the calls for a libref bound more than once follow the order of its LIBNAME statements", {
  root <- withr::local_tempdir()
  one <- file.path(root, "one"); dir.create(one)
  two <- file.path(root, "two"); dir.create(two)
  configured <- file.path(root, "configured"); dir.create(configured)
  source <- file.path(root, "prog.sas")
  assign <- function(path) sprintf('sas2r_libname_assign("raw", %s)', deparse(path))
  copy <- function(out) sprintf('lib_write(lib_read("raw", "src"), "work", "%s")', out)
  problems <- function(project, ...) check_component_library_assignments(paste(c(...), collapse = "\n"), project, "prog")

  writeLines(c(sprintf("libname raw %s;", deparse(one)), "data work.a; set raw.src; run;",
    sprintf("libname raw %s;", deparse(two)), "data work.b; set raw.src; run;"), source)
  project <- sas_project(source)
  expect_length(problems(project, assign(one), copy("a"), assign(two), copy("b")), 0L)
  # Without the second call both steps read the first folder.
  left_out <- problems(project, assign(one), copy("a"), copy("b"))
  expect_length(left_out, 1L)
  expect_match(left_out, "lint_error [library_binding]", fixed = TRUE)
  expect_match(left_out, "binds raw more than once", fixed = TRUE)
  expect_match(left_out, sprintf('sas2r_libname_assign("raw", %s,', deparse(normalizePath(two, winslash = "/"))),
               fixed = TRUE)
  expect_length(problems(project, assign(one), copy("a"), assign(one), copy("b")), 1L)
  expect_length(problems(project, assign(two), copy("a"), assign(one), copy("b")), 1L)
  expect_length(problems(project, assign(one), copy("a"), assign(two), copy("b"), assign(one)), 1L)
  # Saying the same binding twice changes nothing.
  expect_length(problems(project, assign(one), assign(one), copy("a"), assign(two), copy("b")), 0L)
  # A call inside a branch or a function may or may not run: the order is not
  # judged here and stays with the review.
  expect_length(problems(project, assign(one), copy("a"), paste("if (ready)", assign(two)), copy("b")), 0L)
  expect_length(problems(project, assign(one), copy("a"),
    paste("rebind <- function()", assign(one)), "rebind()", copy("b")), 0L)
  expect_length(problems(project, assign(one), copy("a"), 'sas2r_libname_assign("raw", folder)', copy("b")), 0L)

  code_file <- withr::local_tempfile(fileext = ".R")
  writeLines(c(assign(one), copy("a"), copy("b")), code_file)
  checks <- check_program_revision(code_file, contract = list(component_id = "prog"), project = project)
  expect_false(checks$pass)
  expect_match(paste(checks$errors, collapse = "\n"), "binds raw more than once", fixed = TRUE)

  # CLEAR after a source assignment: with no configured library the libref is
  # gone, and the R code has to clear it too.
  writeLines(c(sprintf("libname raw %s;", deparse(one)), "data work.a; set raw.src; run;",
    "libname raw clear;", "data work.b; set work.a; run;"), source)
  project <- sas_project(source)
  expect_length(problems(project, assign(one), copy("a")), 1L)
  expect_length(problems(project, assign(one), copy("a"), 'sas2r_libname_clear("raw")'), 0L)
  # With a configured library, CLEAR puts that one back.
  project <- sas_project(source, config = list(libraries = list(raw = list(path = configured, engine = "rds"))))
  expect_length(problems(project, assign(one), copy("a"), copy("b")), 1L)
  expect_length(problems(project, assign(one), copy("a"), assign(configured), copy("b")), 0L)

  # A first statement that leaves the configured library in force needs no
  # call, as for a libref bound once; the assignment after it does.
  writeLines(c('libname raw "no/such/folder";', "data work.a; set raw.src; run;",
    sprintf("libname raw %s;", deparse(two)), "data work.b; set raw.src; run;"), source)
  project <- sas_project(source, config = list(libraries = list(raw = list(path = configured, engine = "rds"))))
  expect_length(problems(project, copy("a"), assign(two), copy("b")), 0L)
  expect_length(problems(project, assign(configured), copy("a"), assign(two), copy("b")), 0L)
  expect_length(problems(project, assign(two), copy("a"), assign(configured), copy("b")), 1L)
})
