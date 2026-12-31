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
