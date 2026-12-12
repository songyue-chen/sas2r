# The files a study reads from outside are tracked so that a change to one of
# them is noticed. A library can be bound in the configuration or by a LIBNAME
# statement in the SAS source; both bind real input files.

source_bound_study <- function(sas, files = list(src = data.frame(x = 1:3)),
                               env = parent.frame()) {
  root <- normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/")
  input <- file.path(root, "raw")
  dir.create(input)
  for (name in names(files)) saveRDS(files[[name]], file.path(input, paste0(name, ".rds")))
  program <- file.path(root, "study", "program.sas")
  dir.create(dirname(program))
  writeLines(c(sprintf("libname raw '%s';", input), sas), program)
  list(root = root, input = input, program = program, out_dir = file.path(root, "run"))
}

hidden_folder_study <- function(env = parent.frame()) {
  root <- normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/")
  hidden <- file.path(root, "libs", ".cache")
  dir.create(hidden, recursive = TRUE)
  saveRDS(data.frame(x = 1:3), file.path(hidden, "src.rds"))
  program <- file.path(root, "program.sas")
  writeLines(c(sprintf("libname raw '%s';", hidden), "data work.out; set raw.src; x=x+1; run;"), program)
  list(root = root, input = hidden, program = program, out_dir = file.path(root, "run"),
       # Another library is configured on the folder above the hidden one.
       config = list(outputs = list(datasets = "work.out"),
                     libraries = list(other = file.path(root, "libs"))))
}

test_that("an input read through a source LIBNAME is in the input manifest", {
  study <- source_bound_study("data work.out; set raw.src; x=x+1; run;",
    files = list(src = data.frame(x = 1:3), unrelated = data.frame(y = 1)))
  project <- sas_project(dirname(study$program))
  manifest <- input_hash_manifest(project)
  # The member the program reads is tracked; a file it never reads is not.
  expect_named(manifest, "libname:raw/src.rds")
  expect_named(input_hash_manifest(project, metadata_only = TRUE), names(manifest))

  saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds"))
  expect_false(identical(input_hash_manifest(project), manifest))
})

test_that("a member the study itself writes is not tracked as an outside input", {
  study <- source_bound_study(c("data raw.made; set raw.src; run;",
                                "data work.out; set raw.made; run;"),
    files = list(src = data.frame(x = 1:3), made = data.frame(x = 0)))
  manifest <- input_hash_manifest(sas_project(dirname(study$program)))
  expect_named(manifest, "libname:raw/src.rds")
})

test_that("a libref bound to two folders tracks the member read from each", {
  study <- source_bound_study("data work.a; set raw.src; run;")
  second <- file.path(study$root, "raw2")
  dir.create(second)
  saveRDS(data.frame(x = 9), file.path(second, "src.rds"))
  cat(sprintf("libname raw '%s';\ndata work.b; set raw.src; run;\n", second),
      file = study$program, append = TRUE)
  manifest <- input_hash_manifest(sas_project(dirname(study$program)))
  expect_named(manifest, c("libname:raw/src.rds", "libname:raw/src.rds #2"))
  expect_false(identical(manifest[[1L]], manifest[[2L]]))
})

test_that("a source LIBNAME that points into a configured library adds no second entry", {
  study <- source_bound_study("data work.out; set raw.src; run;")
  project <- sas_project(dirname(study$program),
    config = list(libraries = list(sdtm = study$input)))
  expect_named(input_hash_manifest(project), "sdtm/src.rds")
})

test_that("a source-bound input that changes during the run blocks the run", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study("data work.out; set raw.src; x=x+1; run;")
  llm <- mock_llm(list(good_review()))
  request <- llm$request
  llm$request <- function(payload) {
    # Another process rewrites the input after the run has started.
    saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds"))
    request(payload)
  }
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
    llm = llm, execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "blocked")
  # The program itself ran; the run is blocked because the tracked input changed.
  record <- jsonlite::read_json(list.files(
    file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
    "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])
  expect_named(record$input_hashes_before, "libname:raw/src.rds")
  expect_match(record$condition$message, "input files changed", fixed = TRUE)
})

test_that("resume does not reuse saved work after a source-bound input changed", {
  skip_if_not_installed("dplyr")
  studies <- list(
    separate = source_bound_study("data work.out; set raw.src; x=x+1; run;"),
    hidden_below_configured = hidden_folder_study())
  for (layout in names(studies)) {
    study <- studies[[layout]]
    asked <- 0L
    reviewer <- function() {
      llm <- mock_llm(list(good_review()))
      request <- llm$request
      llm$request <- function(payload) { asked <<- asked + 1L; request(payload) }
      llm
    }
    migrate <- function(resume) suppressMessages(sas_translate(study$program,
      config = study$config %||% list(outputs = list(datasets = "work.out")),
      out_dir = study$out_dir, llm = reviewer(), resume = resume, execute = TRUE,
      max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
    first <- migrate(resume = FALSE)
    expect_identical(first$status, "migration_ready", info = layout)
    expect_identical(asked, 1L, info = layout)

    # Nothing changed: the saved work is kept.
    unchanged <- migrate(resume = TRUE)
    expect_identical(asked, 1L, info = layout)
    expect_null(unchanged$diagnostics$resume_invalidated, info = layout)

    saveRDS(data.frame(x = c(10, 20)), file.path(study$input, "src.rds"))
    changed <- migrate(resume = TRUE)
    expect_false(is.null(changed$diagnostics$resume_invalidated), info = layout)
    expect_identical(asked, 2L, info = layout)
    out <- readRDS(file.path(changed$outputs_dir, "datasets", "work", "out.rds"))
    expect_identical(out$x, c(11, 21), info = layout)
  }
})

test_that("a source-bound input inside the output folder is refused, as a configured library is", {
  study <- source_bound_study("data work.out; set raw.src; run;")
  # The output folder holds the input folder, so excluding generated files
  # from the manifest would also drop the input.
  refused <- expect_error(suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$root, execute = FALSE)),
    class = "sas2r_config_error")
  expect_match(conditionMessage(refused), "output", fixed = TRUE)
  expect_match(conditionMessage(refused), "src.rds", fixed = TRUE)
  # Resuming is refused in the same way.
  expect_error(suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$root,
    resume = TRUE, execute = FALSE)), class = "sas2r_config_error")

  # The same layout with the library bound in the configuration.
  writeLines("data work.out; set raw.src; run;", study$program)
  expect_error(suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out"),
                  libraries = list(raw = list(path = study$input, engine = "rds", write = "rds"))),
    out_dir = study$root, execute = FALSE)), class = "sas2r_config_error")

  # An output folder may sit below a configured library. An input inside that
  # output folder is not listed with the library, so it is refused as well.
  nested <- normalizePath(withr::local_tempdir(), winslash = "/")
  dir.create(file.path(nested, "libs", "out", "raw"), recursive = TRUE)
  saveRDS(data.frame(x = 1:3), file.path(nested, "libs", "kept.rds"))
  saveRDS(data.frame(x = 1:3), file.path(nested, "libs", "out", "raw", "src.rds"))
  writeLines(c(sprintf("libname raw '%s';", file.path(nested, "libs", "out", "raw")),
               "data work.out; set raw.src; run;"), file.path(nested, "program.sas"))
  below <- expect_error(suppressMessages(sas_translate(file.path(nested, "program.sas"),
    config = list(outputs = list(datasets = "work.out"),
                  libraries = list(other = file.path(nested, "libs"))),
    out_dir = file.path(nested, "libs", "out"), execute = FALSE)), class = "sas2r_config_error")
  expect_match(conditionMessage(below), "src.rds", fixed = TRUE)

  # A member the study writes there itself is no outside input and is no reason to refuse.
  written <- source_bound_study(c("data raw.made; x = 1; run;", "data work.out; set raw.made; run;"),
                                files = list())
  expect_no_error(suppressMessages(sas_translate(written$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = written$root, execute = FALSE)))
})

test_that("a source library in a hidden folder below a configured library is tracked", {
  study <- hidden_folder_study()
  # The listing of a configured library leaves out names that start with a
  # dot, so being below a configured folder does not mean being listed.
  project <- sas_preflight(study$program, config = study$config, diagnose = "off")$project
  expect_named(input_hash_manifest(project), "libname:raw/src.rds")
  expect_named(input_hash_manifest(project, metadata_only = TRUE), "libname:raw/src.rds")

  # A visible folder below a configured library is listed once, under the
  # configured library's name.
  visible <- file.path(study$root, "libs", "cache")
  dir.create(visible)
  saveRDS(data.frame(x = 1:3), file.path(visible, "src.rds"))
  writeLines(c(sprintf("libname raw '%s';", visible), "data work.out; set raw.src; x=x+1; run;"),
             study$program)
  project <- sas_preflight(study$program, config = study$config, diagnose = "off")$project
  expect_named(input_hash_manifest(project), "other/cache/src.rds")
})

test_that("a changed input in a hidden folder below a configured library blocks the run", {
  skip_if_not_installed("dplyr")
  study <- hidden_folder_study()
  llm <- mock_llm(list(good_review()))
  request <- llm$request
  llm$request <- function(payload) {
    saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds"))
    request(payload)
  }
  tr <- suppressMessages(sas_translate(study$program, config = study$config, out_dir = study$out_dir,
    llm = llm, execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "blocked")
  record <- jsonlite::read_json(list.files(
    file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
    "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])
  expect_named(record$input_hashes_before, "libname:raw/src.rds")
  expect_match(record$condition$message, "input files changed", fixed = TRUE)
})

test_that("preflight reports the input file the configured engine reads", {
  skip_if_not_installed("haven")
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  input <- file.path(root, "raw")
  dir.create(input)
  saveRDS(data.frame(x = 1), file.path(input, "src.rds"))
  haven::write_xpt(data.frame(x = 99), file.path(input, "src.xpt"))
  program <- file.path(root, "program.sas")
  writeLines("data work.out; set raw.src; run;", program)
  config <- list(outputs = list(datasets = "work.out"),
                 libraries = list(raw = list(path = input, engine = "xpt", write = "rds")))

  scan <- sas_preflight(program, config = config, diagnose = "off")
  expect_identical(scan$inputs$status, "available")
  expect_identical(basename(scan$inputs$path), "src.xpt")
  # The search list starts with the configured engine's file, as the read does.
  expect_identical(basename(scan$inputs$searched_paths[[1L]]),
                   c("src.xpt", "src.rds", "src.sas7bdat"))

  tr <- suppressMessages(sas_translate(scan$project, out_dir = file.path(root, "run"),
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  out <- readRDS(file.path(tr$outputs_dir, "datasets", "work", "out.rds"))
  expect_identical(out$x, 99)

  # With the default engine order the RDS file is the one both use.
  config$libraries$raw$engine <- "rds"
  expect_identical(basename(sas_preflight(program, config = config, diagnose = "off")$inputs$path),
                   "src.rds")
})

test_that("an input lookup lists each library folder once", {
  study <- source_bound_study(c(
    "data work.a; set raw.src; run;",
    "data work.b; set raw.src raw.other; run;",
    "data work.c; set raw.other; run;"),
    files = list(src = data.frame(x = 1), other = data.frame(x = 2)))
  project <- sas_project(dirname(study$program))
  effective <- effective_librefs(project)
  listed <- character()
  list_files <- base::list.files
  local_mocked_bindings(list.files = function(path = ".", ...) {
    listed <<- c(listed, normalizePath(path, winslash = "/", mustWork = FALSE))
    list_files(path, ...)
  }, .package = "base")
  inputs <- preflight_inputs(project, effective)
  expect_identical(inputs$status, rep("available", 4L))
  expect_identical(sum(listed == study$input), 1L)

  # Building the input manifest costs one listing of the folder as well.
  listed <- character()
  manifest <- input_hash_manifest(project)
  expect_length(manifest, 2L)
  expect_identical(sum(listed == study$input), 1L)
})

test_that("a study bound only by configuration pays no member lookup for its manifest", {
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  input <- file.path(root, "raw")
  dir.create(input)
  saveRDS(data.frame(x = 1), file.path(input, "src.rds"))
  program <- file.path(root, "study", "program.sas")
  dir.create(dirname(program))
  writeLines("data work.out; set raw.src; run;", program)
  project <- sas_project(dirname(program), config = list(libraries = list(raw = input)))
  lookups <- 0L
  lookup <- preflight_inputs
  local_mocked_bindings(preflight_inputs = function(...) { lookups <<- lookups + 1L; lookup(...) })
  manifest <- input_hash_manifest(project)
  expect_named(manifest, "raw/src.rds")
  expect_identical(lookups, 0L)
})
