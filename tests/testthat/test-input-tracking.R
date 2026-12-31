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

named_elsewhere <- list(
  macro_argument = c("%macro copy(indata=);", "data work.stage; set &indata; run;", "%mend;",
                     "%copy(indata=raw.src);", "data work.out; set work.stage; run;"),
  positional_argument = c("%macro copy(indata);", "data work.stage; set &indata; run;", "%mend;",
                          "%copy(raw.src);", "data work.out; set work.stage; run;"),
  parameter_default = c("%macro copy(indata=raw.src);", "data work.stage; set &indata; run;",
                        "%mend;", "%copy;", "data work.out; set work.stage; run;"),
  macro_variable = c("%let ds = raw.src;", "data work.out; set &ds; run;"))

test_that("an input the source names outside a reading statement is in the input manifest", {
  for (case in names(named_elsewhere)) {
    study <- source_bound_study(named_elsewhere[[case]],
      files = list(src = data.frame(x = 1:3), unrelated = data.frame(y = 1)))
    project <- sas_project(dirname(study$program))
    # The scan reads no outside dataset here, so the name is the only trace.
    expect_false("raw.src" %in% project$lineage$dataset, info = case)
    manifest <- input_hash_manifest(project)
    expect_named(manifest, "libname:raw/src.rds", info = case)
    expect_named(input_hash_manifest(project, metadata_only = TRUE), names(manifest), info = case)

    saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds"))
    expect_false(identical(input_hash_manifest(project), manifest), info = case)
  }
})

scripted_translator <- function(study, code, reads = character(), writes = "work.out",
                                found = character(), before_review = NULL, libname = TRUE) {
  answer <- valid_program_translation_response(
    paste(c(if (libname) sprintf("sas2r_libname_assign('raw', '%s', engine = 'sas7bdat', write = 'rds')",
                                 study$input), code), collapse = "\n"),
    reads = reads, writes = writes, discovered_dependencies = found)
  seen <- new.env(parent = emptyenv())
  seen$asked <- character()
  llm <- mock_llm(list())
  llm$request <- function(payload) {
    seen$asked <- c(seen$asked, payload$schema_name)
    translating <- identical(payload$schema_name, "program_translation_v1")
    if (!translating && !is.null(before_review)) before_review()
    normalize_provider_response(if (translating) answer else good_review(),
                                request = payload, provider = "mock")
  }
  list(llm = llm, seen = seen)
}

test_that("a run that read an outside file it did not track is left for review", {
  skip_if_not_installed("dplyr")
  # The member name is put together while the program runs, so the source
  # holds no name to track before the run.
  built <- c("%let m = src;", "data work.out; set raw.&m; run;")
  code <- c("m <- 'src'", "lib_write(lib_read('raw', m), 'work', 'out')")
  study <- source_bound_study(built)
  expect_length(input_hash_manifest(sas_project(dirname(study$program))), 0L)
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
    llm = scripted_translator(study, code)$llm, execute = TRUE, max_program_repair_rounds = 0L,
    max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "needs_review")
  expect_match(tr$status_reason, "untracked_input", fixed = TRUE)
  expect_match(tr$status_reason, "src.rds", fixed = TRUE)
  record <- jsonlite::read_json(list.files(
    file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
    "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])
  expect_identical(basename(unlist(record$untracked_inputs)), "src.rds")
  # The program ran and wrote its output; only the standing of the run changes.
  expect_identical(readRDS(file.path(tr$outputs_dir, "datasets", "work", "out.rds"))$x, 1:3)

  # With the library bound in the configuration every file in it is tracked,
  # and the same program is accepted.
  writeLines(built, study$program)
  configured <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out"),
                  libraries = list(raw = list(path = study$input, engine = "rds"))),
    out_dir = file.path(study$root, "configured"),
    llm = scripted_translator(study, code, libname = FALSE)$llm, execute = TRUE,
    max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(configured$status, "migration_ready")
})

quoted_data <- list(
  single_quoted = "data work.out; set raw.src; note='raw.lookup'; run;",
  double_quoted = 'data work.out; set raw.src; note="raw.lookup"; run;',
  footnote = c('footnote "Source: raw.lookup";', "data work.out; set raw.src; run;"),
  where_value = c("proc sql; create table work.out as select * from raw.src",
                  "where tag = 'raw.lookup'; quit;"))

quoted_inputs <- list(
  hash_dataset = c("data work.out; set raw.src;",
                   "if _n_ = 1 then do; declare hash h(dataset: 'raw.lookup');",
                   "h.defineKey('x'); h.defineDone(); end;", "if h.find() = 0; run;"),
  open_function = 'data work.out; set raw.src; dsid = open("raw.lookup"); run;',
  call_symputx = c("data _null_; call symputx('ds', 'raw.lookup'); run;",
                   "data work.out; set &ds; run;"),
  call_execute = "data _null_; call execute('data work.out; set raw.lookup; run;'); run;")

with_lookup <- list(src = data.frame(x = 1:3), lookup = data.frame(x = 1:3))

test_that("a member that only quoted data text names is not an input", {
  for (case in names(quoted_data)) {
    study <- source_bound_study(quoted_data[[case]], files = with_lookup)
    project <- sas_project(dirname(study$program))
    manifest <- input_hash_manifest(project)
    expect_named(manifest, "libname:raw/src.rds", info = case)
    expect_named(input_hash_manifest(project, metadata_only = TRUE), names(manifest), info = case)

    saveRDS(data.frame(x = 10:12), file.path(study$input, "lookup.rds"))
    expect_identical(input_hash_manifest(project), manifest, info = case)
  }
})

test_that("a quoted name that SAS takes as a dataset or as code is an input", {
  for (case in names(quoted_inputs)) {
    study <- source_bound_study(quoted_inputs[[case]], files = with_lookup)
    project <- sas_project(dirname(study$program))
    manifest <- input_hash_manifest(project)
    expect_true("libname:raw/lookup.rds" %in% names(manifest), info = case)

    saveRDS(data.frame(x = 10:12), file.path(study$input, "lookup.rds"))
    expect_false(identical(input_hash_manifest(project), manifest), info = case)
  }
})

presence_tested <- list(
  single_quoted = "data work.out; set raw.src; has_lookup = exist('raw.lookup'); run;",
  upper_case_double_quoted = 'data work.out; set raw.src; has_lookup = EXIST("raw.lookup"); run;',
  macro_function = c("%let has_lookup = %sysfunc(exist(raw.lookup));",
                     "data work.out; set raw.src; has_lookup = &has_lookup; run;"))

test_that("a member the source tests for is tracked as it appears and as it goes", {
  for (case in names(presence_tested)) {
    study <- source_bound_study(presence_tested[[case]])
    project <- sas_project(dirname(study$program))
    absent <- input_hash_manifest(project)
    expect_named(absent, "libname:raw/src.rds", info = case)

    saveRDS(data.frame(x = 1:3), file.path(study$input, "lookup.rds"))
    present <- input_hash_manifest(project)
    expect_named(present, c("libname:raw/lookup.rds", "libname:raw/src.rds"), info = case)
    expect_named(input_hash_manifest(project, metadata_only = TRUE), names(present), info = case)

    file.remove(file.path(study$input, "lookup.rds"))
    expect_identical(input_hash_manifest(project), absent, info = case)
  }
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
