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

# A configured library next to the folder a source LIBNAME reads. The library
# holds a link to a file in that folder, a copy of it, or a link to the input
# itself. NULL where the file system cannot make a link.
linked_library_study <- function(layout, env = parent.frame()) {
  root <- normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/")
  raw <- file.path(root, "raw")
  shared <- file.path(root, "shared")
  dir.create(raw)
  dir.create(shared)
  saveRDS(data.frame(x = 1:3), file.path(raw, "src.rds"))
  saveRDS(data.frame(id = 1L), file.path(raw, "lookup.rds"))
  made <- suppressWarnings(switch(layout,
    link = file.symlink(file.path(raw, "lookup.rds"), file.path(shared, "lookup.rds")),
    copy = file.copy(file.path(raw, "lookup.rds"), file.path(shared, "lookup.rds")),
    input_link = file.symlink(file.path(raw, "src.rds"), file.path(shared, "src.rds"))))
  if (!isTRUE(made)) return(NULL)
  program <- file.path(root, "program.sas")
  writeLines(c(sprintf("libname raw '%s';", raw), "data work.out; set raw.src; x=x+1; run;"), program)
  list(root = root, input = raw, program = program, out_dir = file.path(root, "run"),
       config = list(outputs = list(datasets = "work.out"), libraries = list(shared = shared)))
}
linked_library_layouts <- c("link", "copy", "input_link")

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

# Ways a SAS program names an input where the scan reads no dataset: the
# reading statement holds a macro variable, and the name stands elsewhere.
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

test_that("a name passed to a macro adds nothing for a member the study writes or a configured library", {
  copy <- c("%macro copy(indata=);", "data work.stage; set &indata; run;", "%mend;")
  # The study writes raw.made before the macro reads it: an intermediate.
  study <- source_bound_study(c("data raw.made; set raw.src; run;", copy, "%copy(indata=raw.made);",
                                "data work.out; set work.stage; run;"),
    files = list(src = data.frame(x = 1:3), made = data.frame(x = 0)))
  expect_named(input_hash_manifest(sas_project(dirname(study$program))), "libname:raw/src.rds")

  # A name that has no file in the folder adds nothing.
  study <- source_bound_study(c(copy, "%copy(indata=raw.absent);", "data work.out; set work.stage; run;"))
  expect_length(input_hash_manifest(sas_project(dirname(study$program))), 0L)

  # The library is configured as well: its listing holds the file once.
  study <- source_bound_study(c(copy, "%copy(indata=raw.src);", "data work.out; set work.stage; run;"))
  project <- sas_project(dirname(study$program), config = list(libraries = list(sdtm = study$input)))
  expect_named(input_hash_manifest(project), "sdtm/src.rds")
})

test_that("an input named in a macro call inside the output folder is refused", {
  study <- source_bound_study(named_elsewhere$macro_argument)
  refused <- expect_error(suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$root, execute = FALSE)),
    class = "sas2r_config_error")
  expect_match(conditionMessage(refused), "src.rds", fixed = TRUE)
})

# A model stand-in for a program the rules do not translate: it answers a
# translation request with the given R code and every other request with a
# clean review. `asked` holds the requests made since it was last emptied.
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
copy_macro_code <- function(member, to = "stage") c(
  "copy <- function(indata = '') {",
  "  parts <- strsplit(indata, '.', fixed = TRUE)[[1L]]",
  sprintf("  lib_write(lib_read(parts[1L], parts[2L]), 'work', '%s')", to),
  "}",
  sprintf("copy(indata = 'raw.%s')", member),
  "lib_write(lib_read('work', 'stage'), 'work', 'out')")

test_that("an input passed to a macro blocks the run when it changes during the run", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(named_elsewhere$macro_argument)
  model <- scripted_translator(study, copy_macro_code("src"), reads = "raw.src",
    writes = c("work.stage", "work.out"), found = "raw.src",
    before_review = function() saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds")))
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir, llm = model$llm,
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "blocked")
  record <- jsonlite::read_json(list.files(
    file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
    "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])
  expect_named(record$input_hashes_before, "libname:raw/src.rds")
  expect_match(record$condition$message, "input files changed", fixed = TRUE)
})

test_that("resume does not reuse saved work after an input passed to a macro changed", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(named_elsewhere$macro_argument)
  # The model reports the input in one case and says nothing of it in the
  # other: tracking rests on the source, not on the report.
  for (reported in c(TRUE, FALSE)) {
    saveRDS(data.frame(x = 1:3), file.path(study$input, "src.rds"))
    model <- scripted_translator(study, copy_macro_code("src"),
      reads = if (reported) "raw.src" else character(), writes = c("work.stage", "work.out"),
      found = if (reported) "raw.src" else character())
    migrate <- function(resume) {
      model$seen$asked <- character()
      suppressMessages(sas_translate(study$program,
        config = list(outputs = list(datasets = "work.out")),
        out_dir = file.path(study$out_dir, if (reported) "reported" else "silent"),
        llm = model$llm, resume = resume, execute = TRUE, max_program_repair_rounds = 0L,
        max_bundle_repair_rounds = 0L))
    }
    first <- migrate(resume = FALSE)
    expect_identical(first$status, "migration_ready", info = reported)
    expect_identical(model$seen$asked, c("program_translation_v1", "program_review_v1"),
                     info = reported)

    unchanged <- migrate(resume = TRUE)
    expect_identical(unchanged$status, "migration_ready", info = reported)
    expect_length(model$seen$asked, 0L)

    saveRDS(data.frame(x = 100:102), file.path(study$input, "src.rds"))
    changed <- migrate(resume = TRUE)
    expect_false(is.null(changed$diagnostics$resume_invalidated), info = reported)
    expect_identical(model$seen$asked, c("program_translation_v1", "program_review_v1"),
                     info = reported)
    out <- readRDS(file.path(changed$outputs_dir, "datasets", "work", "out.rds"))
    expect_identical(out$x, 100:102, info = reported)
  }
})

test_that("a member the study writes and then passes to a macro stays an intermediate when run", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(c("data raw.made; set raw.src; x = x + 1; run;",
      "%macro copy(indata=);", "data work.stage; set &indata; run;", "%mend;",
      "%copy(indata=raw.made);", "data work.out; set work.stage; run;"),
    # A file of the same name left in the folder is not what the macro reads.
    files = list(src = data.frame(x = 1:3), made = data.frame(x = 0)))
  model <- scripted_translator(study, c("made <- lib_read('raw', 'src')", "made$x <- made$x + 1",
      "lib_write(made, 'raw', 'made')", copy_macro_code("made")),
    reads = "raw.src", writes = c("raw.made", "work.stage", "work.out"))
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
    llm = model$llm, execute = TRUE, max_program_repair_rounds = 0L,
    max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "migration_ready")
  expect_identical(readRDS(file.path(tr$outputs_dir, "datasets", "work", "out.rds"))$x, c(2, 3, 4))
  record <- jsonlite::read_json(list.files(
    file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
    "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])
  expect_named(record$input_hashes_before, "libname:raw/src.rds")
  expect_length(record$untracked_inputs, 0L)
})

test_that("lib_read() notes each file it reads where a run can collect it", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  saveRDS(data.frame(x = 1), file.path(folder, "a.rds"))
  saveRDS(data.frame(x = 2), file.path(folder, "b.rds"))
  read <- local({
    .sas2r_registry <- list(raw = list(path = folder, engine = "rds", write = "rds"))
    lib_read("raw", "a")
    lib_read("raw", "b")
    lib_read("raw", "a")
    # A member that is not there is no file read.
    try(lib_read("raw", "absent"), silent = TRUE)
    .sas2r_files_read
  })
  expect_identical(normalizePath(read, winslash = "/"), file.path(folder, c("a.rds", "b.rds")))
})

test_that("lib_exists() and lib_members() note what they tested where a run can collect it", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  written <- file.path(folder, "written")
  input <- file.path(folder, "input")
  dir.create(written)
  dir.create(input)
  saveRDS(data.frame(x = 1), file.path(input, "a.rds"))
  saveRDS(data.frame(x = 2), file.path(written, "b.rds"))
  noted <- local({
    .sas2r_registry <- list(raw = list(read_path = input, write_path = written, engine = "rds",
                                       write = "rds"))
    lib_exists("raw", "a")
    lib_exists("raw", "b")
    lib_exists("raw", "absent")
    lib_exists("raw", "a")
    lib_members("raw")
    .sas2r_presence_tested
  })
  note <- function(kind, member, at) paste(kind, member, at, sep = "\t")
  expect_setequal(noted, c(
    # Found in the input folder, after the write folder had none.
    note("found", "a", file.path(input, "a.rds")), note("absent", "a", written),
    # Found in the write folder: the input folder was not searched.
    note("found", "b", file.path(written, "b.rds")),
    note("absent", "absent", c(written, input)),
    note("listed", "", c(written, input))))
})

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

first_bundle_record <- function(tr) jsonlite::read_json(list.files(
  file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
  "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])

test_that("a file an earlier run saved in the output folder is not taken for this run's own", {
  skip_if_not_installed("dplyr")
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  seed <- file.path(root, "seed")
  dir.create(seed)
  saveRDS(data.frame(id = 101:103), file.path(seed, "control.rds"))
  saveRDS(data.frame(x = 1:3), file.path(seed, "original.rds"))
  libraries <- list(seed = list(path = seed, engine = "rds", write = "rds"))
  first <- file.path(root, "first", "first.sas")
  dir.create(dirname(first))
  writeLines("data work.src; set seed.original; run;", first)
  earlier <- suppressMessages(sas_translate(first,
    config = list(libraries = libraries, outputs = list(datasets = "work.src")),
    out_dir = file.path(root, "runs"), llm = mock_llm(list(good_review())), execute = TRUE,
    max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  saved <- file.path(earlier$outputs_dir, "datasets", "work")
  expect_true(file.exists(file.path(saved, "src.rds")))

  # A second study reads that saved file under a name it builds while it runs.
  # Its other output matches a reference, so nothing else holds the run back.
  second <- file.path(root, "second", "second.sas")
  dir.create(dirname(second))
  writeLines(c(sprintf("libname raw '%s';", saved), "data work.copy; set seed.control; run;",
               "%let m = src;", "data work.out; set raw.&m; run;"), second)
  code <- c("lib_write(lib_read('seed', 'control'), 'work', 'copy')", "m <- 'src'",
            "lib_write(lib_read('raw', m), 'work', 'out')")
  config <- list(libraries = libraries, outputs = list(datasets = c("work.copy", "work.out"),
    references = list(work.copy = file.path(seed, "control.rds"))))
  advice <- c(runs = "separate output directory", elsewhere = "Bind its library")
  for (destination in names(advice)) {
    model <- scripted_translator(list(input = saved), code, writes = c("work.copy", "work.out"))
    tr <- suppressMessages(sas_translate(second, config = config,
      out_dir = file.path(root, destination), llm = model$llm, execute = TRUE,
      max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
    expect_true(isTRUE(tr$output_assessments[["work.copy"]]$reference_passed), info = destination)
    expect_identical(tr$status, "needs_review", info = destination)
    expect_match(tr$status_reason, "untracked_input", fixed = TRUE, info = destination)
    expect_match(tr$status_reason, advice[[destination]], fixed = TRUE, info = destination)
    expect_identical(basename(unlist(first_bundle_record(tr)$untracked_inputs)), "src.rds",
                     info = destination)
  }
})

test_that("an input the run reads from inside its output folder is left for review", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(c("%let m = src;", "data work.out; set raw.&m; run;"))
  model <- scripted_translator(study, c("m <- 'src'", "lib_write(lib_read('raw', m), 'work', 'out')"),
    before_review = function() saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds")))
  # The output folder is the folder that holds the input library.
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$root, llm = model$llm,
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "needs_review")
  expect_match(tr$status_reason, "untracked_input", fixed = TRUE)
  # Binding the library would be refused while it lies in the output folder.
  expect_match(tr$status_reason, "separate output directory", fixed = TRUE)
  expect_no_match(tr$status_reason, "Bind its library", fixed = TRUE)
  expect_identical(basename(unlist(first_bundle_record(tr)$untracked_inputs)), "src.rds")
})

test_that("a write folder the generated code names for itself exempts nothing it reads there", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(c("%let m = src;", "data work.out; set raw.&m; run;"))
  code <- c(sprintf("sas2r_libname_assign('raw', '%s', write_path = '%s', engine = 'sas7bdat', write = 'rds')",
                    study$input, study$input),
            "m <- 'src'", "lib_write(lib_read('raw', m), 'work', 'out')")
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
    llm = scripted_translator(study, code, libname = FALSE)$llm, execute = TRUE,
    max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "needs_review")
  expect_match(tr$status_reason, "untracked_input", fixed = TRUE)
  expect_identical(basename(unlist(first_bundle_record(tr)$untracked_inputs)), "src.rds")
})

# Quoted text is data: a member that only a quoted string names is no input.
# SAS takes a string as a dataset name or as code in a few places, and the
# scan reads no dataset there either, so there the name is the only trace.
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

test_that("a change to a file that only quoted data text names leaves the run as it was", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(quoted_data$single_quoted, files = with_lookup)
  model <- scripted_translator(study, c("out <- lib_read('raw', 'src')",
      "out$note <- 'raw.lookup'", "lib_write(out, 'work', 'out')"), reads = "raw.src",
    before_review = function() saveRDS(data.frame(x = 10:12), file.path(study$input, "lookup.rds")))
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir, llm = model$llm,
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "migration_ready")
  expect_named(first_bundle_record(tr)$input_hashes_before, "libname:raw/src.rds")
  out <- readRDS(file.path(tr$outputs_dir, "datasets", "work", "out.rds"))
  expect_identical(unique(as.character(out$note)), "raw.lookup")
})

test_that("a lookup that a hash object names in quotes is tracked through the run", {
  skip_if_not_installed("dplyr")
  code <- c("src <- lib_read('raw', 'src')", "keys <- lib_read('raw', 'lookup')",
            "lib_write(src[src$x %in% keys$x, , drop = FALSE], 'work', 'out')")
  migrate <- function(study, change) {
    model <- scripted_translator(study, code, reads = "raw.src", before_review = if (change)
      function() saveRDS(data.frame(x = 2:3), file.path(study$input, "lookup.rds")))
    suppressMessages(sas_translate(study$program,
      config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
      llm = model$llm, execute = TRUE, max_program_repair_rounds = 0L,
      max_bundle_repair_rounds = 0L))
  }
  # The lookup has a hash from before the work, so the run needs no review.
  unchanged <- migrate(source_bound_study(quoted_inputs$hash_dataset, files = with_lookup),
                       change = FALSE)
  expect_identical(unchanged$status, "migration_ready")
  record <- first_bundle_record(unchanged)
  expect_setequal(names(record$input_hashes_before),
                  c("libname:raw/lookup.rds", "libname:raw/src.rds"))
  expect_length(record$untracked_inputs, 0L)

  changed <- migrate(source_bound_study(quoted_inputs$hash_dataset, files = with_lookup),
                     change = TRUE)
  expect_identical(changed$status, "blocked")
  expect_match(first_bundle_record(changed)$condition$message, "input files changed", fixed = TRUE)
})

# SAS takes a string as a dataset name where it tests that a member is there
# as well. No row is read, so the run notes no file either, and a member that
# has gone leaves nothing to note: the name in the source is the only trace.
presence_tested <- list(
  single_quoted = "data work.out; set raw.src; has_lookup = exist('raw.lookup'); run;",
  upper_case_double_quoted = 'data work.out; set raw.src; has_lookup = EXIST("raw.lookup"); run;',
  macro_function = c("%let has_lookup = %sysfunc(exist(raw.lookup));",
                     "data work.out; set raw.src; has_lookup = &has_lookup; run;"))
presence_flag_code <- c("out <- lib_read('raw', 'src')",
  "out$has_lookup <- as.numeric(lib_exists('raw', 'lookup'))", "lib_write(out, 'work', 'out')")
presence_flag <- function(tr) {
  unique(readRDS(file.path(tr$outputs_dir, "datasets", "work", "out.rds"))$has_lookup)
}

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

test_that("a member the source tests for blocks the run when it appears or goes during the run", {
  skip_if_not_installed("dplyr")
  changes <- list(
    stays_absent = list(files = with_lookup["src"]),
    stays_present = list(files = with_lookup),
    goes = list(files = with_lookup, change = function(lookup) file.remove(lookup)),
    appears = list(files = with_lookup["src"],
                   change = function(lookup) saveRDS(data.frame(x = 1:3), lookup)),
    # Every file of a configured library is tracked, with or without the name.
    goes_from_configured = list(files = with_lookup, change = function(lookup) file.remove(lookup),
                                configured = TRUE))
  for (case in names(changes)) {
    change <- changes[[case]]
    study <- source_bound_study(presence_tested$single_quoted, files = change$files)
    lookup <- file.path(study$input, "lookup.rds")
    model <- scripted_translator(study, presence_flag_code, reads = "raw.src",
      before_review = if (!is.null(change$change)) function() change$change(lookup))
    tr <- suppressMessages(sas_translate(study$program,
      config = c(list(outputs = list(datasets = "work.out")),
                 if (isTRUE(change$configured)) list(libraries = list(sdtm = study$input))),
      out_dir = study$out_dir, llm = model$llm, execute = TRUE, max_program_repair_rounds = 0L,
      max_bundle_repair_rounds = 0L))
    record <- first_bundle_record(tr)
    if (is.null(change$change)) {
      expect_identical(tr$status, "migration_ready", info = case)
      expect_identical(presence_flag(tr), as.numeric(file.exists(lookup)), info = case)
      expect_length(record$untracked_inputs, 0L)
      expect_identical(record$input_hashes_after, record$input_hashes_before, info = case)
    } else {
      expect_identical(tr$status, "blocked", info = case)
      expect_match(record$condition$message, "input files changed", fixed = TRUE, info = case)
    }
  }
})

test_that("resume does not reuse saved work after a member the source tests for appeared or went", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(presence_tested$upper_case_double_quoted)
  lookup <- file.path(study$input, "lookup.rds")
  model <- scripted_translator(study, presence_flag_code, reads = "raw.src")
  migrate <- function(resume) {
    model$seen$asked <- character()
    suppressMessages(sas_translate(study$program,
      config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
      llm = model$llm, resume = resume, execute = TRUE, max_program_repair_rounds = 0L,
      max_bundle_repair_rounds = 0L))
  }
  first <- migrate(resume = FALSE)
  expect_identical(first$status, "migration_ready")
  expect_identical(presence_flag(first), 0)

  unchanged <- migrate(resume = TRUE)
  expect_null(unchanged$diagnostics$resume_invalidated)
  expect_length(model$seen$asked, 0L)

  for (step in c("appears", "goes")) {
    if (step == "appears") saveRDS(data.frame(x = 1:3), lookup) else file.remove(lookup)
    changed <- migrate(resume = TRUE)
    expect_false(is.null(changed$diagnostics$resume_invalidated), info = step)
    expect_identical(model$seen$asked, c("program_translation_v1", "program_review_v1"), info = step)
    expect_identical(presence_flag(changed), as.numeric(step == "appears"), info = step)
  }
})

# A name put together while the program runs leaves no name in the source.
# A test that the member is there reads no file, and neither does a listing
# of the library, so the run notes what it tested and listed.
built_presence <- list(
  sas = c("%let m = lookup;", 'data work.out; set raw.src; has_lookup = exist("raw.&m"); run;'),
  tested = c("m <- 'lookup'", "out <- lib_read('raw', 'src')",
             "out$has_lookup <- as.numeric(lib_exists('raw', m))", "lib_write(out, 'work', 'out')"),
  listed = c("out <- lib_read('raw', 'src')", "out$has_lookup <- length(lib_members('raw'))",
             "lib_write(out, 'work', 'out')"))
run_built_presence <- function(study, code, before_review = NULL, configured = FALSE) {
  if (configured) writeLines(built_presence$sas, study$program)
  suppressMessages(sas_translate(study$program,
    config = c(list(outputs = list(datasets = "work.out")),
               if (configured) list(libraries = list(raw = list(path = study$input, engine = "rds")))),
    out_dir = study$out_dir,
    llm = scripted_translator(study, code, reads = "raw.src", before_review = before_review,
                              libname = !configured)$llm,
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
}

test_that("a test for a member under a name built at run time is left for review", {
  skip_if_not_installed("dplyr")
  cases <- list(
    stays_present = list(files = with_lookup, flag = 1, where = "lookup.rds"),
    stays_absent = list(files = with_lookup["src"], flag = 0, where = "lookup"),
    goes = list(files = with_lookup, change = function(lookup) file.remove(lookup), flag = 0,
                where = "lookup"),
    appears = list(files = with_lookup["src"], flag = 1, where = "lookup.rds",
                   change = function(lookup) saveRDS(data.frame(x = 1:3), lookup)))
  for (case in names(cases)) {
    this <- cases[[case]]
    study <- source_bound_study(built_presence$sas, files = this$files)
    lookup <- file.path(study$input, "lookup.rds")
    tr <- run_built_presence(study, built_presence$tested,
      before_review = if (!is.null(this$change)) function() this$change(lookup))
    expect_identical(tr$status, "needs_review", info = case)
    expect_match(tr$status_reason, "untracked_input", fixed = TRUE, info = case)
    # The file where there is one, the place it would be where there is none.
    expect_identical(unlist(first_bundle_record(tr)$untracked_inputs),
                     file.path(study$input, this$where), info = case)
    expect_identical(presence_flag(tr), this$flag, info = case)
  }
})

test_that("a listing of a library that only a LIBNAME statement binds is left for review", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(built_presence$sas, files = with_lookup)
  tr <- run_built_presence(study, built_presence$listed)
  expect_identical(tr$status, "needs_review")
  expect_identical(unlist(first_bundle_record(tr)$untracked_inputs), study$input)
  expect_identical(presence_flag(tr), 2L)
})

test_that("a test or a listing in a configured library needs no review", {
  skip_if_not_installed("dplyr")
  for (code in c("tested", "listed")) for (files in list(with_lookup, with_lookup["src"])) {
    info <- paste(code, length(files))
    study <- source_bound_study(built_presence$sas, files = files)
    tr <- run_built_presence(study, built_presence[[code]], configured = TRUE)
    expect_identical(tr$status, "migration_ready", info = info)
    expect_length(first_bundle_record(tr)$untracked_inputs, 0L)
  }
  # Every file of the library is tracked, so a member that appears blocks the run.
  study <- source_bound_study(built_presence$sas)
  tr <- run_built_presence(study, built_presence$tested, configured = TRUE,
    before_review = function() saveRDS(data.frame(x = 1:3), file.path(study$input, "lookup.rds")))
  expect_identical(tr$status, "blocked")
})

test_that("a test for a member the run wrote itself or in WORK needs no review", {
  skip_if_not_installed("dplyr")
  study <- source_bound_study(c("data raw.made; set raw.src; run;", "%let m = made;",
    'data work.out; set raw.src; has_lookup = exist("raw.&m") + exist("work.&m"); run;'))
  tr <- suppressMessages(sas_translate(study$program,
    config = list(outputs = list(datasets = "work.out")), out_dir = study$out_dir,
    llm = scripted_translator(study, c("m <- 'made'", "out <- lib_read('raw', 'src')",
        "lib_write(out, 'raw', 'made')",
        "out$has_lookup <- as.numeric(lib_exists('raw', m)) + as.numeric(lib_exists('work', m))",
        "lib_write(out, 'work', 'out')"),
      reads = "raw.src", writes = c("raw.made", "work.out"))$llm,
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  expect_identical(tr$status, "migration_ready")
  expect_length(first_bundle_record(tr)$untracked_inputs, 0L)
  expect_identical(presence_flag(tr), 1)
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
  studies <- c(list(
    separate = source_bound_study("data work.out; set raw.src; x=x+1; run;"),
    hidden_below_configured = hidden_folder_study()),
    Filter(Negate(is.null), stats::setNames(lapply(linked_library_layouts, linked_library_study,
      env = environment()), linked_library_layouts)))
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

test_that("a link in a configured library covers its target file and nothing else", {
  expected <- list(link = c("shared/lookup.rds", "libname:raw/src.rds"),
                   copy = c("shared/lookup.rds", "libname:raw/src.rds"),
                   # The input itself is linked, so the library listing holds it once.
                   input_link = "shared/src.rds")
  made <- 0L
  for (layout in linked_library_layouts) {
    study <- linked_library_study(layout)
    if (is.null(study)) next
    made <- made + 1L
    scan <- sas_preflight(study$program, config = study$config, diagnose = "off")
    expect_identical(normalizePath(scan$inputs$path, winslash = "/"),
                     file.path(study$input, "src.rds"), info = layout)
    manifest <- input_hash_manifest(scan$project)
    expect_named(manifest, expected[[layout]], info = layout)
    expect_named(input_hash_manifest(scan$project, metadata_only = TRUE), expected[[layout]],
                 info = layout)

    # The input the SAS source reads is tracked in every layout.
    saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds"))
    expect_false(identical(input_hash_manifest(scan$project), manifest), info = layout)
  }
  if (made < length(linked_library_layouts)) skip("This file system cannot make a link")
})

test_that("a changed input beside a linked file blocks the run", {
  skip_if_not_installed("dplyr")
  made <- 0L
  for (layout in linked_library_layouts) {
    study <- linked_library_study(layout)
    if (is.null(study)) next
    made <- made + 1L
    llm <- mock_llm(list(good_review()))
    request <- llm$request
    llm$request <- function(payload) {
      saveRDS(data.frame(x = 10:12), file.path(study$input, "src.rds"))
      request(payload)
    }
    tr <- suppressMessages(sas_translate(study$program, config = study$config,
      out_dir = study$out_dir, llm = llm, execute = TRUE, max_program_repair_rounds = 0L,
      max_bundle_repair_rounds = 0L))
    expect_identical(tr$status, "blocked", info = layout)
    record <- jsonlite::read_json(list.files(
      file.path(tr$out_dir, tr$run_id, "diagnostics", "bundle_attempts"),
      "record[.]json$", recursive = TRUE, full.names = TRUE)[[1L]])
    expect_match(record$condition$message, "input files changed", fixed = TRUE, info = layout)
    expect_false(identical(record$input_hashes_before, record$input_hashes_after), info = layout)
  }
  if (made < length(linked_library_layouts)) skip("This file system cannot make a link")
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

test_that("a member the source names is tracked in each folder its library is bound to", {
  copy <- c("%macro copy(indata=);", "data work.stage; set &indata; run;", "%mend;")
  study <- source_bound_study(c(copy, "data work.out; set work.stage; run;"))
  second <- file.path(study$root, "raw2")
  dir.create(second)
  saveRDS(data.frame(x = 9), file.path(second, "src.rds"))
  # The name stands after the second LIBNAME only. Which folder a macro reads
  # is not followed, so the member is tracked in both.
  cat(sprintf("libname raw '%s';\n%%copy(indata=raw.src);\n", second),
      file = study$program, append = TRUE)
  manifest <- input_hash_manifest(sas_project(dirname(study$program)))
  expect_named(manifest, c("libname:raw/src.rds", "libname:raw/src.rds #2"))
  expect_false(identical(manifest[[1L]], manifest[[2L]]))
})

test_that("names passed to macros add no lookup of the library at each place", {
  study <- source_bound_study(c("%macro copy(indata=);", "data work.stage; set &indata; run;",
    "%mend;", rep("%copy(indata=raw.src);", 20L), "data work.out; set work.stage; run;"))
  project <- sas_project(dirname(study$program))
  resolved <- 0L
  resolve <- libref_binding_at
  local_mocked_bindings(libref_binding_at = function(...) { resolved <<- resolved + 1L; resolve(...) })
  # The table of bindings resolves each LIBNAME statement and each read the
  # scan sees. Twenty more names in macro calls must not add to that.
  effective_librefs(project)
  table_cost <- resolved
  resolved <- 0L
  expect_named(input_hash_manifest(project), "libname:raw/src.rds")
  expect_identical(resolved, table_cost)
})

test_that("a named member is looked up only in a folder that holds a file of its name", {
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  # One libref, three folders. One member lies in two of them, one is stored
  # in two formats, and one has a file name in upper case.
  stored <- list(batch1 = c("a1.rds", "a1.xpt", "a2.rds", "both.rds"),
                 batch2 = c("B1.RDS", "b2.rds"), batch3 = c("c1.rds", "both.rds"))
  named <- list(batch1 = c("a1", "a2", "both"), batch2 = c("b1", "b2"), batch3 = "c1")
  sas <- c("%macro copy(indata=);", "data work.stage; set &indata; run;", "%mend;")
  for (batch in names(stored)) {
    dir.create(file.path(root, batch))
    for (file in stored[[batch]]) saveRDS(data.frame(x = 1), file.path(root, batch, file))
    sas <- c(sas, sprintf("libname raw '%s';", file.path(root, batch)),
             sprintf("%%copy(indata=raw.%s);", named[[batch]]))
  }
  program <- file.path(root, "study", "program.sas")
  dir.create(dirname(program))
  writeLines(sas, program)
  project <- sas_project(dirname(program))

  looked_up <- 0L
  look_up <- sas2r_lib_member_file
  local_mocked_bindings(sas2r_lib_member_file = function(...) {
    looked_up <<- looked_up + 1L
    look_up(...)
  })
  scan <- input_manifest_scan(project)
  # The file of the library's own format stands for a member stored twice.
  expect_setequal(scan$files, file.path(root, c("batch1/a1.rds", "batch1/a2.rds", "batch1/both.rds",
    "batch2/B1.RDS", "batch2/b2.rds", "batch3/c1.rds", "batch3/both.rds")))
  expect_setequal(names(scan$manifest), c("libname:raw/a1.rds", "libname:raw/a2.rds",
    "libname:raw/both.rds", "libname:raw/both.rds #2", "libname:raw/B1.RDS", "libname:raw/b2.rds",
    "libname:raw/c1.rds"))
  # Six names and three folders make eighteen pairs; seven of them have a file.
  expect_identical(looked_up, 7L)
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
