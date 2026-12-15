fixture_ir <- function() parse_data_step({
  u <- sas_units(sas_statements(
    "data out; set adam.adsl; where saffl = 'Y';\nbmi = wt / 2;\nif age ge 65 then agegr = 'E';\nif bad lt 0 then delete;\nkeep usubjid bmi agegr; run;"))
  u[u$unit_type == "data_step", ]
})

test_that("emitted code is complete, ordered, and parseable", {
  em <- emit_data_step(fixture_ir(), src_file = "01.sas")
  expect_no_error(parse(text = em$code))
  expect_match(em$code, 'lib_read("adam", "adsl")', fixed = TRUE)
  expect_match(em$code, 'dplyr::filter(chr_cmp(', fixed = TRUE)
  expect_match(em$code, '"Y", "==")', fixed = TRUE)
  expect_match(em$code, "mutate(bmi = wt / 2)", fixed = TRUE)
  expect_match(em$code, "filter\\(!\\(\\(is.na\\(bad\\) \\| bad < 0\\)\\)\\)")
  expect_match(em$code, "select(dplyr::everything() & c(usubjid, bmi, agegr))", fixed = TRUE)
  expect_match(em$code, "# sas L1")
  expect_type(em$stmt_map, "integer")
  expect_type(em$flags, "character")
})

test_that("emitted code executes with SAS semantics", {
  skip_if_not_installed("dplyr")
  em <- emit_data_step(fixture_ir())
  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(work = list(read_path = withr::local_tempdir(),
                                        write_path = withr::local_tempdir(),
                                        engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) tibble::tibble(
    usubjid = c("A", "B", "C", "D"),
    saffl = c("Y", "Y", "N", "Y"),
    wt = c(80, 60, 70, 90),
    age = c(70, 40, 50, NA),
    bad = c(1, NA, 1, 2))
  eval(parse(text = em$code), envir = e)
  out <- get("out", envir = e)
  # C dropped by where; B dropped by if_delete (bad is NA -> SAS lt includes missing)
  expect_identical(out$usubjid, c("A", "D"))
  expect_identical(as.vector(out$agegr), c("E", NA))   # age NA fails ge 65 in SAS too
  expect_identical(names(out), c("usubjid", "bmi", "agegr"))
})

test_that("if_assign on an existing variable preserves prior values", {
  ir <- parse_data_step({
    u <- sas_units(sas_statements(
      "data x; set w.t; flag = 'N'; if age ge 65 then flag = 'Y'; run;"))
    u[u$unit_type == "data_step", ]
  })
  em <- emit_data_step(ir)
  expect_match(em$code, "mutate\\(flag = sas_if_else\\(\\(!is.na\\(age\\) & age >= 65\\), \"Y\", flag\\)\\)")
})

test_that("non-work output emits lib_write", {
  ir <- parse_data_step({
    u <- sas_units(sas_statements("data adam.new; set w.t; run;"))
    u[u$unit_type == "data_step", ]
  })
  expect_match(emit_data_step(ir)$code, 'lib_write\\(new, "adam", "new"\\)')
})

test_that("drop and rename statements emit properly", {
  ir <- parse_data_step({
    u <- sas_units(sas_statements(
      "data out; set in.ds; drop bad_var other_var; rename old_id = new_id; run;"))
    u[u$unit_type == "data_step", ]
  })
  em <- emit_data_step(ir)
  expect_match(em$code, "select\\(-c\\(bad_var, other_var\\)\\)")
  expect_match(em$code, "rename\\(new_id = old_id\\)")
})

test_that("emit_data_step stops on invalid ir route or blockers", {
  # invalid route
  ir_invalid <- structure(list(route = "merge", blockers = tibble::tibble(stmt_id = integer(), reason = character())),
                          class = "sas2r_ir")
  expect_error(emit_data_step(ir_invalid))

  # with blockers
  ir_blocked <- structure(list(route = "datastep", blockers = tibble::tibble(stmt_id = 1L, reason = "retain")),
                          class = "sas2r_ir")
  expect_error(emit_data_step(ir_blocked))
})

test_that("sas_cond_to_r and split_ds helper functions work", {
  expect_identical(sas_cond_to_r("x = 1"), "(!is.na(x) & x == 1)")
  # R2-1: In-list condition does not drop missing-value wrapping on sibling comparisons
  expect_identical(sas_cond_to_r("visit in (1, 2) and age ge 65"),
                   "visit %in% c(1, 2) & (!is.na(age) & age >= 65)")
  expect_identical(split_ds("work.test"), c(lib = "work", member = "test"))
  expect_identical(split_ds("test"), c(lib = "work", member = "test"))
})

test_that("if_assign preserves existing input columns across non-matching rows", {
  # R2-4: input column retention
  ir <- parse_data_step({
    u <- sas_units(sas_statements("data out; set in.ds; if age >= 65 then agegr = 'E'; run;"))
    u[u$unit_type == "data_step", ]
  })
  em <- emit_data_step(ir)
  expect_match(em$code, "if \\(\"agegr\" %in% names\\(dplyr::pick\\(dplyr::everything\\(\\)\\)\\)\\)")

  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(work = list(read_path = withr::local_tempdir(),
                                        write_path = withr::local_tempdir(),
                                        engine = "rds", write = "rds"))

  # Case 1: agegr already exists on input
  e$lib_read <- function(libref, member) tibble::tibble(age = c(70, 40), agegr = c("OLD", "YOUNG"))
  eval(parse(text = em$code), envir = e)
  out1 <- get("out", envir = e)
  expect_identical(out1$agegr, c("E", "YOUNG"))


  # Case 2: agegr does not exist on input
  e$lib_read <- function(libref, member) tibble::tibble(age = c(70, 40))
  eval(parse(text = em$code), envir = e)
  out2 <- get("out", envir = e)
  expect_identical(as.vector(out2$agegr), c("E", NA))
})

test_that("data _null_ steps are blocked as null_step_deferred", {
  # R2-3: data _null_
  ir <- parse_data_step({
    u <- sas_units(sas_statements("data _null_; set work.x; y = 1; run;"))
    u[u$unit_type == "data_step", ]
  })
  expect_identical(ir$blockers$reason, "null_step_deferred")
})

test_that("T1 emission is case-insensitive about variable names, like SAS", {
  skip_if_not_installed("dplyr")
  # SAS resolves names case-insensitively: lowercase source against an
  # uppercase dataset is the everyday clinical mix and must execute.
  u <- sas_units(sas_statements("data adam.out1; set adam.adsl; aval_double = aval * 2; run;"))
  ir <- parse_data_step(u[u$unit_type == "data_step", ])
  em <- emit_data_step(ir)
  expect_match(em$code, "sas2r_fold_names")

  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(
    adam = list(path = withr::local_tempdir(), engine = "rds", write = "rds"))
  e$lib_read <- function(...) tibble::tibble(USUBJID = c("01", "02"), AVAL = c(10, 20))
  eval(parse(text = em$code), envir = e)
  out <- get("out1", envir = e)
  expect_identical(out$aval_double, c(20, 40))
})

run_data_step_emission <- function(src, input, name = "out") {
  u <- sas_units(sas_statements(src))
  em <- emit_data_step(parse_data_step(u[u$unit_type == "data_step", ]))
  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(work = list(read_path = withr::local_tempdir(),
                                        write_path = withr::local_tempdir(),
                                        engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) input
  eval(parse(text = em$code), envir = e)
  get(name, envir = e)
}

test_that("KEEP leaves the kept variables in the order the dataset has them", {
  skip_if_not_installed("dplyr")
  # A KEEP statement names variables; it does not move them.
  out <- run_data_step_emission("data out; set work.src; keep b a; run;",
    tibble::tibble(a = 1, b = 2, c = 3))
  expect_identical(names(out), c("a", "b"))

  # A variable the step creates comes after the ones it read.
  made <- run_data_step_emission("data out; set work.src; d = a + b; keep d c a; run;",
    tibble::tibble(a = 1, b = 2, c = 3))
  expect_identical(names(made), c("a", "c", "d"))
  expect_identical(made$d, 3)
})

test_that("KEEP still stops on a variable the dataset does not have", {
  skip_if_not_installed("dplyr")
  expect_error(run_data_step_emission("data out; set work.src; keep a nosuch; run;",
    tibble::tibble(a = 1, b = 2)), "nosuch")
})

test_that("a comparison with the ordinary missing value leaves special missing values out", {
  skip_if_not_installed("dplyr")
  special <- tibble::tibble(
    key = c(NA_real_, haven::tagged_na("a"), haven::tagged_na("b"), 1), obs = 1:4)
  out <- run_data_step_emission("data out; set work.src; where key=.; run;", special)
  expect_identical(out$obs, 1L)
  rest <- run_data_step_emission("data out; set work.src; where key ne .; run;", special)
  expect_identical(rest$obs, 2:4)
})

test_that("a flag computed from a quotient follows SAS division by zero", {
  skip_if_not_installed("dplyr")
  out <- run_data_step_emission("data out; set work.src; ratio=10/denom; pos=(ratio>0); run;",
    tibble::tibble(denom = c(0, 1)))
  expect_identical(out$ratio, c(NA, 10))
  expect_identical(out$pos, c(0, 1))
})

test_that("a flag from a quotient tested with IN holds only 0 and 1", {
  skip_if_not_installed("dplyr")
  src <- tibble::tibble(num = c(6, 10, 5, 2), den = c(3, 1, 0, 2))
  out <- run_data_step_emission(paste(
    "data out; set work.src; flag = num / den in (., 2); control = (num / den) in (., 2);",
    "plain = num / den in (1, 2); run;"), src)
  expect_identical(out$control, c(1, 0, 1, 0))
  expect_identical(out$flag, out$control)
  expect_identical(out$plain, c(1, 0, 0, 1))
  kept <- run_data_step_emission("data out; set work.src; where num / den in (., 2); run;", src)
  expect_identical(kept$num, c(6, 5))
})

test_that("special missing values in a WHERE list and an assignment follow SAS", {
  skip_if_not_installed("dplyr")
  special <- tibble::tibble(
    key = c(NA_real_, haven::tagged_na("a"), haven::tagged_na("b"), 1), obs = 1:4)
  listed <- run_data_step_emission("data out; set work.src; where key in (., .A); run;", special)
  expect_identical(listed$obs, 1:2)
  ordinary <- run_data_step_emission("data out; set work.src; where key in (., 1); run;", special)
  expect_identical(ordinary$obs, c(1L, 4L))
  flagged <- run_data_step_emission(
    "data out; set work.src; is_a = (key = .A); reason = .B; run;", special)
  expect_identical(flagged$is_a, c(0, 1, 0, 0))
  expect_identical(haven::na_tag(flagged$reason), rep("b", 4L))
  expect_named(flagged, c("key", "obs", "is_a", "reason"))
})

test_that("each assignment is followed by the length and label of its variable", {
  step <- function(text) emit_data_step(parse_data_step({
    u <- sas_units(sas_statements(text))
    u[u$unit_type == "data_step", ]
  }))$code
  lines <- function(text) trimws(sub("\\s*#.*$", "", strsplit(step(text), "\n", fixed = TRUE)[[1L]]))
  # The statements run over the dataset read, which describes its variables.
  code <- lines("data out; set a; c = 'B';\nif id = 2 then n = 1;\nhit = (c = 'AB');\nkeep id c n; run;")
  expect_identical(code[1:3], c('out <- lib_read("work", "a") |>', "sas2r_fold_names()", "out <- out |>"))
  # At once, whatever the variable is called and whatever reads it next: the
  # length of the first quoted literal for a variable the dataset lacks, the
  # dataset's own for one it has.
  expect_identical(code[c(4, 5)], c('dplyr::mutate(c = "B") |>',
    'sas_attrib(assigned = "c", lengths = c(c = "$1"), like = out) |>'))
  expect_identical(code[7L], 'sas_attrib(assigned = "n", like = out) |>')
  expect_match(code[8L], "dplyr::mutate(hit = ", fixed = TRUE)
  expect_identical(code[9L], 'sas_attrib(assigned = "hit", like = out) |>')
  expect_match(code[10L], "dplyr::select(", fixed = TRUE)
  # The first statement that assigns fixes the length, also under a condition
  # and for every later assignment: a literal by its own length, another
  # variable by the length that variable has when the step runs.
  code <- lines("data out; set a; if id = 9 then sev = 'MILD';\nsev = 'SEVERE';\nx = Sev;\nx = 'LONGER';\nrun;")
  expect_identical(grep("sas_attrib", code, value = TRUE), c(
    rep('sas_attrib(assigned = "sev", lengths = c(sev = "$4"), like = out) |>', 2L),
    'sas_attrib(assigned = "x", copied = c(x = "sev"), like = out) |>',
    'sas_attrib(assigned = "x", copied = c(x = "sev"), like = out)'))
  # Only a first value that is one variable and no more names it; a variable
  # assigned to itself, or first assigned anything else, names none.
  code <- lines("data out; set a; if id = 1 then y = base;\nz = 'N';\nz = base;\nv = V;\nw = base || 'X';\nw = base;\nrun;")
  expect_identical(grep("sas_attrib", code, value = TRUE), c(
    'sas_attrib(assigned = "y", copied = c(y = "base"), like = out) |>',
    rep('sas_attrib(assigned = "z", lengths = c(z = "$1"), like = out) |>', 2L),
    'sas_attrib(assigned = "v", like = out) |>',
    'sas_attrib(assigned = "w", like = out) |>', 'sas_attrib(assigned = "w", like = out)'))
  measured <- function(value) {
    found <- regmatches(step(sprintf("data out; set a; v = %s; run;", value)), regexpr('c\\(v = "\\$[0-9]+"\\)', step(
      sprintf("data out; set a; v = %s; run;", value))))
    if (length(found)) found else NA_character_
  }
  expect_identical(measured("'it''s'"), 'c(v = "$4")')
  expect_identical(measured('"say ""hi"""'), 'c(v = "$8")')
  expect_identical(measured("''"), 'c(v = "$1")')
  expect_identical(measured("'AB  '"), 'c(v = "$4")')
  # Not one character literal, or text whose byte count the encoding decides.
  for (value in c("'a' || 'b'", "upcase('ab')", "12", "other", "'caf\u00e9'")) {
    expect_identical(measured(value), NA_character_, info = value)
  }
  # RENAME moves the declared length with the variable.
  code <- lines("data out; set a; keep id code; rename code = key id = subject; run;")
  expect_identical(utils::tail(code, 3L)[1:2], c("dplyr::rename(key = code, subject = id) |>",
    'sas_attrib(renamed = c(key = "code", subject = "id"))'))
  # A step that neither assigns nor renames reads and writes as before.
  code <- step("data out; set a; where x > 1; keep x; run;")
  expect_false(grepl("sas_attrib", code, fixed = TRUE))
  expect_match(code, 'out <- lib_read("work", "a") |>\n  sas2r_fold_names() |>\n  dplyr::filter', fixed = TRUE)
})

# A project of one program over made-up rds datasets, translated by rule and
# run: the saved WORK datasets, the notes of the run and the report text.
rule_run <- function(datasets, program, members, envir = parent.frame()) {
  withr::local_options(list(sas2r.progress = FALSE))
  root <- normalizePath(withr::local_tempdir(.local_envir = envir))
  raw <- file.path(root, "raw")
  dir.create(raw)
  for (name in names(datasets)) saveRDS(datasets[[name]], file.path(raw, paste0(name, ".rds")))
  src <- file.path(root, "study.sas")
  writeLines(program, src)
  cfg <- list(libraries = list(raw = list(path = raw, engine = "rds")),
    outputs = list(datasets = paste0("work.", members)))
  tr <- suppressMessages(sas_translate(src, config = cfg, out_dir = file.path(root, "run"), llm = NULL,
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
  out <- file.path(tr$outputs_dir, "datasets", "work")
  list(data = structure(lapply(members, function(m) readRDS(file.path(out, paste0(m, ".rds")))), names = members),
       notes = jsonlite::read_json(tr$report_json_path)$log_notes$study,
       text = paste(readLines(tr$report_path, warn = FALSE), collapse = "\n"))
}
truncation <- function(operation, variable, width, longest, cut, values, times = 1L) {
  list(note = "character_truncation", operation = operation, variable = variable, width = width,
       longest = longest, cut = cut, values = values, multibyte = 0L, times = times)
}

test_that("an assignment keeps the declared length and label through the steps that follow", {
  skip_if_not_installed("dplyr")
  first <- sas_attrib(data.frame(id = c(1, 2), code = c("A", "A")),
    lengths = c(code = "$2"), labels = c(code = "First"))
  later <- data.frame(id = c(1, 2), code = c("ABCD", "EFGH"))
  for (update in list(character(), "if id=2 then code='B';", "if id=2 then code='BCD';", "code='BCD';")) {
    info <- paste(update, collapse = " ")
    run <- rule_run(list(first = first, later = later), c("data work.mid; set raw.first;", update, "run;",
      "data work.enddata; merge work.mid raw.later; by id; run;",
      "data work.flagged; set work.enddata; isab=(code='AB'); run;"), c("mid", "flagged"))
    mid <- run$data$mid; flagged <- run$data$flagged
    # The intermediate dataset, as the next step reads it.
    expected <- if (!length(update)) c("A", "A") else if (grepl("^if", update)) {
      c("A", if (grepl("BCD", update)) "BC" else "B")
    } else c("BC", "BC")
    expect_identical(as.vector(mid$code), expected, info = info)
    expect_identical(attr(mid$code, "sas2r_length"), c(code = 2L), info = info)
    expect_identical(attr(mid$code, "label"), "First", info = info)
    # The merge reads the second dataset at the first one's length.
    expect_identical(as.vector(flagged$code), c("AB", "EF"), info = info)
    expect_identical(flagged$isab, c(1, 0), info = info)
    expect_identical(attr(flagged$code, "label"), "First", info = info)
    # Each loss is counted where it happened; no value is written down.
    cut_at <- if (!length(update) || !grepl("BCD", update)) 0L else if (grepl("^if", update)) 1L else 2L
    expect_identical(run$notes, c(if (cut_at) list(truncation("assignment", "code", 2L, 3L, cut_at, 2L)),
      list(truncation("MERGE", "code", 2L, 4L, 2L, 2L))), info = info)
    expect_match(run$text, "study: MERGE cut 2 of 2 values of code to its length of 2 bytes. The longest held 4 bytes.",
                 fixed = TRUE, info = info)
    expect_identical(grepl("An assignment cut", run$text, fixed = TRUE), cut_at > 0L, info = info)
    expect_false(grepl("ABCD|EFGH|BCD", gsub("code='BCD'", "", run$text, fixed = TRUE)), info = info)
  }
})

test_that("a value is cut before the next statement tests it, whatever its variable is called", {
  skip_if_not_installed("dplyr")
  # `c` and `list` are R functions as well as SAS variable names.
  first <- sas_attrib(data.frame(id = c(1, 2), c = "A", list = "A", code = "A"),
    lengths = c(c = "$2", list = "$2", code = "$2"))
  run <- rule_run(list(first = first), c(
    "data work.a; set raw.first; c='ABCD'; hit=(c='AB'); keep id c hit; run;",
    "data work.b; set raw.first; list='ABCD'; hit=(list='AB'); keep id list hit; run;",
    "data work.d; set raw.first; code='ABCD'; hit=(code='AB'); keep id code hit; run;"), c("a", "b", "d"))
  for (case in list(c("a", "c"), c("b", "list"), c("d", "code"))) {
    saved <- run$data[[case[[1L]]]]
    expect_identical(as.vector(saved[[case[[2L]]]]), c("AB", "AB"), info = case[[2L]])
    expect_identical(saved$hit, c(1, 1), info = case[[2L]])
    expect_true(list(truncation("assignment", case[[2L]], 2L, 4L, 2L, 2L)) %in% run$notes, info = case[[2L]])
  }
})

test_that("the first literal assigned to a new variable fixes its length", {
  skip_if_not_installed("dplyr")
  ids <- data.frame(id = c(1, 2))
  has_code <- data.frame(id = c(1, 2), code = c("LONGER", "LONGER"))
  run <- rule_run(list(ids = ids, has = has_code, more = data.frame(id = 3, code = "ABCDEF")), c(
    "data work.a; set raw.ids; code='AB'; if id=2 then code='ABCD'; hit=(code='AB'); run;",
    "data work.b; set raw.ids; if id=1 then code='A'; if id=2 then code='LONG'; hit=(code='L'); run;",
    # The first branch selects no row and still fixes the length.
    "data work.d; set raw.ids; if id=9 then code='AB'; if id=2 then code='ABCD'; hit=(code='AB'); run;",
    # A variable the dataset read has keeps its own length, which R does not know.
    "data work.e; set raw.has; code='AB'; if id=2 then code='ABCD'; hit=(code='AB'); run;",
    # A first value whose length R does not know fixes none.
    "data work.f; set raw.has; other=code; if id=2 then other='ABCDEFGH'; run;",
    # The length goes on to the datasets a later step reads after this one.
    "data work.g; merge work.a raw.more; by id; run;"), c("a", "b", "d", "e", "f", "g"))
  expect_identical(as.vector(run$data$a$code), c("AB", "AB"))
  expect_identical(run$data$a$hit, c(1, 1))
  expect_identical(attr(run$data$a$code, "sas2r_length"), c(code = 2L))
  expect_identical(as.vector(run$data$b$code), c("A", "L"))
  expect_identical(run$data$b$hit, c(0, 1))
  expect_identical(as.vector(run$data$d$code), c(NA, "AB"))
  expect_identical(run$data$d$hit, c(0, 1))
  expect_identical(as.vector(run$data$e$code), c("AB", "ABCD"))
  expect_identical(run$data$e$hit, c(1, 0))
  expect_null(attr(run$data$e$code, "sas2r_length"))
  expect_identical(as.vector(run$data$f$other), c("LONGER", "ABCDEFGH"))
  expect_identical(as.vector(run$data$g$code), c("AB", "AB", "AB"))
  expect_identical(run$notes, list(truncation("assignment", "code", 2L, 4L, 2L, 3L, times = 2L),
    truncation("assignment", "code", 1L, 4L, 1L, 2L), truncation("MERGE", "code", 2L, 6L, 1L, 1L)))
})

test_that("a new variable first assigned another variable takes that variable's length", {
  skip_if_not_installed("dplyr")
  ids <- data.frame(id = c(1, 2))
  declared <- sas_attrib(data.frame(id = c(1, 2), code = c("A", "A"), wide = c("WXYZ", "WXYZ")),
    lengths = c(code = "$2", wide = "$4"), labels = c(wide = "Wide"))
  later <- data.frame(id = c(1, 2), key = c("ABCD", "EFGH"))
  members <- c("direct", "copied", "short", "merged", "flagged", "wider", "chain", "never", "moved", "unknown", "num")
  run <- rule_run(list(ids = ids, declared = declared, later = later), c(
    # The same step with the first value given as a literal and as a variable.
    "data work.direct; set raw.ids; result='AB'; if id=2 then result='ABCD'; hit=(result='AB'); run;",
    "data work.copied; set raw.ids; base='AB'; result=base; if id=2 then result='ABCD'; hit=(result='AB'); run;",
    # A declared variable whose values are shorter than its length, copied,
    # written to WORK and read first by a MERGE.
    "data work.short; set raw.declared; key=code; keep id key; run;",
    "data work.merged; merge work.short raw.later; by id; run;",
    "data work.flagged; set work.merged; hit=(key='AB'); run;",
    # A variable the dataset read has keeps its own, longer length.
    "data work.wider; set raw.declared; wide=code; if id=2 then wide='ABCDEF'; run;",
    # From one new variable to the next, in another letter case.
    "data work.chain; set raw.declared; a=code; b=A; if id=2 then b='LONGER'; run;",
    # A first assignment no row takes still fixes the length.
    "data work.never; set raw.declared; if id=9 then part=code; part='LONG'; run;",
    # The length goes with the variable through a RENAME.
    "data work.moved; set raw.declared; key=code; if id=2 then key='XYZ'; rename key=k2; keep id key; run;",
    # A variable whose length R does not know gives none, and a number has none.
    "data work.unknown; set raw.later; y=key; if id=2 then y='LONGERTEXT'; run;",
    "data work.num; set raw.declared; m=id; m=m+1; run;"), members)
  for (member in c("direct", "copied")) {
    expect_identical(as.vector(run$data[[member]]$result), c("AB", "AB"), info = member)
    expect_identical(run$data[[member]]$hit, c(1, 1), info = member)
    expect_identical(attr(run$data[[member]]$result, "sas2r_length"), c(result = 2L), info = member)
  }
  expect_identical(as.vector(run$data$short$key), c("A", "A"))
  expect_identical(attr(run$data$short$key, "sas2r_length"), c(key = 2L))
  expect_identical(as.vector(run$data$merged$key), c("AB", "EF"))
  expect_identical(run$data$flagged$hit, c(1, 0))
  expect_identical(as.vector(run$data$wider$wide), c("A", "ABCD"))
  expect_identical(attr(run$data$wider$wide, "sas2r_length"), c(wide = 4L))
  expect_identical(attr(run$data$wider$wide, "label"), "Wide")
  expect_identical(attr(run$data$chain$a, "sas2r_length"), c(a = 2L))
  expect_identical(as.vector(run$data$chain$b), c("A", "LO"))
  expect_identical(attr(run$data$chain$b, "sas2r_length"), c(b = 2L))
  expect_identical(as.vector(run$data$never$part), c("LO", "LO"))
  expect_identical(names(run$data$moved), c("id", "k2"))
  expect_identical(as.vector(run$data$moved$k2), c("A", "XY"))
  expect_identical(attr(run$data$moved$k2, "sas2r_length"), c(k2 = 2L))
  expect_identical(as.vector(run$data$unknown$y), c("ABCD", "LONGERTEXT"))
  expect_null(attr(run$data$unknown$y, "sas2r_length"))
  expect_identical(run$data$num$m, c(2, 3))
  # Each cut is counted where it happened, under the variable that was cut.
  expect_identical(run$notes, list(truncation("assignment", "result", 2L, 4L, 2L, 4L, times = 2L),
    truncation("MERGE", "key", 2L, 4L, 2L, 2L), truncation("assignment", "wide", 4L, 6L, 1L, 2L),
    truncation("assignment", "b", 2L, 6L, 1L, 2L), truncation("assignment", "part", 2L, 4L, 2L, 2L),
    truncation("assignment", "key", 2L, 3L, 1L, 2L)))
})

test_that("a variable the step makes has no label, whatever column its value came from", {
  skip_if_not_installed("dplyr")
  first <- sas_attrib(data.frame(id = c(1, 2), code = c("A", "B"), other = c("WXYZ", "WXYZ"), n = c(1, 2),
    plain = c("p", "q")), lengths = c(code = "$2", other = "$4"), labels = c(code = "Code", other = "Other", n = "Count"))
  long <- data.frame(id = c(1, 2), code = c("LONGVALUE", "LONGVALUE"))
  run <- rule_run(list(first = first, long = long), c(
    # Made by a copy, by a calculation, by a literal and then a copy, and under a condition.
    "data work.made; set raw.first; key=code; m=n+1; lit='AB'; lit=other; if id=2 then part=code; run;",
    # A variable the dataset has keeps its own label, or none, whatever is assigned to it.
    "data work.kept; set raw.first; n=n+1; code=other; plain=code; run;",
    # After a RENAME the new variable still has none and the old one its own.
    "data work.moved; set raw.first; key=code; rename key=k2 n=count; keep id key n; run;",
    # The next step reads the variables as they were written.
    "data work.later; set work.made; key='X'; m=m*2; keep id key m; run;",
    # A copy renamed to the name of its source is not that variable: the
    # length declared for `code` says nothing about `plain`.
    "data work.back; set raw.first; plain=code; drop code; rename plain=code; keep id plain; run;",
    "data work.merged; merge work.back raw.long; by id; run;"),
    c("made", "kept", "moved", "later", "back", "merged"))
  labels <- function(member) Filter(Negate(is.null), lapply(run$data[[member]], attr, "label"))
  expect_identical(labels("made"), list(code = "Code", other = "Other", n = "Count"))
  expect_identical(attributes(run$data$made$key), list(sas2r_length = c(key = 2L)))
  expect_identical(run$data$made$m, c(2, 3))
  expect_identical(as.vector(run$data$made$lit), c("WX", "WX"))
  expect_identical(attributes(run$data$made$lit), list(sas2r_length = c(lit = 2L)))
  expect_identical(labels("kept"), list(code = "Code", other = "Other", n = "Count"))
  expect_null(attributes(run$data$kept$plain))
  expect_identical(labels("moved"), list(count = "Count"))
  expect_identical(attributes(run$data$moved$k2), list(sas2r_length = c(k2 = 2L)))
  expect_length(labels("later"), 0L)
  expect_identical(run$data$later$m, c(4, 6))
  expect_null(attributes(run$data$back$code))
  expect_identical(as.vector(run$data$merged$code), c("LONGVALUE", "LONGVALUE"))
  expect_identical(run$notes, list(truncation("assignment", "lit", 2L, 4L, 2L, 2L),
    truncation("assignment", "code", 2L, 4L, 2L, 2L)))
})

test_that("a renamed variable keeps its length for the SET and MERGE that follow", {
  skip_if_not_installed("dplyr")
  first <- sas_attrib(data.frame(id = c(1, 2), code = c("A", "A")),
    lengths = c(code = "$2"), labels = c(code = "First"))
  later <- data.frame(id = c(1, 2), key = c("ABCD", "EFGH"))
  run <- rule_run(list(first = first, later = later), c(
    "data work.renamed; set raw.first; keep id code; rename code=key; run;",
    "data work.merged; merge work.renamed raw.later; by id; run;",
    "data work.flagged; set work.merged; hit=(key='AB'); run;",
    # A variable made in the step and renamed at its end.
    "data work.made; set raw.first; flag='N'; rename flag=mark; run;",
    "data work.marked; merge work.made raw.later(in=b); by id; run;"), c("renamed", "merged", "flagged", "made"))
  expect_identical(attr(run$data$renamed$key, "sas2r_length"), c(key = 2L))
  expect_identical(attr(run$data$renamed$key, "label"), "First")
  expect_identical(as.vector(run$data$merged$key), c("AB", "EF"))
  expect_identical(as.vector(run$data$flagged$key), c("AB", "EF"))
  expect_identical(run$data$flagged$hit, c(1, 0))
  expect_identical(attr(run$data$made$mark, "sas2r_length"), c(mark = 1L))
  expect_identical(run$notes, list(truncation("MERGE", "key", 2L, 4L, 2L, 2L)))
})

test_that("a cut is counted when its assignment runs, and the label stays the variable's", {
  skip_if_not_installed("dplyr")
  first <- sas_attrib(data.frame(id = c(1, 2), code = "A", other = c("ABCD", "EFGH")),
    lengths = c(code = "$2", other = "$4"), labels = c(code = "First", other = "Other"))
  counted <- function(statements) rule_run(list(first = first),
    c("data work.out; set raw.first;", statements, "run;"), "out")
  # Overwritten by the next statement: both rows were cut first.
  run <- counted("code='ABC'; code='X';")
  expect_identical(as.vector(run$data$out$code), c("X", "X"))
  expect_identical(run$notes, list(truncation("assignment", "code", 2L, 3L, 2L, 2L)))
  # A row deleted afterwards was cut too.
  run <- counted("code='ABCDE'; if id=1 then delete;")
  expect_identical(as.vector(run$data$out$code), "AB")
  expect_identical(run$notes, list(truncation("assignment", "code", 2L, 5L, 2L, 2L)))
  # A branch no row takes assigns nothing.
  run <- counted("if id=9 then code='ABCDE';")
  expect_identical(as.vector(run$data$out$code), c("A", "A"))
  expect_null(run$notes)
  # Two assignments that cut are one line of the report, which says so.
  run <- counted("code='ABC'; code='ABCDE';")
  expect_identical(run$notes, list(truncation("assignment", "code", 2L, 5L, 4L, 4L, times = 2L)))
  expect_match(run$text, "study: 2 assignments cut 4 of 4 values of code to its length of 2 bytes.", fixed = TRUE)
  # `code = other;` brings the values of `other`, not its label.
  run <- counted("code=other;")
  expect_identical(as.vector(run$data$out$code), c("AB", "EF"))
  expect_identical(attr(run$data$out$code, "label"), "First")
  expect_identical(attr(run$data$out$other, "label"), "Other")
})
