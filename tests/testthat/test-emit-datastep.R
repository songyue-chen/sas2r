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
  expect_identical(out$agegr, c("E", NA))   # age NA fails ge 65 in SAS too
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
  expect_identical(out2$agegr, c("E", NA))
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

test_that("a step that assigns gives the assigned variables what the dataset read declares", {
  step <- function(text) emit_data_step(parse_data_step({
    u <- sas_units(sas_statements(text))
    u[u$unit_type == "data_step", ]
  }))$code
  lines <- function(text) trimws(sub("\\s*#.*$", "", strsplit(step(text), "\n", fixed = TRUE)[[1L]]))
  # After the last assignment, before the statements that pick the variables.
  code <- lines("data out; set a; code = 'B';\nif id = 2 then n = 1;\nkeep id code n; run;")
  expect_identical(code[1:3], c('out <- lib_read("work", "a") |>', "sas2r_fold_names()", "out <- out |>"))
  expect_identical(grep("sas_attrib(like = out)", code, fixed = TRUE), 6L)
  expect_match(code[7L], "dplyr::select(", fixed = TRUE)
  # Before the first statement that reads an assigned variable, so the test
  # sees the value as SAS holds it; once more after the assignments that follow.
  code <- lines("data out; set a; code = 'BCD';\nif code = 'BC' then hit = 1;\nx = 1; run;")
  expect_identical(grep("sas_attrib(like = out)", code, fixed = TRUE), c(5L, 8L))
  expect_match(code[6L], "hit = ", fixed = TRUE)
  # A step that assigns nothing reads and writes as before.
  code <- step("data out; set a; where x > 1; keep x; run;")
  expect_false(grepl("sas_attrib", code, fixed = TRUE))
  expect_match(code, 'out <- lib_read("work", "a") |>\n  sas2r_fold_names() |>\n  dplyr::filter', fixed = TRUE)
})

test_that("an assignment keeps the declared length and label through the steps that follow", {
  skip_if_not_installed("dplyr")
  withr::local_options(list(sas2r.progress = FALSE))
  migrate <- function(update) {
    root <- normalizePath(withr::local_tempdir(.local_envir = parent.frame()))
    raw <- file.path(root, "raw")
    dir.create(raw)
    first <- sas_attrib(data.frame(id = c(1, 2), code = c("A", "A")),
      lengths = c(code = "$2"), labels = c(code = "First"))
    saveRDS(first, file.path(raw, "first.rds"))
    saveRDS(data.frame(id = c(1, 2), code = c("ABCD", "EFGH")), file.path(raw, "later.rds"))
    src <- file.path(root, "study.sas")
    writeLines(c("data work.mid; set raw.first;", update, "run;",
      "data work.enddata; merge work.mid raw.later; by id; run;",
      "data work.flagged; set work.enddata; isab=(code='AB'); run;"), src)
    cfg <- list(libraries = list(raw = list(path = raw, engine = "rds")),
      outputs = list(datasets = c("work.mid", "work.enddata", "work.flagged")))
    tr <- suppressMessages(sas_translate(src, config = cfg, out_dir = file.path(root, "run"), llm = NULL,
      execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))
    out <- file.path(tr$outputs_dir, "datasets", "work")
    list(mid = readRDS(file.path(out, "mid.rds")), flagged = readRDS(file.path(out, "flagged.rds")),
         report = jsonlite::read_json(tr$report_json_path), status = tr$status,
         text = paste(readLines(tr$report_path, warn = FALSE), collapse = "\n"))
  }
  merge_note <- list(note = "character_truncation", operation = "MERGE", variable = "code",
    width = 2L, longest = 4L, cut = 2L, values = 2L, multibyte = 0L)
  for (update in list(character(), "if id=2 then code='B';", "if id=2 then code='BCD';", "code='BCD';")) {
    info <- paste(update, collapse = " ")
    run <- migrate(update)
    # The intermediate dataset, as the next step reads it.
    expected <- if (!length(update)) c("A", "A") else if (grepl("^if", update)) {
      c("A", if (grepl("BCD", update)) "BC" else "B")
    } else c("BC", "BC")
    expect_identical(as.vector(run$mid$code), expected, info = info)
    expect_identical(attr(run$mid$code, "sas2r_length"), c(code = 2L), info = info)
    expect_identical(attr(run$mid$code, "label"), "First", info = info)
    # The merge reads the second dataset at the first one's length.
    expect_identical(as.vector(run$flagged$code), c("AB", "EF"), info = info)
    expect_identical(run$flagged$isab, c(1, 0), info = info)
    expect_identical(attr(run$flagged$code, "label"), "First", info = info)
    # Each loss is counted where it happened; no value is written down.
    notes <- run$report$log_notes$study
    cut_at <- if (!length(update) || !grepl("BCD", update)) 0L else if (grepl("^if", update)) 1L else 2L
    expect_identical(notes, c(if (cut_at) list(list(note = "character_truncation", operation = "assignment",
      variable = "code", width = 2L, longest = 3L, cut = cut_at, values = 2L, multibyte = 0L)),
      list(merge_note)), info = info)
    expect_match(run$text, "study: MERGE cut 2 of 2 values of code to its length of 2 bytes. The longest held 4 bytes.",
                 fixed = TRUE, info = info)
    expect_identical(grepl("An assignment cut", run$text, fixed = TRUE), cut_at > 0L, info = info)
    expect_false(grepl("ABCD|EFGH|BCD", gsub("code='BCD'", "", run$text, fixed = TRUE)), info = info)
  }
})
