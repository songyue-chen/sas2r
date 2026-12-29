# Tests for sas_translate() public workflow and methods

t1_file <- function(envir = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".sas", .local_envir = envir)
  writeLines(c(
    "data work.w1;",
    "  x = 10;",
    "run;"
  ), f)
  f
}

test_that("sas_translate executes clean dependency-aware workflow on a single SAS file", {
  f <- t1_file()
  out <- withr::local_tempdir()
  res <- sas_translate(f, out_dir = out, execute = TRUE)

  expect_s3_class(res, "sas2r_translation")
  expect_true(res$status %in% c("blocked", "needs_review", "migration_ready", "validated"))
  expect_true(dir.exists(res$bundle_dir))
  expect_true(file.exists(res$graph_path))
  expect_true(file.exists(res$report_path))
  expect_true(file.exists(res$report_json_path))
})

test_that("sas_translate with execute = FALSE leaves outputs_dir NULL", {
  f <- t1_file()
  out <- withr::local_tempdir()
  res <- sas_translate(f, out_dir = out, execute = FALSE)

  expect_s3_class(res, "sas2r_translation")
  expect_identical(res$status, "blocked")
  expect_null(res$outputs_dir)
  expect_true(dir.exists(res$bundle_dir))
})

test_that("sas_code retrieves generated code from bundle directory", {
  f <- t1_file()
  out <- withr::local_tempdir()
  res <- sas_translate(f, out_dir = out, execute = FALSE)

  code <- sas_code(res, 1L)
  expect_true(is.character(code))
  expect_true(nzchar(code))

  expect_error(sas_code(res, "nonexistent.R"), class = "sas2r_file_not_found")
  expect_error(sas_code(res, 999L), class = "sas2r_file_not_found")
})

test_that("sas_write copies selected bundle and reports to destination", {
  f <- t1_file()
  out <- withr::local_tempdir()
  res <- sas_translate(f, out_dir = out, execute = FALSE)

  dst <- withr::local_tempdir()
  expect_warning(sas_write(res, dst), class = "sas2r_unverified_write")

  expect_true(file.exists(file.path(dst, "report", "translation.md")))
  expect_true(file.exists(file.path(dst, "runtime", "sas2r-helpers.R")))
})

test_that("print.sas2r_translation formats status and paths", {
  f <- t1_file()
  out <- withr::local_tempdir()
  res <- sas_translate(f, out_dir = out, execute = FALSE)

  txt <- paste(capture.output(print(res)), collapse = "\n")
  expect_match(txt, "status: blocked", ignore.case = TRUE)
  expect_match(txt, "bundle:")
  expect_false(grepl("parity", txt, ignore.case = TRUE))
})

test_that("sas_translate rejects a mistyped budget_mode instead of silently downgrading enforcement", {
  f <- t1_file()
  out <- withr::local_tempdir()
  expect_error(
    sas_translate(f, out_dir = out, budget_mode = "strictt", execute = FALSE),
    class = "sas2r_invalid_argument"
  )
  expect_error(
    sas_translate(f, out_dir = out, pricing_source = "catalogg", execute = FALSE),
    class = "sas2r_invalid_argument"
  )
})

test_that("sas_translate renders progress events when enabled", {
  f <- t1_file()
  out <- withr::local_tempdir()
  withr::local_options(sas2r.progress = TRUE)
  msgs <- capture.output(
    res <- sas_translate(f, out_dir = out, execute = TRUE),
    type = "message"
  )
  # Each line says who did what to which component -- never a bare `1/1`.
  expect_true(any(grepl("^  coordinator  .+: program generated$", msgs)))
  expect_true(any(grepl("^  smoke  .+: (started|passed|failed|deferred)", msgs)))
  expect_true(any(grepl("^  bundle  first pass", msgs)))
  expect_false(any(grepl("\\d+/\\d+", msgs)))
})

test_that("sas_translate surfaces components whose agent path was unavailable", {
  withr::local_options(sas2r.agent_backoff_base = 0)
  f <- withr::local_tempfile(fileext = ".sas")
  writeLines(c(
    "data work.w1;",
    "  set work.w0;",
    "  retain c 0;",
    "run;"
  ), f)
  out <- withr::local_tempdir()
  llm <- new_llm(function(request) {
    stop(structure(list(message = "rate limited", status_code = 429L),
                   class = c("sas2r_llm_rate_limit", "error", "condition")))
  }, provider = "mock", capabilities = llm_capabilities(
    structured_output = "native",
    tool_calling = "native",
    tools_with_structured_output = "supported"
  ))

  res <- sas_translate(f, out_dir = out, execute = FALSE, llm = llm)
  expect_true(length(res$diagnostics$agent_degraded) > 0L)
  expect_match(res$status_reason, "rate_limited")
  expect_match(res$status_reason, "deterministic baseline kept", fixed = TRUE)
})

test_that("a selected repair supersedes the initial translation fallback", {
  root <- withr::local_tempdir()
  source <- file.path(root, "running.sas")
  writeLines("data work.out; set raw.src; retain total 0; total + x; run;", source)
  saveRDS(data.frame(x = c(1, NA, 2)), file.path(root, "src.rds"))
  config <- list(outputs = list(datasets = "work.out"),
    libraries = list(raw = list(path = root, engine = "rds")))
  llm <- mock_llm(list(
    list(type = "incomplete", finish_reason = "max_tokens"),
    valid_program_fix_response(paste(
      'out <- lib_read("raw", "src")',
      'out$total <- cumsum(replace(out$x, is.na(out$x), 0))',
      'lib_write(out, "work", "out")', sep = "\n")),
    valid_program_review_response()
  ))

  result <- sas_translate(source, config = config, out_dir = withr::local_tempdir(), llm = llm)
  report <- jsonlite::read_json(result$report_json_path)
  output <- readRDS(file.path(result$outputs_dir, "datasets", "work", "out.rds"))
  expect_identical(output$total, c(1, 1, 3))
  expect_identical(report$diagnostics$agent_degraded$running, "incomplete")
  expect_identical(result$status, "migration_ready")
  expect_null(result$status_reason)
  expect_identical(report$current_run_status, "migration_ready")
  expect_null(report$outcome$reason)
})

test_that("parallel translation preserves each component's initial fallback reason", {
  root <- withr::local_tempdir()
  ids <- c("first", "second")
  for (id in ids) {
    writeLines(sprintf("data work.%s; set raw.src; retain total 0; total + x; run;", id),
      file.path(root, paste0(id, ".sas")))
  }
  saveRDS(data.frame(x = 1:2), file.path(root, "src.rds"))
  llm <- parallel_test_llm(list(translator = list(type = "incomplete", finish_reason = "max_tokens"),
    reviewer = valid_program_review_response()), delay = 0)
  result <- sas_translate(root, out_dir = withr::local_tempdir(), execute = FALSE,
    config = list(libraries = list(raw = list(path = root, engine = "rds"))),
    llm = llm, max_parallel_translations = 2L, max_program_repair_rounds = 0L)
  report <- jsonlite::read_json(result$report_json_path)
  expected <- list(first = "incomplete", second = "incomplete")
  expect_identical(result$diagnostics$parallel$observed$peak_workers, 2L)
  expect_identical(result$diagnostics$agent_degraded[ids], expected)
  expect_identical(report$diagnostics$agent_degraded[ids], expected)
  expect_match(result$status_reason, "2 component(s) (incomplete); deterministic baseline kept", fixed = TRUE)
})
