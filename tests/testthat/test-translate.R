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
