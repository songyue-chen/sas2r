scanned_study <- function(env = parent.frame()) {
  root <- normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/")
  input <- file.path(root, "raw")
  dir.create(input)
  saveRDS(data.frame(x = 1:3), file.path(input, "src.rds"))
  program <- file.path(root, "program.sas")
  writeLines("data work.out; set raw.src; x=x+1; run;", program)
  config <- list(outputs = list(datasets = "work.out"),
                 libraries = list(raw = list(path = input, engine = "rds", write = "rds")))
  list(root = root, program = program, config = config,
       check = sas_preflight(program, config = config, diagnose = "off"))
}

test_that("a project scanned before a source edit is refused with a rescan instruction", {
  study <- scanned_study()
  root <- study$root
  program <- study$program
  config <- study$config
  check <- study$check

  # Unchanged sources: the scan is reused, also after the file is only re-saved.
  writeLines("data work.out; set raw.src; x=x+1; run;", program)
  expect_no_error(sas_preflight(check$project, diagnose = "off"))

  # The scan holds x+1; a later step would read x+9 from the file.
  writeLines("data work.out; set raw.src; x=x+9; run;", program)
  stale <- expect_error(
    suppressMessages(sas_translate(check$project, out_dir = file.path(root, "run"), execute = FALSE)),
    class = "sas2r_stale_project")
  expect_match(conditionMessage(stale), "program.sas", fixed = TRUE)
  expect_match(conditionMessage(stale), "rescan", fixed = TRUE)
  expect_false(dir.exists(file.path(root, "run")))
  expect_error(sas_preflight(check$project, diagnose = "off"), class = "sas2r_stale_project")

  # A source file that is gone is a changed source as well.
  fresh <- sas_preflight(program, config = config, diagnose = "off")
  unlink(program)
  expect_error(sas_preflight(fresh$project, diagnose = "off"), class = "sas2r_stale_project")
})
