test_that("skill metadata must fit in an R integer before conversion", {
  root <- withr::local_tempdir()
  name <- "sas-dataset-row-alignment"
  dir.create(file.path(root, name))
  path <- file.path(root, name, "SKILL.md")
  lines <- readLines(system.file("skills", name, "SKILL.md", package = "sas2r"))
  for (field in c("version", "priority")) {
    pattern <- paste0("^    ", field, ": .*")
    writeLines(sub(pattern, paste0("    ", field, ": 2147483647.0"), lines), path)
    expect_identical(load_agent_skills(root)[[name]][[field]], .Machine$integer.max)
    for (value in c("2147483648.0", ".inf", "1.5")) {
      writeLines(sub(pattern, paste0("    ", field, ": ", value), lines), path)
      expect_error(load_agent_skills(root), class = "sas2r_skill_schema_error")
    }
  }
})
