review_order_project <- function(programs, macros = list(), libraries = list()) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "programs"))
  dir.create(file.path(root, "macros"))
  for (name in names(programs)) writeLines(programs[[name]], file.path(root, "programs", paste0(name, ".sas")))
  for (name in names(macros)) writeLines(macros[[name]], file.path(root, "macros", paste0(name, ".sas")))
  sas_project(file.path(root, "programs"), config = list(
    libraries = libraries,
    macro_search_path = file.path(root, "macros"),
    migration = list(execution_order = paste0(names(programs), ".sas"))))
}

test_that("a deferred read links only the matching upstream comparison", {
  p <- review_order_project(list(
    producer = "%setup; data out.first out.second; x=1; run;",
    earlier = "%setup; data out.other; x=2; run;",
    consumer = "%setup; data out.result; set out.first; run;"),
    list(setup = "%macro setup; %put NOTE: setup; %mend;"),
    libraries = list(out = list(path = withr::local_tempdir(), engine = "rds")))
  expect_identical(component_read_context(p$graph, "consumer")$reads[[1]]$writer_status, "deferred")
  summary <- list(variables = list(list(name = "x")))
  comparisons <- list(out.first = summary, out.second = summary, out.other = summary)
  expect_identical(upstream_failed_columns(p$graph, "consumer", comparisons), list(out.first = "x"))
})
