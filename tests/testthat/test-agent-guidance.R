guidance_project <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "programs"))
  dir.create(file.path(root, "macros"))
  writeLines(c("macros:", "  search_path: [macros]"), file.path(root, "_sas2r.yml"))
  writeLines("%macro check(); %put 1; %mend;", file.path(root, "macros", "check.sas"))
  writeLines("%check();", file.path(root, "programs", "main.sas"))
  project <- sas_project(file.path(root, "programs"))
  macro <- component_macro_contract(project, project$graph, "macro__check")
  list(project = project, revisions = list(macro__check = list(revision_id = "r2",
    r_code = "check <- function() 1L", contract = list(macro_contract = macro))))
}

test_that("small guidance packets keep identities and visible facts whole", {
  contract <- list(macro_contract = parse_macro_contract("example",
    paste0("arg", 1:12, "=&dynamic", collapse = ", ")))
  packet <- function(limit) build_agent_guidance(list(), "example", contract, packet_limit = limit)
  empty <- packet(0L)
  expect_identical(empty$text, "")
  expect_length(empty$facts, 0L)
  for (limit in c(100L, 320L, 1600L, 1800L)) {
    selected <- packet(limit)
    expect_lte(nchar(selected$text), limit)
    expect_match(selected$text, selected$identity, fixed = TRUE)
    lines <- strsplit(selected$text, "\n", fixed = TRUE)[[1L]]
    complete <- lines[endsWith(lines, "established literal default.")]
    expect_setequal(names(selected$facts) %||% character(), sub(" .*", "", complete))
  }
})

test_that("guidance supplies only referenced compiled formats, with character and numeric keys distinct", {
  root <- withr::local_tempdir()
  writeLines(c("proc format;", "value popfl 1='Yes' other='Unknown';",
    "value $popfl '1'='Character';", "value band low-<18='Child' 18-high='Adult';",
    "value $answer 't'='True';", "value parsed 1='Parsed';", "run;"), file.path(root, "autoexec.sas"))
  writeLines(c("data work.out;", "flag=put(x,POPFL.); format age band.;",
    "a=input(b,parsed.); run;"), file.path(root, "main.sas"))
  project <- sas_project(file.path(root, "main.sas"))
  selected <- list(main = list(r_code = 'a <- sas_put(trimws(x), "$answer.")'))
  packet <- build_agent_guidance(project, "main", selected_revisions = selected, body_limit = 0L)
  for (term in c("popfl.", "Yes", "Unknown", '"max_label_width":7', "Child", '"hi_excl":true', "Parsed", "True"))
    expect_match(packet$text, term, fixed = TRUE)
  expect_false(grepl("Character", packet$text, fixed = TRUE))
  expect_identical(packet$identity, build_agent_guidance(project, "main", selected_revisions = selected,
    body_limit = 0L)$identity)
  expect_false(identical(packet$identity, build_agent_guidance(project, "main", body_limit = 0L)$identity))
})

test_that("macro guidance shows caller invocations and explains unavailable pages", {
  fx <- guidance_project()
  id <- "macro__check"
  guidance <- build_agent_guidance(fx$project, id)
  expect_match(guidance$text, "%check()", fixed = TRUE)
  expect_match(guidance$text, "r: not yet translated", fixed = TRUE)
  ctx <- list(project = fx$project, component_id = id)
  tool <- build_tools(load_agent_specs()$reviewer, ctx)$read_dependency_context
  expect_identical(tool$call(list(component_id = id, language = "r"))$error, "self_already_in_prompt")
  expect_match(tool$call(list(component_id = "main", language = "r"))$guidance, "not yet translated")
  withr::local_options(sas2r.guidance_body_limit = 8L, sas2r.guidance_packet_limit = 3000L)
  packet <- build_agent_guidance(fx$project, "main", selected_revisions = fx$revisions)
  expect_lte(nchar(packet$text), 3000L)
  expect_match(packet$text, "r truncated")
  expect_identical(packet, build_agent_guidance(fx$project, "main", selected_revisions = fx$revisions,
    body_limit = 8L, packet_limit = 3000L))
})

test_that("format guidance measures the longest defined label", {
  project <- guidance_project()$project
  project$format_catalog <- list(
    mixed = list(values = c(A = "Alpha", B = NA_character_), other = NA_character_),
    absent = list(ranges = list(list(lo = 1, hi = 2, label = NA_character_))))
  lines <- guidance_formats(project, "macro__check", c("mixed", "absent"))
  expect_match(lines[2L], '"max_label_width":5', fixed = TRUE)
  expect_match(lines[3L], '"max_label_width":0', fixed = TRUE)
})
