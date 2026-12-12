# Saved evidence is tied to the model that produced it. A `tiers` entry sends a
# role's requests to another model than the adapter's base `model`, so the
# identity has to name the model the role's tier selects.

offline_adapter <- function(model = "base", tiers = NULL) {
  sas_llm(c(list(
    provider = "openai", model = model, auth_mode = "api_key",
    api_key = "offline-test-key", base_url = "https://example.invalid/v1",
    capabilities = list(temperature = "supported", structured_output = "native",
                        tool_calling = "native", tools_with_structured_output = "supported")),
    if (!is.null(tiers)) list(tiers = tiers)))
}

test_that("a role's identity names the model its tier selects", {
  skip_if_not_installed("ellmer")
  fields <- c("provider", "model", "endpoint", "api_version", "model_parameters")
  plain <- offline_adapter("base")
  # Without a tier mapping the identity is what it was before: the base model.
  expect_identical(llm_role_identity(plain, "reviewer", fields = fields), plain[fields])

  tiered <- offline_adapter("base", tiers = list(frontier = "modelA"))
  expect_identical(llm_role_identity(tiered, "reviewer", fields = fields)$model, "modelA")
  expect_identical(tiered$model, "base")
  expect_false(identical(
    llm_role_identity(tiered, "reviewer", fields = fields),
    llm_role_identity(offline_adapter("base", tiers = list(frontier = "modelB")), "reviewer", fields = fields)))

  # An adapter with no model of its own keeps its (empty) model entry.
  mock <- mock_llm(list())
  expect_identical(llm_role_identity(mock, "reviewer", fields = fields), mock[fields])
  expect_null(llm_role_identity(NULL, "reviewer", fields = fields))
})

test_that("resume asks the new model when only a tier's model changed", {
  skip_if_not_installed("ellmer")
  calls <- character()
  testthat::local_mocked_bindings(ellmer_transport_request = function(cfg, request, model, params) {
    calls <<- c(calls, paste(model, request$schema_name))
    response <- if (identical(request$schema_name, "program_translation_v1")) {
      good_translation("df <- lib_read('raw','src')\ndf$x <- df$x + 1\nlib_write(df,'work','out')")
    } else good_review()
    list(type = "final", data = response$data)
  }, .package = "sas2r")

  root <- withr::local_tempdir()
  input <- file.path(root, "raw")
  dir.create(input)
  saveRDS(data.frame(x = 1:3), file.path(input, "src.rds"))
  program <- file.path(root, "program.sas")
  writeLines("data work.out; set raw.src; do; x=x+1; end; run;", program)
  migrate <- function(llm, resume = FALSE) suppressMessages(sas_translate(program,
    config = list(outputs = list(datasets = "work.out"),
                  libraries = list(raw = list(path = input, engine = "rds", write = "rds"))),
    out_dir = file.path(root, "run"), llm = llm, resume = resume, execute = TRUE,
    max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))

  first <- migrate(offline_adapter("base", tiers = list(frontier = "modelA")))
  expect_identical(first$status, "migration_ready")
  expect_true("modelA program_review_v1" %in% calls)

  # The same model again: the saved work is kept and nothing is asked.
  calls <- character()
  same <- migrate(offline_adapter("base", tiers = list(frontier = "modelA")), resume = TRUE)
  expect_identical(same$status, "migration_ready")
  expect_length(calls, 0L)

  # Another model behind the same tier: its own review is needed.
  calls <- character()
  changed <- migrate(offline_adapter("base", tiers = list(frontier = "modelB")), resume = TRUE)
  expect_identical(changed$status, "migration_ready")
  expect_true("modelB program_review_v1" %in% calls)
  expect_false(any(startsWith(calls, "modelA")))
})
