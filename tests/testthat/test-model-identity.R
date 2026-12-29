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
