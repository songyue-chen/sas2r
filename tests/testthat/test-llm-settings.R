settings_test_adapter <- function(reply = NULL, capabilities = NULL) {
  seen <- new.env(parent = emptyenv())
  seen$requests <- list()
  llm <- new_llm(function(request) {
    invoke_with_capability_retry(request, llm_request_capabilities(llm, request),
      function(request, params) {
        seen$requests[[length(seen$requests) + 1L]] <- list(request = request, params = params)
        if (is.function(reply)) return(reply(request, params))
        if (identical(params$reasoning_effort, "sas2r-invalid-effort")) {
          stop(structure(list(message = "Invalid value for reasoning_effort", call = NULL,
                              status_code = 400L), class = c("error", "condition")))
        }
        list(type = "final", data = if (request$phase == "probe") list(ok = TRUE) else list(
          r_code = "x <- 1", summary = "test", parameters = list(), defaults = list(),
          reads = character(), writes = character(), side_effects = character(),
          helper_use = character(), discovered_dependencies = character(),
          suspected_dependencies = character(), affected_outputs = character(), uncertainty = list()
        ))
      })
  }, provider = "mock", model = "settings-test", endpoint = "http://local.test",
  capabilities = capabilities %||% llm_capabilities(
    structured_output = "native", tool_calling = "native"
  ), model_parameters = list(reasoning_effort = "high", max_output_tokens = 32768L))
  llm <- with_usage_managed_request(llm)
  list(llm = llm, seen = seen)
}

test_that("a token limit preserves the verified effort and records the stop reason", {
  test <- settings_test_adapter(function(request, params) {
    if (request$phase == "probe") return(list(type = "final", data = list(ok = TRUE)))
    list(type = "incomplete", finish_reason = "max_tokens")
  }, capabilities = llm_capabilities(reasoning_effort = "supported",
    max_output_tokens = "supported", structured_output = "native"))
  dir <- withr::local_tempdir()
  spec <- list(name = "translator", prompt = "translator.md", output_schema = "program_translation_v1",
    tool_call_limit = 3L, retry_limit = 1L, tier = "frontier")
  result <- run_agent(spec, test$llm, list(), "unit", log_dir = dir)
  expect_identical(result$status, "incomplete")
  requests <- Filter(function(x) x$request$phase != "probe", test$seen$requests)
  expect_length(requests, 1L)
  expect_identical(requests[[1L]]$params$reasoning_effort, "high")
  lines <- readLines(file.path(dir, "llm_log.jsonl"))
  expect_identical(jsonlite::parse_json(tail(lines, 1L))$finish_reason, "max_tokens")
})
