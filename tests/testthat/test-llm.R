test_that("request policy requires a finite positive timeout", {
  for (timeout in list(NULL, Inf, NA_real_)) {
    expect_error(
      new_llm(
        identity, provider = "mock",
        request_policy = list(
          timeout_scope = "http_attempt_absolute", timeout_seconds = timeout,
          transport_max_tries = 1L
        )
      ),
      class = "sas2r_llm_error"
    )
  }
})
