test_that("duplicate keys skip matching for one-sided groups and residual work for exact matches", {
  ref <- data.frame(usubjid = rep(c("01", "02"), each = 2L), value = c("a", "b"))
  cand <- data.frame(usubjid = rep(c("02", "03"), each = 2L), value = c("b", "a"))
  match_group <- match_row_multisets
  testthat::local_mocked_bindings(
    match_row_multisets = function(ref_norm, cand_norm, ref_rows, cand_rows, ...) {
      if (!length(ref_rows) || !length(cand_rows)) stop("one-sided group reached matching")
      match_group(ref_norm, cand_norm, ref_rows, cand_rows, ...)
    },
    minimum_cost_residual_pairs = function(...) stop("no residual rows to pair")
  )
  result <- align_output_rows(ref, cand)
  expect_identical(result$method, "duplicate_key_multiset")
  expect_identical(result$pairs$reference_row, 3:4)
  expect_identical(result$pairs$candidate_row, 2:1)
  expect_identical(result$only_reference, 1:2)
  expect_identical(result$only_candidate, 3:4)
})
