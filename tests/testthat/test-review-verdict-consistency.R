review_defect <- function(category = "translation_defect", severity = "material",
                          unresolved_dependencies = list()) {
  list(category = category, severity = severity,
       sas_evidence = "y = x * 2 doubles x.", r_evidence = "y = x * 3 triples x.",
       affected_outputs = list("work.target"), confidence = 0.95,
       unresolved_dependencies = unresolved_dependencies)
}

clean_review_with <- function(finding) {
  valid_program_review_response(findings = list(finding))
}

test_that("a clean verdict carrying a material defect is sent back for a consistent answer", {
  fx <- review_fix_fixture()
  answers <- list(
    clean_review_with(review_defect()),
    valid_program_review_response(verdict = "repair_required",
      static_runnability = "material_issue", findings = list(review_defect())))
  reviewer <- recording_reviewer(function(req) answers[[length(reviewer$requests())]])
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)

  expect_identical(review$verdict, "repair_required")
  expect_length(reviewer$requests(), 2)
  asked_again <- utils::tail(reviewer$requests()[[2L]]$messages, 1L)[[1L]]$content
  expect_match(asked_again, "reviewed_no_material_finding", fixed = TRUE)
  expect_match(asked_again, "material finding", fixed = TRUE)
  # The answer that was sent back is kept beside the one that replaced it.
  expect_identical(review$inconsistent_answer$verdict, "reviewed_no_material_finding")
  expect_identical(review$inconsistent_answer$findings[[1L]]$severity, "material")
})

test_that("a clean verdict that keeps its material defect ends as an unresolved review", {
  fx <- review_fix_fixture()
  reviewer <- recording_reviewer(function(req) clean_review_with(review_defect()))
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)

  expect_identical(review$verdict, "review_unavailable")
  expect_identical(component_review_verdict(review$history), "review_unavailable")
  expect_match(review$reason, "material finding", fixed = TRUE)
  # The first answer plus the reviewer's two retries; no further requests.
  expect_length(reviewer$requests(), 3)
  # The contradictory answer stays on the record for diagnosis.
  expect_identical(review$findings[[1L]]$r_evidence, "y = x * 3 triples x.")
  expect_identical(review$findings[[1L]]$severity, "material")
  expect_identical(review$inconsistent_answer$verdict, "reviewed_no_material_finding")
})

test_that("a repair verdict beside no material or high finding is sent back", {
  # A repair starts on a material or high finding only, so "repair_required"
  # beside lower findings would block the program with nothing to repair it.
  fx <- review_fix_fixture()
  medium <- review_defect(severity = "medium")
  repair <- function(...) valid_program_review_response(verdict = "repair_required",
    static_runnability = "material_issue", findings = list(...))
  expect_length(review_verdict_problems("repair_required", list(medium)), 1L)
  expect_length(review_verdict_problems("repair_required", list(review_defect(severity = "low"))), 1L)
  expect_length(review_verdict_problems("repair_required", list()), 1L)
  expect_length(review_verdict_problems("repair_required", NULL), 1L)
  expect_length(review_verdict_problems("repair_required", list(medium, review_defect(severity = "high"))), 0L)
  expect_length(review_verdict_problems("repair_required", list(review_defect())), 0L)
  # The grade is what counts here: a high finding of another kind, or with an
  # open dependency, keeps its own handling.
  expect_length(review_verdict_problems("repair_required",
    list(review_defect(category = "missing_context", severity = "high"))), 0L)
  expect_length(review_verdict_problems("repair_required",
    list(review_defect(severity = "high", unresolved_dependencies = list("work.lookup")))), 0L)
  expect_length(review_verdict_problems("review_unavailable", list(medium)), 0L)

  # The reviewer may give the clean verdict and keep the finding on the record.
  answers <- list(repair(medium), clean_review_with(medium))
  reviewer <- recording_reviewer(function(req) answers[[length(reviewer$requests())]])
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
  expect_identical(review$verdict, "reviewed_no_material_finding")
  expect_length(reviewer$requests(), 2)
  asked_again <- utils::tail(reviewer$requests()[[2L]]$messages, 1L)[[1L]]$content
  expect_match(asked_again, "\"repair_required\" stands beside no finding graded \"material\" or \"high\"", fixed = TRUE)
  expect_match(asked_again, "reviewed_no_material_finding", fixed = TRUE)
  expect_identical(review$findings[[1L]]$severity, "medium")
  expect_identical(review$inconsistent_answer$verdict, "repair_required")
  expect_false(program_review_needs_repair(review))

  # Or grade the finding as one that needs the repair.
  answers <- list(repair(medium), repair(review_defect(severity = "high")))
  reviewer <- recording_reviewer(function(req) answers[[length(reviewer$requests())]])
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
  expect_identical(review$verdict, "repair_required")
  expect_length(reviewer$requests(), 2)
  expect_true(program_review_needs_repair(review))
  expect_length(source_grounded_review_findings(review), 1L)

  # A repair verdict with no finding at all names nothing to repair.
  answers <- list(repair(), repair(review_defect()))
  reviewer <- recording_reviewer(function(req) answers[[length(reviewer$requests())]])
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
  expect_identical(review$verdict, "repair_required")
  expect_length(reviewer$requests(), 2)

  # An answer that stays inconsistent is an unresolved review, not a repair.
  stubborn <- recording_reviewer(function(req) repair(medium))
  unresolved <- review_program_revision(fx$revision, fx$context, stubborn, paths = fx$paths)
  expect_identical(unresolved$verdict, "review_unavailable")
  expect_length(stubborn$requests(), 3)
  expect_match(unresolved$reason, "no finding graded", fixed = TRUE)
  expect_identical(unresolved$findings[[1L]]$severity, "medium")
  expect_false(program_review_needs_repair(unresolved))
})
