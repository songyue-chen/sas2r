# A review answer has a verdict and a list of findings. The verdict
# "reviewed_no_material_finding" cannot stand beside a material finding the
# coordinator would treat as a repair item: one of the two is wrong, and
# accepting the verdict would accept the component over the reviewer's own
# evidence.

review_defect <- function(category = "translation_defect", severity = "material") {
  list(category = category, severity = severity,
       sas_evidence = "y = x * 2 doubles x.", r_evidence = "y = x * 3 triples x.",
       affected_outputs = list("work.target"), confidence = 0.95,
       unresolved_dependencies = list())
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

test_that("a consistent review records no inconsistent answer", {
  fx <- review_fix_fixture()
  reviewer <- recording_reviewer(function(req) valid_program_review_response())
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
  expect_null(review$inconsistent_answer)
})

test_that("a clean verdict stands beside findings that are not repair items", {
  fx <- review_fix_fixture()
  for (finding in list(review_defect(severity = "medium"),
                       review_defect(severity = "low"),
                       review_defect(category = "source_syntax_claim"))) {
    reviewer <- recording_reviewer(function(req) clean_review_with(finding))
    review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
    expect_identical(review$verdict, "reviewed_no_material_finding")
    expect_length(reviewer$requests(), 1)
  }
})

test_that("a saved clean review that carries a material defect is not reused", {
  fx <- review_fix_fixture()
  clean <- recording_reviewer(function(req) valid_program_review_response())
  first <- review_program_revision(fx$revision, fx$context, clean, paths = fx$paths)
  expect_true(review_program_revision(fx$revision, fx$context, clean,
    history = first$history, paths = fx$paths)$reused)

  # A checkpoint written before this check existed can hold such a review.
  saved <- first$history
  rev <- match(saved$active_revision_id, vapply(saved$revisions, `[[`, "", "revision_id"))
  last <- length(saved$revisions[[rev]]$events)
  saved$revisions[[rev]]$events[[last]]$review_record$findings <- list(review_defect())

  repair <- recording_reviewer(function(req) valid_program_review_response(
    verdict = "repair_required", static_runnability = "material_issue",
    findings = list(review_defect())))
  again <- review_program_revision(fx$revision, fx$context, repair,
    history = saved, paths = fx$paths)
  expect_false(isTRUE(again$reused))
  expect_identical(again$verdict, "repair_required")
  expect_length(repair$requests(), 1)
})

test_that("a matching reference on another output does not accept the contradicted one", {
  root <- withr::local_tempdir()
  input <- file.path(root, "raw")
  dir.create(input)
  data <- data.frame(x = 1:3)
  saveRDS(data, file.path(input, "src.rds"))
  reference <- file.path(root, "copy.rds")
  saveRDS(data, reference)
  program <- file.path(root, "program.sas")
  writeLines(c("data work.copy; set raw.src; run;",
               "data work.out; set work.copy; do; x=x+2; end; run;"), program)
  code <- paste(c("df <- lib_read('raw','src')", "lib_write(df,'work','copy')",
                  "df$x <- df$x + 1", "lib_write(df,'work','out')"), collapse = "\n")
  finding <- list(severity = "material", category = "translation_defect",
                  sas_evidence = "x=x+2 adds two.", r_evidence = "df$x <- df$x + 1 adds one.",
                  affected_outputs = list("work.out"), confidence = 0.97,
                  unresolved_dependencies = list())

  tr <- suppressMessages(sas_translate(program,
    config = list(
      outputs = list(datasets = c("work.copy", "work.out"),
                     references = list(work.copy = reference)),
      libraries = list(raw = list(path = input, engine = "rds", write = "rds"))),
    out_dir = file.path(root, "run"),
    llm = mock_llm(list(good_translation(code), clean_review_with(finding))),
    execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))

  expect_identical(tr$status, "needs_review")
  # The unaffected output still matches its reference.
  expect_true(tr$output_assessments[["work.copy"]]$reference_passed)
})
