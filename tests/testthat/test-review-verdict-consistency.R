# A review answer has a verdict and a list of findings. The verdict
# "reviewed_no_material_finding" cannot stand beside a material finding the
# coordinator would treat as a repair item: one of the two is wrong, and
# accepting the verdict would accept the component over the reviewer's own
# evidence.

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

test_that("a clean verdict beside a source-grounded high translation defect is sent back", {
  # The bundle repair policy treats such a finding as grounds for a repair,
  # so the clean verdict cannot stand beside it either.
  fx <- review_fix_fixture()
  high <- review_defect(severity = "high")
  expect_length(source_grounded_review_findings(list(findings = list(high))), 1L)
  answers <- list(
    clean_review_with(high),
    valid_program_review_response(verdict = "repair_required",
      static_runnability = "material_issue", findings = list(high)))
  reviewer <- recording_reviewer(function(req) answers[[length(reviewer$requests())]])
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
  expect_identical(review$verdict, "repair_required")
  expect_length(reviewer$requests(), 2)
  asked_again <- utils::tail(reviewer$requests()[[2L]]$messages, 1L)[[1L]]$content
  expect_match(asked_again, "high-severity translation defect", fixed = TRUE)
  expect_identical(review$inconsistent_answer$findings[[1L]]$severity, "high")

  # A finding without a category is read as a defect, as a material one is.
  uncategorised <- high[setdiff(names(high), "category")]
  expect_length(review_verdict_problems("reviewed_no_material_finding", list(uncategorised)), 1L)
  expect_length(review_verdict_problems("repair_required", list(high), "material_issue"), 0L)

  # An answer that keeps the contradiction ends as an unresolved review.
  stubborn <- recording_reviewer(function(req) clean_review_with(high))
  unresolved <- review_program_revision(fx$revision, fx$context, stubborn, paths = fx$paths)
  expect_identical(unresolved$verdict, "review_unavailable")
  expect_length(stubborn$requests(), 3)
  expect_identical(unresolved$findings[[1L]]$severity, "high")
})

test_that("a clean verdict beside a reported material issue is sent back", {
  fx <- review_fix_fixture()
  answers <- list(
    valid_program_review_response(static_runnability = "material_issue"),
    valid_program_review_response())
  reviewer <- recording_reviewer(function(req) answers[[length(reviewer$requests())]])
  review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
  expect_identical(review$verdict, "reviewed_no_material_finding")
  expect_length(reviewer$requests(), 2)
  asked_again <- utils::tail(reviewer$requests()[[2L]]$messages, 1L)[[1L]]$content
  expect_match(asked_again, "material_issue", fixed = TRUE)
  expect_identical(review$inconsistent_answer$verdict, "reviewed_no_material_finding")

  stubborn <- recording_reviewer(function(req)
    valid_program_review_response(static_runnability = "material_issue"))
  unresolved <- review_program_revision(fx$revision, fx$context, stubborn, paths = fx$paths)
  expect_identical(unresolved$verdict, "review_unavailable")
  expect_match(unresolved$reason, "material_issue", fixed = TRUE)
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
                       review_defect(category = "source_syntax_claim"),
                       # A high finding counts only as a translation defect the
                       # review grounds in the source without an open dependency.
                       review_defect(category = "source_syntax_claim", severity = "high"),
                       review_defect(category = "unsupported_capability", severity = "high"),
                       review_defect(category = "missing_context", severity = "high"),
                       review_defect(severity = "high", unresolved_dependencies = list("work.lookup")))) {
    reviewer <- recording_reviewer(function(req) clean_review_with(finding))
    review <- review_program_revision(fx$revision, fx$context, reviewer, paths = fx$paths)
    expect_identical(review$verdict, "reviewed_no_material_finding")
    expect_length(reviewer$requests(), 1)
  }
  # The other runnability values say nothing against a clean verdict.
  for (runnability in c("looks_runnable", "known_blocker", "unknown")) {
    reviewer <- recording_reviewer(function(req)
      valid_program_review_response(static_runnability = runnability))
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

  # The same holds for a saved high translation defect and a saved material issue.
  for (change in list(
    function(record) { record$findings <- list(review_defect(severity = "high")); record },
    function(record) { record$static_runnability <- "material_issue"; record })) {
    saved <- first$history
    saved$revisions[[rev]]$events[[last]]$review_record <-
      change(saved$revisions[[rev]]$events[[last]]$review_record)
    fresh <- recording_reviewer(function(req) valid_program_review_response())
    again <- review_program_revision(fx$revision, fx$context, fresh,
      history = saved, paths = fx$paths)
    expect_false(isTRUE(again$reused))
    expect_length(fresh$requests(), 1)
  }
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
  high <- finding
  high$severity <- "high"
  reviews <- list(
    material = clean_review_with(finding),
    high = clean_review_with(high),
    high_with_material_issue = valid_program_review_response(
      static_runnability = "material_issue", findings = list(high)))

  for (case in names(reviews)) {
    tr <- suppressMessages(sas_translate(program,
      config = list(
        outputs = list(datasets = c("work.copy", "work.out"),
                       references = list(work.copy = reference)),
        libraries = list(raw = list(path = input, engine = "rds", write = "rds"))),
      out_dir = file.path(root, paste0("run_", case)),
      llm = mock_llm(list(good_translation(code), reviews[[case]])),
      execute = TRUE, max_program_repair_rounds = 0L, max_bundle_repair_rounds = 0L))

    expect_identical(tr$status, "needs_review", info = case)
    # The unaffected output still matches its reference.
    expect_true(tr$output_assessments[["work.copy"]]$reference_passed, info = case)
  }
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

test_that("a saved repair verdict beside lower findings only is not reused", {
  fx <- review_fix_fixture()
  repair <- recording_reviewer(function(req) valid_program_review_response(
    verdict = "repair_required", static_runnability = "material_issue",
    findings = list(review_defect())))
  first <- review_program_revision(fx$revision, fx$context, repair, paths = fx$paths)
  expect_true(review_program_revision(fx$revision, fx$context, repair,
    history = first$history, paths = fx$paths)$reused)

  saved <- first$history
  rev <- match(saved$active_revision_id, vapply(saved$revisions, `[[`, "", "revision_id"))
  last <- length(saved$revisions[[rev]]$events)
  saved$revisions[[rev]]$events[[last]]$review_record$findings <- list(review_defect(severity = "medium"))
  fresh <- recording_reviewer(function(req) clean_review_with(review_defect(severity = "medium")))
  again <- review_program_revision(fx$revision, fx$context, fresh, history = saved, paths = fx$paths)
  expect_false(isTRUE(again$reused))
  expect_identical(again$verdict, "reviewed_no_material_finding")
  expect_length(fresh$requests(), 1)
})

test_that("findings left beside a clean verdict are listed for a person", {
  finding <- function(text, ...) utils::modifyList(list(category = "translation_defect", severity = "medium",
    sas_evidence = text, r_evidence = "r"), list(...))
  evidence <- function(verdict, findings) list(active_revision_id = "r1", revisions = list(list(
    revision_id = "r1", events = list(list(type = "review_completed", verdict = verdict, findings = findings)))))
  listed <- human_judgment_findings(list(
    p01 = evidence("reviewed_no_material_finding", list(finding("label dropped"), finding("width differs", severity = "low"))),
    p02 = evidence("repair_required", list(finding("wrong value", severity = "high"), finding("also noted"),
      finding("the SAS is wrong", category = "source_syntax_claim"))),
    p03 = evidence("reviewed_no_material_finding", list()),
    p04 = evidence("reviewed_no_material_finding", lapply(sprintf("note %d", 1:7), finding))))
  expect_identical(listed, c(
    "p01: label dropped | width differs",
    # A repair is under way for the other findings of a repair verdict.
    "p02: the SAS is wrong",
    "p04: note 1 | note 2 | note 3 | note 4 | note 5 | 2 more in the machine report"))
})

test_that("a repair verdict that waits on a dependency is listed apart from one a repair takes", {
  finding <- function(text, ...) utils::modifyList(list(category = "translation_defect", severity = "high",
    sas_evidence = text, r_evidence = "r"), list(...))
  evidence <- function(verdict, findings) list(active_revision_id = "r1", revisions = list(list(
    revision_id = "r1", events = list(list(type = "review_completed", verdict = verdict, findings = findings)))))
  open <- finding("flag depends on the macro", unresolved_dependencies = list("%derive_flag", "adsl"))
  # The answer check passes it: the finding is graded high. The repair queue
  # leaves it: the dependency is open.
  expect_length(review_verdict_problems("repair_required", list(open)), 0L)
  expect_length(source_grounded_review_findings(list(findings = list(open))), 0L)
  held <- held_repair_verdicts(list(
    p01 = evidence("repair_required", list(open, finding("also open", unresolved_dependencies = "adsl"))),
    # One finding the repair can take is enough to start it.
    p02 = evidence("repair_required", list(open, finding("wrong value"))),
    p03 = evidence("repair_required", list(finding("no R cited", r_evidence = ""))),
    p04 = evidence("reviewed_no_material_finding", list(finding("noted", severity = "low"))),
    p05 = list(revisions = list())))
  expect_identical(held, c(
    "p01: waits on %derive_flag, adsl",
    "p03: no finding graded material or high cites both the SAS source and the R code"))
  # What the classifier leaves to a person is not waiting on anything, even
  # when it names a component; the findings beside it give the reason.
  claim <- finding("the SAS is wrong", category = "source_syntax_claim", repair_disposition = "source_syntax_claim_only")
  in_run <- finding("needs the caller", category = "missing_context", repair_disposition = "context_available",
    unresolved_dependencies = list("p01"))
  absent <- finding("body was cut", category = "missing_context", repair_disposition = "awaiting_context")
  expect_identical(held_repair_verdicts(list(
    p01 = evidence("repair_required", list(claim)),
    p02 = evidence("repair_required", list(in_run)),
    p03 = evidence("repair_required", list(claim, in_run, open)),
    p04 = evidence("repair_required", list(in_run, absent)),
    p05 = evidence("repair_required", list(claim, finding("no SAS cited", sas_evidence = ""))),
    p06 = evidence("repair_required", list(finding("minor", severity = "low"))),
    p07 = evidence("repair_required", list(claim, finding("wrong value"))))), c(
    "p01: its findings are left to human judgment",
    "p02: its findings are left to human judgment",
    "p03: waits on %derive_flag, adsl",
    "p04: waits on context the run could not supply",
    "p05: no finding graded material or high cites both the SAS source and the R code",
    "p06: no finding is graded material or high"))
  # A review that could not be completed afterwards is the one that stands.
  later <- evidence("repair_required", list(open))
  later$revisions[[1L]]$events[[2L]] <- list(type = "review_unavailable", verdict = "review_unavailable")
  expect_null(held_repair_verdicts(list(p01 = later)))
  later$revisions[[1L]]$events[[3L]] <- list(type = "review_completed", verdict = "repair_required", findings = list(open))
  expect_identical(held_repair_verdicts(list(p01 = later)), "p01: waits on %derive_flag, adsl")
  report <- list(status = "needs_review", component_evidence = list(
    p01 = c(evidence("repair_required", list(open)), list(review_status = "repair_required"))))
  details <- migration_run_outcome(list(), report,
    list(completed_attempts = list(), incomplete_attempt_ids = character()))$details
  expect_true("Repair verdicts no automated repair takes: p01: waits on %derive_flag, adsl" %in% details)
})
