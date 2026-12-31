mismatch_review_note <- function(unavailable) {
  if (length(unavailable)) sprintf("Source mismatch review unavailable for %d component(s): %s",
    length(unavailable), paste(names(unavailable), collapse = ", "))
}

outcome_readiness_lines <- function(readiness, bundles, selected, graph) {
  completed <- Filter(function(x) isTRUE(x$passed) && !isTRUE(x$deferred) &&
    identical(x$attempt_id, selected$attempt_id) && identical(x$run_id, selected$run_id), bundles)
  if (!length(completed)) return(readiness_warning_lines(readiness))
  executed <- unlist(completed[[1L]]$executed_component_ids, use.names = FALSE)
  nodes <- graph$nodes
  macros <- nodes$component_id[nodes$type == "macro"]
  grouped <- vapply(readiness$warnings, function(x) {
    if (isTRUE(x$blocks_execution)) return(FALSE)
    if (identical(x$kind, "macro_data_flow_deferred")) {
      # The bundle records completed programs, not individual macro invocations.
      callers <- setdiff(x$affected, macros)
      return(length(callers) > 0L && all(callers %in% executed))
    }
    identical(x$kind, "input_deferred") && startsWith(tolower(x$detail), "work.") &&
      length(x$affected) > 0L && all(x$affected %in% executed)
  }, logical(1))
  has_macros <- any(vapply(readiness$warnings[grouped], function(x)
    identical(x$kind, "macro_data_flow_deferred"), logical(1)))
  readiness$warnings <- readiness$warnings[!grouped]
  c(if (any(grouped)) sprintf(
      "Static analysis deferred %d WORK input or macro data flow %s. Affected programs completed in %s.%s See readiness diagnostics for details.",
      sum(grouped), if (sum(grouped) == 1L) "check" else "checks", selected$attempt_id,
      if (has_macros) " This does not establish which macro branches ran." else ""),
    readiness_warning_lines(readiness))
}

# A shared presentation of recorded activity, not another acceptance gate.
migration_run_outcome <- function(state, report, attempts) {
  failure <- report$diagnostics$failure
  status <- report$current_run_status %||% report$status
  severity <- if (!is.null(failure) || identical(status, "blocked")) "error" else
    if (identical(status, "needs_review")) "warning" else "info"
  title <- if (!is.null(failure)) "Run incomplete - failed" else switch(status,
    blocked = "Run incomplete - blocked", needs_review = "Run requires review",
    migration_ready = "Run migration-ready", validated = "Run validated", paste("Run status:", status))
  findings <- report$diagnostics$dependency_findings %||% list()
  blocking <- Filter(function(x) length(x$findings), findings)
  advisory <- Filter(function(x) length(x$advisory), findings)
  judgment <- human_judgment_findings(report$component_evidence %||% list())
  held <- held_repair_verdicts(report$component_evidence %||% list())
  readiness <- report$diagnostics$readiness
  failures <- report$diagnostics$component_failures %||% list()
  bundles <- Filter(function(x) identical(x$kind, "bundle"), attempts$completed_attempts)
  latest <- if (length(bundles)) utils::tail(bundles, 1L)[[1L]]
  stopped <- if (!is.null(latest) && !isTRUE(latest$passed) && !isTRUE(latest$deferred)) latest$condition
  affected <- unique(unlist(lapply(c(blocking,
    Filter(function(x) isTRUE(x$blocks_execution), readiness$warnings), failures), `[[`, "affected"), use.names = FALSE))
  affected <- unique(c(affected, stopped$component_id))
  pending <- names(Filter(function(x) x$review_status %in% c("repair_required", "review_unavailable"),
    report$component_evidence %||% list()))
  details <- c(
    if (!is.null(failure$stage)) paste("Stopped during:", failure$stage),
    if (!is.null(stopped$message)) paste0("Bundle execution stopped in ", stopped$component_id %||% "unknown component",
      " (", latest$attempt_id, "): ", cli::ansi_strip(stopped$message)),
    if (!is.null(stopped$message)) {
      missing <- missing_source_dataset(state, stopped$component_id, stopped)
      recorded <- recorded_dataset_output(latest, missing)
      if (length(recorded)) paste("The attempt recorded", paste(recorded, collapse = ", "),
        "but this reader could not find it. Check the effective library bindings; output contents remain unverified.")
    },
    if (!is.null(stopped$message)) paste("Bundle logs:", latest$stdout_path, latest$stderr_path),
    if (length(log_note_sentences(report$log_notes))) {
      named <- unique(unlist(lapply(log_notes_of(report$log_notes, "uninitialized_variable"),
        function(entries) vapply(entries, `[[`, "", "variable"))))
      merged <- names(log_notes_of(report$log_notes, "merge_repeats"))
      cut <- names(Filter(function(entries) any(vapply(entries, function(entry) isTRUE(entry$cut > 0L), logical(1))),
        log_notes_of(report$log_notes, "character_truncation")))
      lengths_differ <- setdiff(names(log_notes_of(report$log_notes, "character_truncation")), cut)
      paste0("SAS log notes: ", paste(c(
        if (length(named)) paste0(length(named), " uninitialized variable", if (length(named) == 1L) "" else "s",
          " read as missing (", paste(named, collapse = ", "), ")"),
        if (length(merged)) paste0("MERGE with repeats of BY values in more than one data set (",
          paste(merged, collapse = ", "), ")"),
        if (length(cut)) paste0("character values cut to the length of their variable (",
          paste(cut, collapse = ", "), ")"),
        if (length(lengths_differ)) paste0("a variable declared with more than one length (",
          paste(lengths_differ, collapse = ", "), ")")), collapse = "; "), "; see SAS log notes in the report.")
    },
    mismatch_review_note(report$diagnostics$source_mismatch_review_unavailable),
    if (length(pending)) paste0("Separate outstanding static reviews (not proof these paths executed): ",
      paste(pending, collapse = ", ")),
    if (length(held)) paste0("Repair verdicts no automated repair takes: ", paste(held, collapse = "; ")),
    if (!is.null(report$diagnostics$pipeline)) pipeline_coverage_lines(report$diagnostics$pipeline),
    if (length(report$diagnostics$execution_deferred)) paste("Execution unavailable:",
      paste(report$diagnostics$execution_deferred, collapse = "; ")),
    outcome_readiness_lines(readiness, bundles, state$selected_attempt, state$graph),
    vapply(names(blocking), function(id) paste0("Dependency findings for ", id, ": ",
      paste(blocking[[id]]$findings, collapse = ", ")), ""),
    vapply(names(advisory), function(id) paste0("Dependency observations for ", id,
      " (not blocking execution): ", paste(advisory[[id]]$advisory, collapse = ", ")), ""),
    if (length(judgment)) paste0("Findings for human judgment (no automated repair addresses them): ",
      paste(judgment, collapse = "; ")),
    vapply(names(failures), function(id) paste0("Component could not finish: ", id, " (",
      failures[[id]]$phase, "): ", failures[[id]]$reason,
      if (!is.null(failures[[id]]$logs)) paste0("; logs: ", failures[[id]]$logs)), ""),
    if (length(affected)) paste0(length(affected), " components with unresolved findings: ", paste(affected, collapse = ", ")))

  # Attempt records are run-scoped. A prepared/interrupted or deferred attempt
  # must not be counted as executed, even when a prior bundle remains selected.
  incomplete <- sum(startsWith(attempts$incomplete_attempt_ids, "bundle_attempt_"))
  deferred <- sum(vapply(bundles, function(x) isTRUE(x$deferred), logical(1)))
  executed <- length(bundles) - deferred
  passed <- sum(vapply(bundles, function(x) !isTRUE(x$deferred) && isTRUE(x$passed), logical(1)))
  bundle_status <- if (executed > 0L) sprintf(
    "EXECUTED (%d attempt%s; %d ran to completion, %d failed; %d deferred, %d incomplete)",
    executed, if (executed == 1L) "" else "s", passed, executed - passed, deferred, incomplete) else if (incomplete > 0L)
      sprintf("INCOMPLETE (%d prepared attempts; execution completion unknown)", incomplete) else if (deferred > 0L)
        sprintf("NOT RUN (%d deferred attempt%s)", deferred, if (deferred == 1L) "" else "s") else "NOT RUN (0 attempts)"
  skipped <- if (!is.null(latest)) as.character(unlist(latest$deferred_component_ids %||% character())) else character()
  if (length(skipped)) bundle_status <- paste0(bundle_status, "; not executed: ", paste(skipped, collapse = ", "))
  if (isFALSE(state$execute)) bundle_status <- paste0(bundle_status, "; execution disabled")

  # A bundle fixer has an attempt_id; immediate component fixes do not. Count
  # invocations, not tool-loop HTTP requests or accepted patches. Resume can load
  # previous usage, so only this run's request records contribute.
  records <- Filter(function(x) identical(x$run_id, report$run_id) &&
    identical(x$record_type, "request_started") && identical(x$agent, "fixer"),
    state$usage_budget$records %||% state$usage$records %||% list())
  fixes <- function(bundle) {
    selected <- Filter(function(x) identical(!is.null(x$attempt_id), bundle), records)
    ids <- unique(vapply(selected, function(x) x$invocation_id %||% x$request_id, ""))
    if (length(ids)) sprintf("INVOKED (%d fixer invocation%s; see review results)",
      length(ids), if (length(ids) == 1L) "" else "s") else "NOT INVOKED"
  }
  parallel <- report$diagnostics$parallel %||% report$environment$parallel
  total <- length(state$schedule$component_id)
  generated <- length(intersect(state$schedule$component_id, names(state$selected_revisions)))
  stages <- c(
    if (!is.null(parallel)) c("Translation workers" = paste0(parallel$effective, " effective",
      if (!is.null(parallel$observed$peak_workers)) paste0("; peak observed ", parallel$observed$peak_workers))),
    "Translation" = sprintf("%d of %d components have saved code; %d could not finish", generated, total, length(failures)),
    "Component fixes" = fixes(FALSE), "Bundle execution" = bundle_status,
    "Bundle-level fixes" = fixes(TRUE),
    "Required validation" = if (severity == "error") {
      if (executed == 0L || !is.null(failure) || length(affected)) "NOT COMPLETED" else "NOT PASSED"
    } else if (status == "needs_review") "REVIEW REQUIRED" else "PASSED (see reference coverage)")
  next_action <- if (length(failures)) "Resolve the component failures and any dependency findings before rerunning." else
    if (!is.null(stopped$message)) "Repair the reported bundle failure and resolve outstanding review findings before rerunning." else
    if (length(affected)) "Resolve the dependency findings before rerunning." else
    if (severity == "error") "Resolve the reported error or failed checks before rerunning." else
      if (severity == "warning") "Review the outstanding evidence and reported findings before use." else
        "Inspect output and reference coverage before use."
  list(severity = severity, title = title, reason = failure$message %||% report$status_reason,
    details = details, stages = as.list(stages), affected_components = affected,
    bundle_logs = if (!is.null(stopped$message)) list(stdout = latest$stdout_path, stderr = latest$stderr_path) else list(),
    next_action = next_action)
}

migration_outcome_lines <- function(outcome) {
  c(paste0(toupper(outcome$severity), ": ", outcome$title), outcome$reason,
    outcome$details, paste(names(outcome$stages), unlist(outcome$stages), sep = ": "),
    paste("Next action:", outcome$next_action))
}

# Reviewer findings that no fixer round can address: claims about the SAS
# source itself, context requests that only name components already in this
# run, and every finding left beside a clean verdict, which the reviewer
# graded below a repair. They are listed so a person sees them without
# opening each review; a component with many shows its first five.
human_judgment_findings <- function(evidence) {
  clip <- function(x, n = 240L) if (nchar(x) > n) paste0(substr(x, 1L, n - 3L), "...") else x
  unlist(lapply(names(evidence), function(cid) {
    last <- last_completed_review(evidence[[cid]])
    if (is.null(last)) return(NULL)
    clean <- identical(last$verdict, "reviewed_no_material_finding")
    findings <- Filter(function(f) clean || (f$repair_disposition %||% "") %in%
      c("source_syntax_claim_only", "context_available") || identical(f$category, "source_syntax_claim"),
      last$findings %||% list())
    if (!length(findings)) return(NULL)
    shown <- utils::head(findings, 5L)
    paste0(cid, ": ", paste(c(vapply(shown, function(f) clip(as.character(
      f$sas_evidence %||% f$r_evidence %||% "(no evidence text)")[1L]), ""),
      if (length(findings) > 5L) paste(length(findings) - 5L, "more in the machine report")), collapse = " | "))
  }), use.names = FALSE)
}

# The last completed review of a component's active revision, or NULL.
last_completed_review <- function(component) {
  revisions <- component$revisions %||% list()
  active <- component$active_revision_id
  ids <- vapply(revisions, function(r) r$revision_id %||% "", "")
  if (!is.null(active) && active %in% ids) revisions <- revisions[ids == active]
  events <- unlist(lapply(revisions, function(r) r$events %||% list()), recursive = FALSE)
  reviews <- Filter(function(e) identical(e$type, "review_completed"), events %||% list())
  if (length(reviews)) utils::tail(reviews, 1L)[[1L]]
}

# A repair verdict the run's repair does not take. That repair starts on a
# finding graded material or high that cites both the SAS and the R it is
# about and names no dependency still open (source_grounded_review_findings()).
# A component whose repair verdict rests on other findings only is not waiting
# for a repair of its own code. Each is listed with the reason, so it is not
# read as one more review a repair is under way for:
# - findings the classifier leaves to a person (a claim about the SAS source,
#   context that only names components of this run) are listed above as
#   findings for human judgment, and that is the reason given here;
# - of the rest, a dependency a graded finding names, or context the run
#   could not supply, is what the verdict waits on;
# - otherwise no graded finding cites both sources.
# The verdict is that of the review that stands for the active revision
# (component_review_record()): a review that later could not be completed
# leaves no repair verdict to hold.
held_repair_verdicts <- function(evidence) {
  for_a_person <- function(f) (f$repair_disposition %||% "") %in% c("source_syntax_claim_only", "context_available")
  unlist(lapply(names(evidence), function(cid) {
    review <- component_review_record(evidence[[cid]])
    if (!identical(review$verdict, "repair_required") || length(source_grounded_review_findings(review))) return(NULL)
    findings <- review$findings %||% list()
    candidates <- Filter(function(f) !for_a_person(f) && (f$severity %||% "") %in% c("material", "high"), findings)
    needs <- trimws(as.character(unlist(lapply(candidates, function(f) f$unresolved_dependencies))))
    needs <- unique(needs[nzchar(needs)])
    waiting <- any(vapply(candidates, function(f) identical(f$repair_disposition, "awaiting_context"), logical(1)))
    paste0(cid, ": ", if (length(needs)) paste("waits on", paste(needs, collapse = ", ")) else
      if (waiting) "waits on context the run could not supply" else
      if (length(candidates)) "no finding graded material or high cites both the SAS source and the R code" else
      if (any(vapply(findings, for_a_person, logical(1)))) "its findings are left to human judgment" else
      "no finding is graded material or high")
  }), use.names = FALSE)
}
