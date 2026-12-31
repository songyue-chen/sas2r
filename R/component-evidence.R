#' Component evidence binding and revision history
#'
#' Implements hash-bound component revisions, completed review evidence,
#' coverage, blockers, monotonic promotion ladder, and output-lineage evidence evaluation.

#' Create a new component binding record
#'
#' Derives a canonical binding hash strictly from five canonical components:
#' source_hash, r_hash, helper_hash, prompt_skill_hash, and dependency_closure_hash.
#'
#' @param source_hash Hash of the SAS source unit/file.
#' @param r_hash Hash of the generated R program.
#' @param helper_hash Hash of the helper functions snapshot.
#' @param prompt_skill_hash Combined hash of worker prompts, schemas, and routed skills.
#' @param dependency_closure_hash Hash of the upstream dependency closure.
#' @return A named list representing the component binding.
#' @noRd
new_component_binding <- function(
  source_hash,
  r_hash,
  helper_hash,
  prompt_skill_hash,
  dependency_closure_hash
) {
  payload <- list(
    source_hash = source_hash,
    r_hash = r_hash,
    helper_hash = helper_hash,
    prompt_skill_hash = prompt_skill_hash,
    dependency_closure_hash = dependency_closure_hash
  )
  for (nm in names(payload)) {
    val <- payload[[nm]]
    abort_if(!is.character(val) || length(val) != 1L || !nzchar(val),
      "{.arg {nm}} must be a non-empty string", "sas2r_invalid_argument")
  }

  payload <- lapply(payload, as.character)
  b_hash <- migration_hash(payload)
  structure(c(payload, binding_hash = b_hash, hash = b_hash),
            class = "sas2r_component_binding")
}

# The checked hash of a binding, and the revision that starts when a component
# takes it. Both ways of starting a revision go through here.
checked_binding_hash <- function(binding, .envir = parent.frame()) {
  abort_if(!inherits(binding, "sas2r_component_binding") && !is.list(binding),
    "{.arg binding} must be a component binding object", "sas2r_invalid_argument", .envir)
  b_hash <- binding$binding_hash %||% binding$hash
  abort_if(is.null(b_hash) || !nzchar(b_hash),
    "{.arg binding} must contain a valid binding_hash", "sas2r_invalid_argument", .envir)
  b_hash
}

started_revision <- function(component_id, binding, b_hash, rev_id, created_at) {
  list(
    component_id = component_id,
    revision_id = rev_id,
    binding = binding,
    level = NULL,
    coverage = character(),
    basis_ids = character(),
    blockers = character(),
    runtime_deferred = NULL,
    review_unavailable = FALSE,
    created_at = created_at,
    events = list(list(
      type = "binding_activated", revision_id = rev_id,
      binding_hash = b_hash, created_at = created_at
    ))
  )
}

# A rejected repair may be the last revision. Only the active ID identifies
# the revision whose evidence can be read or updated.
active_revision_index <- function(history) {
  active <- which(vapply(history$revisions, function(r) {
    identical(r$revision_id, history$active_revision_id)
  }, logical(1)))
  abort_if(!is_scalar_character(history$active_revision_id) || length(active) != 1L,
    "Evidence history must identify exactly one active revision", "sas2r_invalid_state")
  active
}

add_revision_event <- function(rev, ...) {
  rev$events <- c(rev$events, list(list(...)))
  rev
}

#' Create a new component evidence history record
#'
#' @param component_id Unique component identifier.
#' @param binding Optional component binding object from `new_component_binding()`.
#' @param schema_version Migration schema version string.
#' @param created_at ISO 8601 creation timestamp.
#' @return A named list representing the component evidence history.
#' @noRd
new_component_evidence_history <- function(
  component_id,
  binding = NULL,
  schema_version = MIGRATION_SCHEMA_VERSION,
  created_at = NULL
) {
  abort_if(!is.character(component_id) || length(component_id) != 1L || !nzchar(component_id),
    "{.arg component_id} must be a non-empty string", "sas2r_invalid_argument")
  created_at <- created_at %||% utc_timestamp()
  revisions <- list()
  active_revision_id <- NULL

  if (!is.null(binding)) {
    b_hash <- checked_binding_hash(binding)
    active_revision_id <- paste0("rev_", substr(b_hash, 1L, 16L))
    revisions <- list(started_revision(component_id, binding, b_hash, active_revision_id, created_at))
  }

  structure(
    list(
      schema_version = schema_version,
      component_id = component_id,
      active_revision_id = active_revision_id,
      revisions = revisions,
      created_at = created_at
    ),
    class = "sas2r_component_evidence_history"
  )
}

#' Get the active revision evidence record for a component
#'
#' @param history A component evidence history object.
#' @return The active revision record list, or NULL if no revisions exist.
#' @noRd
current_component_evidence <- function(history) {
  if (is.null(history) || length(history$revisions) == 0L) {
    return(NULL)
  }
  history$revisions[[active_revision_index(history)]]
}

#' Record review unavailable on the active component revision
#'
#' Adds a blocker to the active revision without granting evidence level,
#' sets review_unavailable to TRUE, and records the event in append-only history.
#'
#' @param history A component evidence history object.
#' @param reason Explanatory reason (e.g. "provider_timeout", "llm_rate_limit").
#' @param created_at Optional ISO 8601 timestamp.
#' @return Updated component evidence history object.
#' @noRd
record_review_unavailable <- function(history, reason = "review_unavailable", created_at = NULL) {
  abort_if(is.null(history) || length(history$revisions) == 0L,
    "History has no active revision to record review unavailable", "sas2r_invalid_state")
  reason_str <- redact_secrets(as.character(reason))
  if (!length(reason_str) || !nzchar(reason_str[1L])) reason_str <- "review_unavailable"

  idx <- active_revision_index(history)
  rev <- history$revisions[[idx]]
  rev$review_unavailable <- TRUE
  rev$blockers <- unique(c(rev$blockers, reason_str))
  history$revisions[[idx]] <- add_revision_event(rev, type = "review_unavailable",
    reason = reason_str, created_at = created_at %||% utc_timestamp())
  history
}

#' Record runtime deferred on the active component revision
#'
#' Sets runtime_deferred reason on the active revision and records event in append-only history.
#'
#' @param history A component evidence history object.
#' @param reason Explanatory reason (e.g. "execute_disabled", "no_callable_path", "missing_dependency").
#' @param created_at Optional ISO 8601 timestamp.
#' @return Updated component evidence history object.
#' @noRd
record_runtime_deferred <- function(history, reason = "execute_disabled", created_at = NULL) {
  if (is.null(history) || length(history$revisions) == 0L) return(history)
  reason_str <- as.character(reason)
  if (!length(reason_str) || !nzchar(reason_str[1L])) reason_str <- "execute_disabled"

  idx <- active_revision_index(history)
  rev <- history$revisions[[idx]]
  rev$runtime_deferred <- reason_str
  history$revisions[[idx]] <- add_revision_event(rev, type = "runtime_deferred",
    reason = reason_str, created_at = created_at %||% utc_timestamp())
  history
}

#' Record completed review on the active component revision
#'
#' The only valid path to the `reviewed_only` evidence level.
#' Resolves active review_unavailable blockers while preserving historical events.
#'
#' @param history A component evidence history object.
#' @param verdict Review verdict enum: "reviewed_no_material_finding", "repair_required", or "review_unavailable".
#' @param runtime_deferred Optional precise reason why runtime verification is deferred (e.g. "no_callable_path").
#' @param basis_id Optional evidence basis identifier.
#' @param basis_ids Optional character vector of evidence basis identifiers.
#' @param findings Optional list of reviewer findings.
#' @param created_at Optional ISO 8601 timestamp.
#' @return Updated component evidence history object.
#' @noRd
record_completed_review <- function(
  history,
  verdict = "reviewed_no_material_finding",
  runtime_deferred = NULL,
  basis_id = NULL,
  basis_ids = character(),
  findings = list(),
  created_at = NULL
) {
  abort_if(is.null(history) || length(history$revisions) == 0L,
    "History has no active revision to record review", "sas2r_invalid_state")
  abort_if(!is.character(verdict) || length(verdict) != 1L,
    "verdict must be a single string", "sas2r_invalid_argument")
  created_at <- created_at %||% utc_timestamp()

  if (identical(verdict, "review_unavailable")) {
    return(record_review_unavailable(history, reason = "review_unavailable", created_at = created_at))
  }

  active_idx <- active_revision_index(history)

  rev <- history$revisions[[active_idx]]
  rev$basis_ids <- nonempty(unique(c(rev$basis_ids, basis_id, basis_ids)))

  if (identical(verdict, "repair_required")) {
    rev$blockers <- unique(c(rev$blockers, "repair_required"))
    history$revisions[[active_idx]] <- add_revision_event(rev, type = "review_completed",
      verdict = verdict, basis_id = basis_id, findings = as.list(findings), created_at = created_at)
    return(history)
  }

  if (identical(verdict, "reviewed_no_material_finding")) {
    rev$level <- "reviewed_only"
    rev$review_unavailable <- FALSE
    # Clear review-unavailable and repair-required blockers
    review_blockers <- c("provider_timeout", "llm_rate_limit", "provider_crash",
                         "review_unavailable", "repair_required",
                         unlist(lapply(Filter(function(ev) identical(ev$type, "review_unavailable"),
                                              rev$events), `[[`, "reason")))
    rev$blockers <- setdiff(rev$blockers, review_blockers)
    if (!is.null(runtime_deferred) && nzchar(runtime_deferred)) {
      rev$runtime_deferred <- as.character(runtime_deferred)
    }
    history$revisions[[active_idx]] <- add_revision_event(rev, type = "review_completed",
      verdict = verdict, runtime_deferred = rev$runtime_deferred, basis_ids = rev$basis_ids,
      findings = as.list(findings), created_at = created_at)
    return(history)
  }

  cli::cli_abort(
    "invalid review verdict: {.val {verdict}}; must be one of {.val {c('reviewed_no_material_finding', 'repair_required', 'review_unavailable')}}",
    class = "sas2r_invalid_verdict"
  )
}

#' Promote evidence level on the active component revision
#'
#' Enforces monotonic ladder: reviewed_only -> runtime_verified -> output_verified -> reference_validated.
#' Rejects invalid skips, demotions, and missing coverage/basis.
#'
#' @param history A component evidence history object.
#' @param target_level Target evidence level from `COMPONENT_EVIDENCE_LEVELS`.
#' @param coverage Optional coverage string or character vector (e.g. "call:macro(x=1)", "dataset:work.ds").
#' @param basis_ids Optional character vector of basis IDs.
#' @param basis_id Optional single basis ID.
#' @param created_at Optional ISO 8601 timestamp.
#' @return Updated component evidence history object.
#' @noRd
promote_component_evidence <- function(
  history,
  target_level,
  coverage = NULL,
  basis_ids = character(),
  basis_id = NULL,
  created_at = NULL
) {
  abort_if(is.null(history) || length(history$revisions) == 0L,
    "History has no active revision to promote", "sas2r_invalid_state")
  abort_if(!is.character(target_level) || length(target_level) != 1L ||
             !target_level %in% COMPONENT_EVIDENCE_LEVELS,
    "invalid target evidence level: {.val {target_level}}; must be one of {.val {COMPONENT_EVIDENCE_LEVELS}}",
    "sas2r_invalid_evidence_level")

  active_idx <- active_revision_index(history)
  rev <- history$revisions[[active_idx]]
  curr_level <- rev$level
  here <- environment()
  refuse_if <- function(problem, message) {
    abort_if(problem, message, "sas2r_invalid_evidence_promotion", here)
  }

  refuse_if(isTRUE(rev$review_unavailable),
    "Cannot promote component evidence while review is unavailable")
  refuse_if(length(rev$blockers) > 0L,
    "Cannot promote component evidence with active blockers: {.val {rev$blockers}}")
  curr_rank <- if (!is.null(curr_level)) match(curr_level, COMPONENT_EVIDENCE_LEVELS) else 0L
  target_rank <- match(target_level, COMPONENT_EVIDENCE_LEVELS)
  refuse_if(target_rank < curr_rank,
    "Cannot demote component evidence from {.val {curr_level}} to {.val {target_level}}")

  supplied_basis <- nonempty(unique(c(basis_id, basis_ids)))
  cov_vec <- nonempty(unique(as.character(coverage)))

  # Each level follows the one before it, and reaching it takes evidence of its
  # own: what must have come first, then what must be supplied.
  needs <- switch(target_level,
    runtime_verified = c("completed review (reviewed_only)", "non-empty execution coverage"),
    output_verified = c("prior runtime_verified level", "output coverage or basis identifier"),
    reference_validated = c("prior output_verified level", "reference comparison basis identifiers"))
  if (is.null(needs)) {
    refuse_if(is.null(curr_level),
      "reviewed_only requires completed review via record_completed_review()")
  } else {
    refuse_if(curr_rank < target_rank - 1L,
      "{target_level} requires {needs[[1L]]}; current level is {.val {curr_level %||% 'none'}}")
    supplied <- c(supplied_basis, if (!identical(target_level, "reference_validated")) cov_vec)
    refuse_if(!identical(curr_level, target_level) && length(supplied) == 0L,
      "{target_level} requires {needs[[2L]]}")
  }

  rev$level <- target_level
  rev$coverage <- unique(c(rev$coverage, cov_vec))
  rev$basis_ids <- unique(c(rev$basis_ids, supplied_basis))
  history$revisions[[active_idx]] <- add_revision_event(rev, type = "evidence_promoted",
    from_level = curr_level, to_level = target_level, coverage = rev$coverage,
    basis_ids = rev$basis_ids, created_at = created_at %||% utc_timestamp())
  history
}

#' Activate a new component binding on an evidence history
#'
#' Creates a new active revision with no evidence level (resetting level, coverage,
#' basis, and blockers) while preserving all prior revisions immutably.
#'
#' @param history A component evidence history object.
#' @param binding A component binding object from `new_component_binding()`.
#' @param created_at Optional ISO 8601 timestamp.
#' @return Updated component evidence history object with new active revision.
#' @noRd
activate_component_binding <- function(history, binding, created_at = NULL) {
  abort_if(is.null(history) || !inherits(history, "sas2r_component_evidence_history") && !is.list(history),
    "{.arg history} must be a component evidence history object", "sas2r_invalid_argument")
  b_hash <- checked_binding_hash(binding)
  rev_id <- paste0("rev_", substr(b_hash, 1L, 16L))
  if (rev_id %in% vapply(history$revisions, function(r) r$revision_id, character(1))) {
    rev_id <- paste0(rev_id, "_", length(history$revisions) + 1L)
  }
  history$revisions <- c(history$revisions, list(started_revision(
    history$component_id, binding, b_hash, rev_id, created_at %||% utc_timestamp())))
  history$active_revision_id <- rev_id
  history
}

#' Evaluate evidence across the upstream lineage of a target output
#'
#' Traverses the dependency graph upstream from a target output node/key, evaluates
#' current evidence across all contributing components, and reports summary evidence.
#' Explicitly ignores unrelated low evidence components that are outside the target's lineage.
#'
#' @param graph Dependency graph with `nodes` and `edges`.
#' @param histories Named list of component evidence histories keyed by component_id,
#'   or a list of component evidence history objects.
#' @param target_id Final output target key or identifier.
#' @return Named list representing the lineage evidence assessment:
#'   \describe{
#'     \item{target_id}{The target identifier evaluated.}
#'     \item{upstream_components}{Character vector of upstream component IDs.}
#'     \item{min_level}{Lowest evidence level achieved across upstream components, or NULL.}
#'     \item{review_unavailable}{Logical indicating if any upstream component has review unavailable.}
#'     \item{blockers}{Character vector of all active blockers in upstream lineage.}
#'     \item{runtime_deferred}{Named list of runtime deferred reasons for upstream components.}
#'     \item{is_blocked}{Logical indicating if the lineage is currently blocked.}
#'     \item{is_ready}{Logical indicating if all upstream components have verified evidence and no blockers.}
#'     \item{component_evidence}{Named list of active revision evidence per upstream component.}
#'   }
#' @noRd
evidence_for_output_lineage <- function(graph, histories, target_id) {
  abort_if(!is.character(target_id) || length(target_id) != 1L || !nzchar(target_id),
    "{.arg target_id} must be a non-empty string", "sas2r_invalid_argument")

  nodes <- if (is.list(graph) && !is.null(graph$nodes)) graph$nodes else tibble::tibble()
  edges <- if (is.list(graph) && !is.null(graph$edges)) graph$edges else tibble::tibble()

  # Normalize histories map (component_id -> history)
  hist_map <- list()
  if (is.list(histories)) {
    if (!is.null(names(histories)) && all(nzchar(names(histories)))) {
      hist_map <- histories
    } else {
      for (h in histories) {
        if (!is.null(h$component_id)) {
          hist_map[[h$component_id]] <- h
        }
      }
    }
  }

  # Find target nodes in graph
  norm_tgt <- tolower(target_id)
  target_node_ids <- character()

  if (nrow(nodes) > 0L) {
    match_idx <- which(
      tolower(nodes$component_id) == norm_tgt |
      tolower(nodes$node_id) == norm_tgt
    )
    if (length(match_idx) > 0L) {
      target_node_ids <- nodes$node_id[match_idx]
    }
  }

  if (length(target_node_ids) == 0L && nrow(edges) > 0L) {
    edge_match <- which(tolower(edges$detail) == norm_tgt)
    if (length(edge_match) > 0L) {
      target_node_ids <- unique(c(edges$from[edge_match], edges$to[edge_match]))
    }
  }

  # Backward BFS along incoming edges (to -> from)
  visited_nodes <- character()
  queue <- target_node_ids
  visited_nodes <- queue

  if (nrow(edges) > 0L && length(queue) > 0L) {
    while (length(queue) > 0L) {
      curr <- queue[1L]
      queue <- queue[-1L]
      incoming_from <- edges$from[edges$to == curr]
      new_nodes <- setdiff(incoming_from, visited_nodes)
      if (length(new_nodes) > 0L) {
        visited_nodes <- c(visited_nodes, new_nodes)
        queue <- c(queue, new_nodes)
      }
    }
  }

  # Extract upstream component IDs from visited nodes
  upstream_cids <- character()
  if (nrow(nodes) > 0L && length(visited_nodes) > 0L) {
    v_nodes <- nodes[nodes$node_id %in% visited_nodes, ]
    sched_nodes <- v_nodes[!v_nodes$type %in% c("final_output", "unresolved_dependency"), ]
    if (nrow(sched_nodes) > 0L) {
      upstream_cids <- unique(sched_nodes$component_id)
    }
  }

  # Also include transitive dependency closures for all discovered components
  if (length(upstream_cids) > 0L && is.list(graph)) {
    for (cid in upstream_cids) {
      cls <- dependency_closure(graph, cid)
      if (length(cls) > 0L) {
        upstream_cids <- unique(c(upstream_cids, cls))
      }
    }
  }

  # If graph had no nodes matching target, fallback to target as component
  if (length(upstream_cids) == 0L) {
    if (target_id %in% names(hist_map)) {
      upstream_cids <- target_id
      if (is.list(graph)) {
        cls <- dependency_closure(graph, target_id)
        upstream_cids <- unique(c(upstream_cids, cls))
      }
    }
  }

  # Stable order if graph schedule is available
  if (is.list(graph) && !is.null(graph$nodes) && nrow(graph$nodes) > 0L) {
    sched <- or_null(stable_dependency_schedule(graph))
    if (!is.null(sched) && nrow(sched) > 0L) {
      ordered_cids <- sched$component_id[sched$component_id %in% upstream_cids]
      remaining <- setdiff(upstream_cids, ordered_cids)
      upstream_cids <- c(ordered_cids, remaining)
    }
  }

  # Evaluate evidence for each upstream component
  comp_ev_map <- list()
  all_blockers <- character()
  all_deferred <- list()
  has_review_unavail <- FALSE
  levels <- character()
  has_unreviewed <- FALSE

  for (cid in upstream_cids) {
    h <- hist_map[[cid]]
    ev <- if (!is.null(h)) current_component_evidence(h)
    if (is.null(ev)) {
      ev <- list(
        component_id = cid,
        revision_id = NA_character_,
        level = NULL,
        coverage = character(),
        basis_ids = character(),
        blockers = if (is.null(h)) "missing_evidence_history" else "no_revisions",
        runtime_deferred = NULL,
        review_unavailable = TRUE
      )
    }
    if (isTRUE(ev$review_unavailable)) has_review_unavail <- TRUE
    if (length(ev$blockers) > 0L) all_blockers <- unique(c(all_blockers, ev$blockers))
    if (!is.null(ev$runtime_deferred) && nzchar(ev$runtime_deferred)) {
      all_deferred[[cid]] <- ev$runtime_deferred
    }
    if (is.null(ev$level)) has_unreviewed <- TRUE else levels <- c(levels, ev$level)
    comp_ev_map[[cid]] <- ev
  }

  # Compute min_level
  min_level <- NULL
  if (!has_unreviewed && length(levels) > 0L && length(levels) == length(upstream_cids)) {
    level_ranks <- match(levels, COMPONENT_EVIDENCE_LEVELS)
    if (!anyNA(level_ranks) && length(level_ranks) > 0L) {
      min_rank <- min(level_ranks)
      min_level <- COMPONENT_EVIDENCE_LEVELS[min_rank]
    }
  }

  is_blocked <- isTRUE(has_review_unavail) || length(all_blockers) > 0L
  is_ready <- !is_blocked && !is.null(min_level)

  list(
    target_id = target_id,
    upstream_components = upstream_cids,
    min_level = min_level,
    review_unavailable = has_review_unavail,
    blockers = all_blockers,
    runtime_deferred = all_deferred,
    is_blocked = is_blocked,
    is_ready = is_ready,
    component_evidence = comp_ev_map
  )
}

# Keep the mechanical gate attached to the revision that was checked.
record_program_checks <- function(history, checks) {
  idx <- active_revision_index(history)
  history$revisions[[idx]]$mechanical_check <- list(check_id = checks$check_id, pass = isTRUE(checks$pass))
  history$revisions[[idx]]$blockers <- unique(c(
    setdiff(history$revisions[[idx]]$blockers, "mechanical_checks_failed"),
    if (!isTRUE(checks$pass)) "mechanical_checks_failed"
  ))
  history
}

# Record execution independently of review completion. A passed smoke run is
# still observable when an unavailable review prevents evidence promotion.
record_program_smoke <- function(history, result) {
  idx <- active_revision_index(history)
  rev <- history$revisions[[idx]]
  rev$runtime_deferred <- NULL
  rev <- add_revision_event(rev,
    type = "program_smoke",
    record_path = result$record_path,
    raw_output_retention = result$raw_output_retention,
    status = if (!is.null(result$blocked_by)) "blocked" else if (isTRUE(result$passed)) "passed" else "failed",
    blocked_by = result$blocked_by,
    failed_callee_component_id = result$failed_callee_component_id,
    condition = result$condition,
    population_checks = result$population_checks,
    log_notes = result$log_notes,
    execution_id = result$execution_id,
    created_at = utc_timestamp()
  )
  rev$blockers <- rev$blockers[rev$blockers != "smoke_failed" & !startsWith(rev$blockers, "blocked_by:")]
  if (!is.null(result$blocked_by)) {
    rev$blockers <- c(rev$blockers, paste0("blocked_by:", result$blocked_by))
  } else if (!isTRUE(result$passed)) {
    rev$blockers <- c(rev$blockers, "smoke_failed")
  }
  history$revisions[[idx]] <- rev
  history
}

# A successful bundle supersedes earlier runtime failures only on the exact
# binding it executed. Keep the smoke event and all non-runtime blockers.
record_bundle_execution <- function(history, attempt) {
  rev <- current_component_evidence(history)
  if (is.null(rev)) return(history)
  cid <- history$component_id
  binding <- attempt$revision_manifest[[cid]]$binding_hash
  if (!isTRUE(attempt$completed) || !isTRUE(attempt$passed) ||
      isTRUE(attempt$deferred) || !cid %in% attempt$executed_component_ids ||
      is.null(binding) || !identical(binding, rev$binding$binding_hash)) return(history)

  rev$blockers <- rev$blockers[rev$blockers != "smoke_failed" & !startsWith(rev$blockers, "blocked_by:")]
  rev$runtime_deferred <- NULL
  record_path <- file.path(attempt$attempt_dir, "record.json")
  recorded <- any(vapply(rev$events, function(e)
    identical(e$type, "bundle_execution") && identical(e$record_path, record_path), logical(1)))
  if (!recorded) rev <- add_revision_event(rev,
    type = "bundle_execution", status = "passed", attempt_id = attempt$attempt_id,
    binding_hash = binding, record_path = record_path,
    created_at = attempt$completed_at
  )
  history$revisions[[active_revision_index(history)]] <- rev
  if (identical(rev$level, "reviewed_only") && !isTRUE(rev$review_unavailable) && !length(rev$blockers)) {
    history <- promote_component_evidence(history, "runtime_verified",
      coverage = paste0("call:", cid), basis_id = attempt$attempt_id)
  }
  history
}

# Derive review status from the active revision's authoritative event history.
component_review_record <- function(history) {
  events <- current_component_evidence(history)$events %||% list()
  reviews <- Filter(function(ev) ev$type %in% c("review_completed", "review_unavailable"), events)
  if (!length(reviews)) return(list(verdict = "review_unavailable"))
  last <- reviews[[length(reviews)]]
  list(verdict = last$verdict %||% "review_unavailable", findings = last$findings,
    review_id = last$basis_id)
}

component_review_verdict <- function(history) {
  component_review_record(history)$verdict
}
