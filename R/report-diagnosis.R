# One-way report advice. Never used for repairs, candidate selection or status.
current_report_findings <- function(state) {
  result <- list()
  for (cid in names(state$histories)) {
    events <- current_component_evidence(state$histories[[cid]])$events %||% list()
    reviews <- Filter(function(e) e$type %in% c("review_completed", "source_mismatch_review"), events)
    if (!length(reviews)) next
    # Keep only the latest opinion about the selected revision.
    event <- utils::tail(reviews, 1L)[[1L]]
    for (finding in event$findings %||% list()) {
      for (target in unique(c(event$target_keys, finding$affected_outputs))) {
        result[[length(result) + 1L]] <- list(target = target, component_id = cid,
          sas_evidence = finding$sas_evidence, r_evidence = finding$r_evidence,
          possible_cause = "A source/code review raised the finding below. Whether it explains these comparison differences is unverified.",
          next_action = "Check the cited SAS and R operations and related programs before changing code.")
      }
    }
  }
  result
}

# `keys` names every unresolved target, including one whose summary was
# withheld: its code is still worth reading.
report_diagnosis_context <- function(state, summaries, limit = 24000L, keys = names(summaries)) {
  ids <- unique(unlist(lapply(keys, function(key)
    state$assessment$lineage_by_target[[key]]$upstream_components %||%
      graph_output_writers(state$graph, key)), use.names = FALSE))
  report_advice_context(state, list(discrepancies = summaries,
    execution_order = state$graph$execution_order), ids, limit)
}

report_advice_context <- function(state, evidence, ids, limit = 24000L) {
  text <- as.character(jsonlite::toJSON(evidence, auto_unbox = TRUE, null = "null"))
  truncated <- nchar(text) > limit
  text <- substr(text, 1L, limit)
  ids <- unique(c(ids, unlist(lapply(ids, function(cid)
    context_component_dependencies(state$graph, cid)), use.names = FALSE)))
  for (cid in ids) {
    block <- paste0("\nComponent: ", cid, "\nSAS:\n", component_source_text(state$graph, cid),
      "\nSelected R:\n", state$selected_revisions[[cid]]$r_code %||% "Unavailable")
    remaining <- max(0L, limit - nchar(text))
    text <- paste0(text, substr(block, 1L, remaining))
    if (nchar(block) > remaining) { truncated <- TRUE; break }
  }
  list(text = paste0(text, if (truncated) "\n[Context truncated; omitted code is unknown.]"), truncated = truncated)
}

request_report_advice <- function(llm, budget, packet, prompt_name, schema_name, agent,
                                  schema_version = "1") {
  settings <- attr(llm, "parallel_config", exact = TRUE)
  if (!is.null(settings)) {
    settings$max_tries <- 1L
    timeout <- if (!isTRUE(attr(settings, "timeout_defaulted", exact = TRUE))) settings$timeout_seconds
    settings$timeout_seconds <- min(timeout %||% 120, 300)
    llm <- sas_llm(settings)
  }
  schema <- jsonlite::read_json(system.file("schemas",
    paste0(prompt_name, "-v", schema_version, ".json"), package = "sas2r"))
  prompt <- paste(readLines(system.file("prompts", paste0(prompt_name, ".md"), package = "sas2r"),
    warn = FALSE), collapse = "\n")
  schema_mode <- if (identical(llm_capabilities_for(llm)$structured_output, "native")) "native" else "fallback"
  if (identical(schema_mode, "fallback")) {
    prompt <- llm_prompt_with_output_schema(prompt, schema)
  }
  request <- llm_request(messages = list(list(role = "system", content = prompt),
    list(role = "user", content = llm_audit_redactor(llm)(packet$text))), output_schema = schema,
    schema_name = schema_name, schema_version = schema_version,
    schema_mode = schema_mode,
    max_output_tokens = llm$model_parameters$max_output_tokens %||% 4096L,
    reasoning_effort = llm$model_parameters$reasoning_effort,
    temperature = llm$model_parameters$temperature, top_p = llm$model_parameters$top_p)
  response <- attempt_llm_request(request, llm, usage_budget = budget,
    audit_context = list(purpose = agent, agent = agent))
  errors <- if (identical(response$status, "completed")) {
    if (!identical(response$action, "final")) {
      "Expected a final answer."
    } else if (is.list(response$data) && identical(response$data$parse_error, TRUE) &&
        !is.null(response$data$raw)) {
      "The answer could not be parsed as JSON."
    } else {
      # An unexpected key may contain copied project text. Keep the schema
      # paths and expected fields without copying unknown keys or values.
      errors <- validate_schema_value(response$data, schema)
      unique(sub("^unexpected field: .*", "Unexpected field in the answer.", errors))
    }
  }
  list(response = response, valid = identical(response$status, "completed") && !length(errors),
    validation_errors = errors)
}

migration_report_diagnosis <- function(state) {
  result <- list(status = "unavailable", reason = NULL, explanations = list(), origin = NULL)
  if (identical(state$config$migration$report_diagnosis, "off")) {
    result$status <- "disabled"; result$reason <- "Explanatory AI diagnosis is disabled. Measured comparisons remain available."
    return(result)
  }
  targets <- Filter(function(t) identical(t$kind %||% "dataset", "dataset") &&
    !identical(t$status, "passed"), state$assessment$targets %||% list())
  if (!length(targets)) {
    result$status <- "not_needed"; result$reason <- "No unresolved dataset comparisons need explanation."
    return(result)
  }
  existing <- Filter(function(f) f$target %in% names(targets), current_report_findings(state))
  if (length(existing)) {
    result$status <- "completed"; result$origin <- "existing_source_review"
    result$reason <- paste0("Reused current source/code review evidence for ",
      length(unique(vapply(existing, `[[`, "", "target"))), " of ", length(targets),
      " unresolved targets; other causes remain unresolved. No additional model call.")
    result$explanations <- existing
    return(result)
  }
  llm <- state$reviewer_llm
  if (is.null(llm)) {
    result$status <- "not_configured"; result$reason <- "Explanatory AI diagnosis was not performed: no reviewer LLM configured."
    return(result)
  }
  budget <- state$usage_budget
  if (is.null(budget) || !usage_budget_allows_future(budget)) {
    result$status <- "budget_unavailable"; result$reason <- "Explanatory AI diagnosis was not performed: no request budget remains."
    return(result)
  }
  redact <- llm_audit_redactor(llm)
  tryCatch({
    withheld <- new.env(parent = emptyenv())
    summaries <- lapply(names(targets), function(key)
      reviewer_discrepancy_summary(targets[[key]], key, omitted = withheld))
    names(summaries) <- names(targets)
    summaries <- Filter(Negate(is.null), summaries)
    if (length(withheld$items)) result$discrepancy_summary_omitted <- withheld$items
    result$provider <- llm$provider
    result$model <- llm$model
    packet <- report_diagnosis_context(state, summaries, keys = names(targets))
    cli::cli_inform('AI report diagnosis may send bounded SAS/R code and aggregate comparison patterns to {llm$provider}, subject to budget admission; no records or raw logs. Use migration.report_diagnosis: off to disable.')
    advice <- request_report_advice(llm, budget, packet, "report-diagnosis", "report_diagnosis_v1", "report_diagnosis")
    response <- advice$response
    result$response_status <- response$status
    result$finish_reason <- redact(response$finish_reason)
    result$model <- response$resolved_model %||% result$model
    result$origin <- "report_diagnosis"
    result$context_truncated <- packet$truncated
    if (advice$valid) {
      result$status <- "completed"
      result$explanations <- Filter(function(f) f$target %in% names(targets) &&
        f$component_id %in% names(state$selected_revisions), redact(response$data$explanations))
      result$reason <- "AI explanation is advisory. Source, input and reference consistency may require programmer investigation."
    } else result$reason <- paste0("AI explanation unavailable: ", response$status,
      "; finish reason: ", result$finish_reason %||% "unknown",
      ". The response was incomplete, failed or invalid; no retry was made.")
  }, error = function(e) {
    result$reason <<- paste("AI explanation unavailable:", redact(conditionMessage(e)))
  })
  result
}
