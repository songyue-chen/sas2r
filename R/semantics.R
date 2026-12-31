.semantic_registry_env <- new.env(parent = emptyenv())

# Public adapters with a different call shape from the SAS expression function.
SEMANTIC_MANUAL_ADAPTERS <- c(functions.exist = "lib_exists")

semantic_registry_abort <- function(message) {
  cli::cli_abort(message, class = "sas2r_semantic_registry_error")
}

semantic_registry_abort_if <- function(problem, message) if (problem) semantic_registry_abort(message)

# Stop unless `x` is a mapping of distinct named fields: all of `required`, and
# nothing beyond those and `optional`.
check_semantic_fields <- function(x, label, required, optional = character()) {
  semantic_registry_abort_if(!is_named_list(x), sprintf("%s must be a named mapping.", label))
  semantic_registry_abort_if(anyDuplicated(names(x)), sprintf("%s has a duplicate field.", label))
  missing <- setdiff(required, names(x))
  semantic_registry_abort_if(length(missing),
    sprintf("%s is missing field(s): %s.", label, paste(missing, collapse = ", ")))
  unknown <- setdiff(names(x), c(required, optional))
  semantic_registry_abort_if(length(unknown),
    sprintf("%s has unknown field(s): %s.", label, paste(unknown, collapse = ", ")))
}

semantic_registry_scalar <- function(x) {
  is_scalar_character(x, TRUE) && nzchar(trimws(x))
}

semantic_registry_date <- function(x) {
  if (!semantic_registry_scalar(x) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) {
    return(FALSE)
  }
  parsed <- suppressWarnings(tryCatch(as.Date(x), error = function(e) NA))
  length(parsed) == 1L && !is.na(parsed) && identical(format(parsed), x)
}

semantic_executable_rule_ids <- function() {
  if (!is.null(.semantic_registry_env$executable_ids)) {
    return(.semantic_registry_env$executable_ids)
  }
  dir <- system.file("rulebook", package = "sas2r")
  rules <- function(name) yaml::read_yaml(file.path(dir, paste0(name, ".yml")), eval.expr = FALSE)
  functions <- rules("functions")
  operators <- rules("operators")
  procs <- rules("procs")
  proc_names <- names(Filter(
    function(entry) entry$status %in% c("supported", "partial"),
    procs
  ))
  ids <- c(
    # EXIST is available through the two-argument registry adapter, not a
    # one-for-one DATA-step function mapping in functions.yml.
    names(SEMANTIC_MANUAL_ADAPTERS),
    paste0("functions.", names(functions)),
    paste0("operators.", names(operators)),
    paste0("procs.", proc_names)
  )
  .semantic_registry_env$executable_ids <- ids
  ids
}

validate_semantic_source <- function(source, owner, index) {
  label <- sprintf("%s source %d", owner, index)
  check_semantic_fields(source, label, c("url", "accessed"), "version")
  semantic_registry_abort_if(!semantic_registry_scalar(source$url) ||
      !grepl("^https://[^[:space:]]+$", source$url),
    sprintf("%s url must be a non-empty HTTPS URL.", label))
  semantic_registry_abort_if(!semantic_registry_date(source$accessed),
    sprintf(
      "%s accessed must be a valid YYYY-MM-DD date.", label
    ))
  semantic_registry_abort_if(!is.null(source$version) && !semantic_registry_scalar(source$version),
    sprintf("%s version must be a non-empty string.", label))
  invisible(source)
}

validate_semantic_entry <- function(entry, id) {
  check_semantic_fields(entry, paste("Semantic entry", id), c(
    "classification", "sas_default", "r_default", "strategy",
    "implementation_status", "risk", "scope", "sources", "edge_cases"
  ))

  enums <- list(
    classification = c("equivalent", "adapter_required", "known_divergence", "unsupported"),
    implementation_status = c("verified", "implemented_unverified", "deferred"),
    risk = c("low", "medium", "high")
  )
  for (field in names(enums)) {
    semantic_registry_abort_if(!semantic_registry_scalar(entry[[field]]) ||
        !entry[[field]] %in% enums[[field]],
      sprintf(
        "Semantic entry %s has invalid %s.", id, field
      ))
  }
  semantic_registry_abort_if(identical(entry$implementation_status, "verified"),
    sprintf(
      paste0(
        "Semantic entry %s cannot be verified in schema version 1 ",
        "without machine-checkable fixture provenance."
      ),
      id
    ))
  for (field in c("sas_default", "r_default", "strategy", "scope")) {
    semantic_registry_abort_if(!semantic_registry_scalar(entry[[field]]),
      sprintf(
        "Semantic entry %s field %s must be a non-empty string.", id, field
      ))
  }
  semantic_registry_abort_if(!is.list(entry$sources) || length(entry$sources) == 0L,
    sprintf(
      "Semantic entry %s sources must be a non-empty list.", id
    ))
  for (index in seq_along(entry$sources)) {
    validate_semantic_source(entry$sources[[index]], id, index)
  }
  semantic_registry_abort_if(!is.character(entry$edge_cases) || length(entry$edge_cases) == 0L ||
      anyNA(entry$edge_cases) || any(!nzchar(entry$edge_cases)) ||
      any(!grepl("^[a-z][a-z0-9_]*$", entry$edge_cases)) ||
      anyDuplicated(entry$edge_cases),
    sprintf(
      "Semantic entry %s edge_cases must be unique non-empty identifiers.", id
    ))
  semantic_registry_abort_if(identical(entry$classification, "unsupported") &&
      !identical(entry$implementation_status, "deferred"),
    sprintf(
      "Unsupported semantic entry %s must be deferred.", id
    ))
  invisible(entry)
}

validate_semantic_registry <- function(registry, enforce_surface = TRUE) {
  check_semantic_fields(registry, "Semantic registry", c("schema_version", "rules", "known_domains"))
  semantic_registry_abort_if(!is.integer(registry$schema_version) ||
      !identical(registry$schema_version, 1L),
    "Semantic registry schema_version must be integer 1.")
  for (field in c("rules", "known_domains")) {
    entries <- registry[[field]]
    semantic_registry_abort_if(!is_named_list(entries) || length(entries) == 0L || anyDuplicated(names(entries)),
      sprintf(
        "Semantic registry %s must be a non-empty uniquely named mapping.", field
      ))
  }
  rule_ids <- names(registry$rules)
  valid_rule_ids <- vapply(rule_ids, function(id) {
    if (!identical(id, tolower(id))) return(FALSE)
    name <- sub("^(functions|operators|procs)\\.", "", id)
    name != id && (grepl("^[a-z][a-z0-9_]*$", name) ||
      startsWith(id, "operators.") && name %in% c("=", "^=", "~=", "||", "**"))
  }, logical(1))
  semantic_registry_abort_if(!all(valid_rule_ids),
    sprintf(
      "Semantic registry has invalid rule id(s): %s.",
      paste(rule_ids[!valid_rule_ids], collapse = ", ")
    ))
  if (isTRUE(enforce_surface)) {
    absent <- setdiff(rule_ids, semantic_executable_rule_ids())
    semantic_registry_abort_if(length(absent),
      sprintf(
        "Semantic rule id(s) absent from executable surface: %s.",
        paste(absent, collapse = ", ")
      ))
  }
  domain_ids <- names(registry$known_domains)
  semantic_registry_abort_if(any(!grepl("^[a-z][a-z0-9_]*$", domain_ids)),
    sprintf(
      "Semantic registry has invalid known domain id(s): %s.",
      paste(domain_ids[!grepl("^[a-z][a-z0-9_]*$", domain_ids)], collapse = ", ")
    ))
  for (id in rule_ids) validate_semantic_entry(registry$rules[[id]], id)
  for (id in domain_ids) {
    validate_semantic_entry(registry$known_domains[[id]], paste0("known_domains.", id))
    semantic_registry_abort_if(!identical(registry$known_domains[[id]]$implementation_status, "deferred"),
      sprintf(
        "Known domain %s must have implementation_status deferred.", id
      ))
  }
  registry
}

load_semantic_registry <- function(path = NULL) {
  use_cache <- is.null(path)
  if (use_cache && !is.null(.semantic_registry_env$registry)) {
    return(.semantic_registry_env$registry)
  }
  if (is.null(path)) {
    path <- file.path(system.file("rulebook", package = "sas2r"), "semantics.yml")
  }
  semantic_registry_abort_if(!semantic_registry_scalar(path) || !file.exists(path),
    sprintf(
      "Semantic registry file does not exist: %s.", paste(path, collapse = ", ")
    ))
  registry <- tryCatch(
    yaml::read_yaml(path, eval.expr = FALSE),
    error = function(e) semantic_registry_abort(sprintf(
      "Cannot parse semantic registry: %s", conditionMessage(e)
    ))
  )
  registry <- validate_semantic_registry(registry)
  if (use_cache) .semantic_registry_env$registry <- registry
  registry
}

semantic_rule <- function(id, registry = load_semantic_registry()) {
  semantic_registry_abort_if(!semantic_registry_scalar(id),
    "Semantic rule id must be a non-empty string.")
  if (startsWith(id, "known_domains.")) {
    return(registry$known_domains[[sub("^known_domains\\.", "", id)]])
  }
  registry$rules[[id]]
}

semantic_data_step_expressions <- function(project) {
  ids <- unique(project$statements$unit_id[
    project$statements$unit_type == "data_step"
  ])
  expressions <- character()
  for (id in ids[!is.na(ids)]) {
    unit <- project$statements[project$statements$unit_id == id, ]
    ir <- or_null(parse_data_step(unit))
    if (is.null(ir) || !length(ir$steps)) next
    for (step in ir$steps) {
      for (field in intersect(c("cond", "expr"), names(step))) {
        value <- step[[field]]
        if (semantic_registry_scalar(value)) expressions <- c(expressions, value)
      }
    }
  }
  expressions
}

semantic_expression_rules <- function(expression, rulebook) {
  tokens <- tryCatch(tokenize_expr(expression), error = function(e) character())
  if (!length(tokens)) return(character())
  lower <- tolower(tokens)
  function_indices <- which(
    lower %in% names(rulebook$functions) &
      c(lower[-1L], "") == "("
  )
  function_hits <- unique(lower[function_indices])

  is_operand_end <- function(token) {
    grepl("^[a-z_][a-z0-9_]*$", token) ||
      grepl("^[0-9.]", token) ||
      grepl("^['\"]", token) || identical(token, ")")
  }
  is_operand_start <- function(token) {
    is_operand_end(token) || identical(token, "(")
  }
  operator_hits <- character()
  symbolic <- c("=", "^=", "~=", "||")
  binary_words <- c("eq", "ne", "lt", "gt", "le", "ge", "and", "or", "in")
  for (index in seq_along(lower)) {
    token <- lower[index]
    if (!token %in% names(rulebook$operators)) next
    if (token %in% symbolic) {
      operator_hits <- c(operator_hits, token)
      next
    }
    previous <- if (index > 1L) lower[index - 1L] else ""
    following <- if (index < length(lower)) lower[index + 1L] else ""
    binary_position <- is_operand_end(previous) && is_operand_start(following)
    if (identical(token, "in") && identical(previous, "not")) {
      binary_position <- index > 2L && is_operand_end(lower[index - 2L]) &&
        is_operand_start(following)
    }
    composite_not_in <- identical(token, "not") &&
      is_operand_end(previous) && identical(following, "in") &&
      index + 2L <= length(lower) && is_operand_start(lower[index + 2L])
    unary_not <- identical(token, "not") && !identical(following, "in") &&
      (index == 1L || previous %in% c("(", ",", names(rulebook$operators))) &&
      is_operand_start(following)
    if (token %in% binary_words && binary_position) {
      operator_hits <- c(operator_hits, token)
    } else if (composite_not_in || unary_not) {
      operator_hits <- c(operator_hits, token)
    }
  }
  unique(c(
    paste0("functions.", function_hits),
    paste0("operators.", operator_hits)
  ))
}

semantic_exercised_rules <- function(project, procs, rulebook = load_rulebook()) {
  expressions <- semantic_data_step_expressions(project)
  expression_ids <- unique(unlist(lapply(
    expressions,
    semantic_expression_rules,
    rulebook = rulebook
  ), use.names = FALSE))

  proc_hits <- intersect(unique(tolower(procs)), names(rulebook$procs))
  ids <- unique(c(
    expression_ids,
    paste0("procs.", proc_hits)
  ))
  ids[ids %in% names(rulebook$semantics$rules)]
}
