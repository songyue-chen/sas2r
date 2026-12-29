SKILL_NAME_PATTERN <- "^[a-z0-9]+(?:-[a-z0-9]+)*$"
SKILL_ALLOWED_AGENTS <- c("translator", "reviewer", "fixer")
SKILL_ALLOWED_TRIGGER_KEYS <- c(
  "semantic_rules", "procs", "unit_types", "flags",
  "comparison_reasons", "macros", "functions"
)

skill_abort <- function(message) {
  cli::cli_abort(message, class = "sas2r_skill_schema_error")
}

skill_abort_if <- function(problem, message) if (problem) skill_abort(message)

SKILL_RECORD_FIELDS <- c(
  "skill_id", "folder_name", "version", "description", "body",
  "content_hash", "agents", "priority", "triggers", "tools"
)

# Stop when a mapping holds a key outside `allowed` or lacks one of them.
check_skill_keys <- function(found, allowed, where) {
  for (check in list(list("unknown", setdiff(found, allowed)),
                     list("missing", setdiff(allowed, found)))) {
    skill_abort_if(length(check[[2L]]) > 0L,
      sprintf("%s %s key(s): %s", check[[1L]], where, paste(check[[2L]], collapse = ", ")))
  }
}

# Stop unless `values` are distinct non-empty strings, each one in `allowed`.
check_skill_strings <- function(values, label, allowed = values) {
  skill_abort_if(!is.character(values) || length(values) == 0L || anyNA(values) || any(!nzchar(values)),
    sprintf("%s must be a non-empty character vector", label))
  skill_abort_if(anyDuplicated(values), sprintf("%s cannot contain duplicates", label))
  unknown <- setdiff(values, allowed)
  skill_abort_if(length(unknown) > 0L,
    sprintf("%s names nothing known: %s", label, paste(unknown, collapse = ", ")))
}

valid_semantic_rule_ids <- function() {
  # Both lists ship with the package. One that cannot load is an error here:
  # an empty list would report every skill trigger as nonexistent instead.
  registry <- load_semantic_registry()
  rules <- names(registry$rules %||% list())
  domains <- paste0("known_domains.", names(registry$known_domains %||% list()))
  unique(c(rules, domains, semantic_executable_rule_ids()))
}

check_duplicate_yaml_keys <- function(lines) {
  stack <- list(list(indent = -1L, key = "", seen = character()))
  for (line in lines) {
    clean <- sub("#.*$", "", line)
    if (!nzchar(trimws(clean))) next
    if (grepl("^[ ]*([a-zA-Z0-9_-]+):", clean)) {
      indent <- nchar(sub("^( *).*", "\\1", clean))
      key_name <- sub("^[ ]*([a-zA-Z0-9_-]+):.*", "\\1", clean)
      while (length(stack) > 1L && stack[[length(stack)]]$indent >= indent) {
        stack <- stack[-length(stack)]
      }
      parent_idx <- length(stack)
      skill_abort_if(key_name %in% stack[[parent_idx]]$seen,
        sprintf("duplicate key in frontmatter: '%s'", key_name))
      stack[[parent_idx]]$seen <- c(stack[[parent_idx]]$seen, key_name)
      stack <- c(stack, list(list(indent = indent, key = key_name, seen = character())))
    }
  }
}

read_agent_skill <- function(folder_path) {
  skill_abort_if(!is_scalar_character(folder_path) || !dir.exists(folder_path),
    "skill folder path does not exist")
  folder_name <- basename(folder_path)
  skill_abort_if(!grepl(SKILL_NAME_PATTERN, folder_name),
    sprintf("invalid skill folder name '%s'", folder_name))
  skill_file <- file.path(folder_path, "SKILL.md")
  skill_abort_if(!file.exists(skill_file) || dir.exists(skill_file),
    sprintf("SKILL.md missing in folder '%s'", folder_name))
  content_hash <- as.character(cli::hash_file_sha256(skill_file))

  lines <- readLines(skill_file, warn = FALSE, encoding = "UTF-8")
  skill_abort_if(length(lines) < 2L || lines[1] != "---", "SKILL.md must start with '---'")
  delims <- which(lines == "---")
  skill_abort_if(length(delims) < 2L || delims[1] != 1L,
    "SKILL.md must have opening and closing '---' frontmatter delimiters")
  end_yaml <- delims[2]
  yaml_lines <- if (end_yaml > 2L) lines[2:(end_yaml - 1)] else character(0)
  body_lines <- if (end_yaml < length(lines)) lines[(end_yaml + 1):length(lines)] else character(0)
  body <- paste(body_lines, collapse = "\n")
  yaml_text <- paste(yaml_lines, collapse = "\n")

  check_duplicate_yaml_keys(yaml_lines)

  parsed <- tryCatch(
    yaml::yaml.load(yaml_text, eval.expr = FALSE),
    error = function(e) skill_abort(sprintf("failed to parse YAML frontmatter: %s", conditionMessage(e)))
  )
  skill_abort_if(!is.list(parsed), "frontmatter must be a YAML mapping")

  check_skill_keys(names(parsed), c("name", "description", "metadata"), "top-level frontmatter")
  skill_abort_if(!is.list(parsed$metadata) || !is.list(parsed$metadata$sas2r),
    "metadata must contain a sas2r mapping")
  meta <- parsed$metadata$sas2r
  check_skill_keys(names(meta), c("version", "agents", "priority", "triggers", "tools"), "metadata.sas2r")

  strings <- function(value) if (is.list(value)) unlist(value) else value
  record <- structure(
    list(
      skill_id = parsed$name,
      folder_name = folder_name,
      version = meta$version,
      description = parsed$description,
      body = body,
      content_hash = content_hash,
      agents = strings(meta$agents),
      priority = meta$priority,
      triggers = if (is.list(meta$triggers)) lapply(meta$triggers, strings) else meta$triggers,
      tools = strings(meta$tools)
    ),
    class = c("sas2r_agent_skill", "list")
  )
  validate_agent_skill(record)
  record$version <- as.integer(record$version)
  record$priority <- as.integer(record$priority)
  record
}

validate_agent_skill <- function(skill) {
  skill_abort_if(!is.list(skill), "skill must be a list record")
  missing <- setdiff(SKILL_RECORD_FIELDS, names(skill))
  skill_abort_if(length(missing) > 0L,
    sprintf("skill record missing field(s): %s", paste(missing, collapse = ", ")))
  skill_abort_if(!is_scalar_character(skill$skill_id) || !grepl(SKILL_NAME_PATTERN, skill$skill_id),
    "invalid skill_id")
  skill_abort_if(!identical(skill$skill_id, skill$folder_name),
    sprintf("skill_id '%s' does not match its folder name", skill$skill_id))
  skill_abort_if(!is_positive_integer(skill$version) || as.numeric(skill$version) > .Machine$integer.max,
    "skill version must be a positive integer")
  skill_abort_if(!is_scalar_character(skill$description) || !nzchar(trimws(skill$description)),
    "skill description must be a non-empty string")
  skill_abort_if(!is_scalar_character(skill$body, allow_empty = TRUE),
    "skill body must be a character string")
  skill_abort_if(!is_scalar_character(skill$content_hash) || !grepl("^[a-f0-9]{64}$", skill$content_hash),
    "skill content_hash must be a 64-character lowercase hex sha256 digest")
  priority <- skill$priority
  skill_abort_if(!is.numeric(priority) || length(priority) != 1L || !is.finite(priority) ||
                   priority < 0 || priority > .Machine$integer.max || priority != floor(priority),
    "skill priority must be a non-negative integer")
  check_skill_strings(skill$agents, "skill agents", SKILL_ALLOWED_AGENTS)
  check_skill_strings(skill$tools, "skill tools", names(TOOL_ARGUMENT_SCHEMAS))
  skill_abort_if(!is_named_list(skill$triggers) || length(skill$triggers) == 0L,
    "skill triggers must be a non-empty named list")
  check_skill_strings(names(skill$triggers), "skill trigger keys", SKILL_ALLOWED_TRIGGER_KEYS)
  for (key in names(skill$triggers)) {
    check_skill_strings(skill$triggers[[key]], paste0("triggers.", key),
      if (key == "semantic_rules") valid_semantic_rule_ids() else skill$triggers[[key]])
  }
  invisible(TRUE)
}

load_agent_skills <- function(root) {
  abort_if(!is_scalar_character(root) || !dir.exists(root),
    "package skill root is unavailable", "sas2r_skill_schema_error")
  folders <- sort(list.dirs(root, recursive = FALSE, full.names = TRUE),
                  method = "radix")
  records <- lapply(folders, read_agent_skill)
  names(records) <- vapply(records, `[[`, character(1), "skill_id")
  abort_if(anyDuplicated(names(records)),
    "package skill names must be unique", "sas2r_skill_schema_error")
  records
}

agent_skill_catalog <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      root <- system.file("skills", package = "sas2r")
      if (!nzchar(root) || !dir.exists(root)) {
        dev_inst <- file.path(getwd(), "inst", "skills")
        if (dir.exists(dev_inst)) root <- dev_inst
      }
      cached <<- if (nzchar(root) && dir.exists(root)) load_agent_skills(root) else list()
    }
    cached
  }
})

get_context_trigger_values <- function(context, key) {
  val <- switch(key,
    semantic_rules = context$semantic_rules %||% context$semantic_rule,
    procs = context$procs %||% context$proc %||% context$proc_name,
    unit_types = context$unit_types %||% context$unit_type,
    flags = context$flags %||% context$flag,
    comparison_reasons = context$comparison_reasons %||% context$comparison_reason %||% context$reasons,
    macros = context$macros %||% context$macro %||% context$macro_name,
    functions = context$functions %||% context[["function"]] %||% context$func,
    context[[key]]
  )
  if (is.null(val)) return(character(0))
  if (is.list(val)) val <- unlist(val)
  val <- as.character(val)
  val <- val[!is.na(val) & nzchar(trimws(val))]
  unique(tolower(trimws(val)))
}

score_skill_triggers <- function(skill, context) {
  if (!is.list(skill$triggers) || !length(skill$triggers)) {
    return(list(score = 0L, matches = character(0)))
  }
  matches <- character(0)
  for (key in names(skill$triggers)) {
    trig_vals <- skill$triggers[[key]]
    if (is.list(trig_vals)) trig_vals <- unlist(trig_vals)
    trig_vals <- unique(tolower(trimws(as.character(trig_vals))))
    ctx_vals <- get_context_trigger_values(context, key)
    hits <- intersect(trig_vals, ctx_vals)
    if (length(hits) > 0L) {
      matches <- c(matches, hits)
    }
  }
  matches <- unique(matches)
  list(score = as.integer(length(matches)), matches = matches)
}

route_agent_skills <- function(context, catalog = agent_skill_catalog()) {
  eligible <- Filter(function(skill) {
    if (is.null(context$agent)) return(TRUE)
    context$agent %in% skill$agents
  }, catalog)
  if (!length(eligible)) return(list())
  scored <- lapply(eligible, function(skill) score_skill_triggers(skill, context))
  keep <- vapply(scored, function(x) x$score > 0L, logical(1))
  selected <- eligible[keep]
  selected_scores <- scored[keep]
  if (!length(selected)) return(list())
  ord <- order(
    -vapply(selected, `[[`, integer(1), "priority"),
    -vapply(selected_scores, `[[`, integer(1), "score"),
    names(selected), method = "radix"
  )
  unname(Map(function(skill, score) {
    list(skill_id = skill$skill_id, version = skill$version,
         content_hash = skill$content_hash,
         activation_reason = paste(score$matches, collapse = ","),
         body = skill$body)
  }, selected[ord], selected_scores[ord]))
}

render_agent_skills <- function(records) {
  if (!length(records)) return("No routed package skills.")
  paste(vapply(records, function(x) paste0(
    "## Skill: ", x$skill_id, " v", x$version, "\n",
    "Activation: ", x$activation_reason, "\n\n", x$body
  ), character(1)), collapse = "\n\n")
}

search_registered_skills <- function(query, catalog = agent_skill_catalog()) {
  if (!is_scalar_character(query, TRUE)) {
    return(list())
  }
  q <- trimws(tolower(query))
  if (!nzchar(q)) return(list())
  terms <- unlist(strsplit(q, "\\s+"))
  terms <- terms[nzchar(terms)]
  if (!length(terms)) return(list())

  matches <- list()
  scores <- integer()
  priorities <- integer()
  names_vec <- character()

  for (skill in catalog) {
    id_lower <- tolower(skill$skill_id)
    desc_lower <- tolower(skill$description)
    trig_lower <- tolower(paste(
      paste(names(skill$triggers), collapse = " "),
      paste(unlist(skill$triggers), collapse = " ")
    ))
    target_text <- paste(id_lower, desc_lower, trig_lower)

    term_hits <- vapply(terms, function(t) grepl(t, target_text, fixed = TRUE), logical(1))
    if (all(term_hits)) {
      score <- 0L
      if (grepl(q, id_lower, fixed = TRUE)) score <- score + 100L
      if (grepl(q, desc_lower, fixed = TRUE)) score <- score + 50L
      for (t in terms) {
        if (grepl(t, id_lower, fixed = TRUE)) score <- score + 20L
        if (grepl(t, desc_lower, fixed = TRUE)) score <- score + 10L
        if (grepl(t, trig_lower, fixed = TRUE)) score <- score + 1L
      }
      matches[[length(matches) + 1L]] <- list(
        name = skill$skill_id,
        description = skill$description
      )
      scores <- c(scores, score)
      priorities <- c(priorities, as.integer(skill$priority %||% 0L))
      names_vec <- c(names_vec, skill$skill_id)
    }
  }
  if (!length(matches)) return(list())
  ord <- order(-scores, -priorities, names_vec, method = "radix")
  matches <- matches[ord]
  if (length(matches) > 10L) {
    matches <- matches[1:10]
  }
  matches
}

read_registered_skill <- function(name, catalog = agent_skill_catalog()) {
  abort_if(!is_scalar_character(name),
    "skill name must be a non-empty string", "sas2r_skill_not_registered")
  # Path-shaped input is rejected on its own terms, with its own condition
  # subclass, so the traversal guard stays observable and cannot be mistaken
  # for -- or silently replaced by -- the ordinary not-in-catalogue branch.
  # The subclass keeps `sas2r_skill_not_registered` so existing handlers hold.
  abort_if(grepl("[/\\\\]", name) || grepl("..", name, fixed = TRUE),
    "skill {.val {name}} looks like a path; only catalogue skill names are accepted",
    c("sas2r_skill_path_rejected", "sas2r_skill_not_registered"))
  abort_if(!name %in% names(catalog),
    "skill {.val {name}} is not registered in the package catalogue", "sas2r_skill_not_registered")
  skill <- catalog[[name]]
  list(
    name = skill$skill_id,
    skill_id = skill$skill_id,
    version = skill$version,
    content_hash = skill$content_hash,
    description = skill$description,
    body = skill$body
  )
}

#' Compute deterministic skill hash for routed skills
#'
#' @param skills List of routed skill records or character vector.
#' @return 64-character hex SHA-256 string.
#' @noRd
worker_skill_hash <- function(skills = list()) {
  if (length(skills) == 0L) {
    return(migration_hash(list()))
  }
  norm_skills <- lapply(skills, function(s) {
    if (is.list(s)) {
      list(
        skill_id = s$skill_id %||% s$name %||% "",
        version = s$version %||% 1L,
        content_hash = s$content_hash %||% "",
        body = s$body %||% ""
      )
    } else {
      list(skill_id = as.character(s))
    }
  })
  ord <- order(vapply(norm_skills, `[[`, character(1), "skill_id"), method = "radix")
  migration_hash(norm_skills[ord])
}



#' Skill-trigger flags derived from a unit's SAS source
#'
#' The routing context's `flags` vocabulary (`by_group`, `order_dependent`)
#' used to be populated nowhere, so the ordering skills never routed for the
#' RETAIN / FIRST. / LAST. components that are the agent's commonest workload.
#' Deriving the flags from the source itself works at every call site that has
#' the unit's SAS, with no manifest threading.
#'
#' @param sas_text The unit's SAS source text.
#' @return A character vector drawn from the skill-trigger flag vocabulary.
#' @noRd
skill_flags_from_sas <- function(sas_text) {
  x <- tolower(paste(as.character(sas_text %||% ""), collapse = "\n"))
  flags <- character()
  if (grepl("\\b(first|last)\\.", x)) flags <- c(flags, "by_group", "order_dependent")
  if (grepl("\\bretain\\b", x)) flags <- c(flags, "order_dependent")
  if (grepl("%|\\b(symputx?|symget)\\s*\\(", x)) flags <- c(flags, "macro_execution")
  if (grepl("\\bproc\\s+sort\\b", x)) flags <- c(flags, "order_dependent")
  if (grepl("\\b(define\\s+statgraph|proc\\s+(sgrender|sgplot|sgpanel|sgscatter|gplot|gchart|boxplot)|ods\\s+graphics)\\b", x)) {
    flags <- c(flags, "native_graphics")
  }
  if (grepl("\\b(boxplot|boxplotparm|vbox|hbox|pctldef|qntldef|percentile)\\b|\\bproc\\s+(means|summary|univariate)\\b|\\bround\\s*\\(", x)) {
    flags <- c(flags, "statistical_defaults")
  }
  # A FORMAT or ATTRIB statement, a format= option, a date literal, or one of
  # the functions that make or measure dates. PROC FORMAT defines value
  # formats and is not this.
  if (grepl("(^|;)\\s*(format|attrib)\\b|\\bformat\\s*=|'[0-9]{1,2}[a-z]{3}[0-9]{2,4}'d\\b|\\b(mdy|today|datepart|intck|intnx)\\s*\\(", x, perl = TRUE)) {
    flags <- c(flags, "sas_formats")
  }
  unique(flags)
}

#' Statements belonging to one component, by source file identity
#'
#' The reviewer and fixer receive a component id and the project; this is the
#' shared route from that pair to the unit statements their tools need.
#'
#' @param project A `sas2r_project`, or `NULL`.
#' @param component_id The component identifier.
#' @return A statements tibble, or `NULL` when it cannot be derived.
#' @noRd
component_statements <- function(project, component_id) {
  if (is.null(project) || !is.data.frame(project$statements) || !nrow(project$statements)) {
    return(NULL)
  }
  stmts <- project$statements
  if (!is.null(project$graph$nodes)) {
    nodes <- project$graph$nodes
    selected <- nodes[nodes$component_id == component_id & nodes$type %in% c("source_unit", "setup", "macro"), , drop = FALSE]
    hit <- stmts$unit_id %in% selected$original_index
  } else {
    base <- basename(as.character(stmts$file))
    hit <- base == paste0(component_id, ".sas") | tools::file_path_sans_ext(base) == component_id
  }
  rows <- stmts[!is.na(hit) & hit, , drop = FALSE]
  if (nrow(rows)) rows
}

# Reuse offline binding decisions, including configured fallbacks, rather than
# asking an agent to reinterpret a source path using a different working folder.
render_component_libraries <- function(project, component_id) {
  if (is.null(project$libref_registry)) return("(no library binding context)")
  bindings <- component_library_bindings(project, component_id)
  assignments <- bindings[bindings$kind == "statement" & bindings$status == "bound" &
    bindings$libref != "work", , drop = FALSE]
  paste(c(
    paste0("Execution root for relative SAS paths: ", project$libref_registry$project_root),
    "Offline library bindings (use the selected path; retain the recorded reason for configured fallbacks):",
    vapply(seq_len(nrow(bindings)), function(i) {
      b <- bindings[i, , drop = FALSE]
      paste0(b$libref, " at line ", b$use_line, ": source=", b$source_path_expression,
             "; status=", b$status, "; selected_path=", b$selected_path,
             "; origin=", b$selection_origin, "; reason=", b$fallback_reason)
    }, character(1)),
    "Resolved LIBNAME operations (reuse these paths, not unavailable source literals):",
    unique(unlist(lapply(seq_len(nrow(assignments)), function(i)
      emit_libref_statement(assignments[i, , drop = FALSE], project$config$libraries)), use.names = FALSE)),
    "Do not replace an established binding with a guessed relative path. Explicit later reassignments still apply.",
    render_dependency_resources(project, component_id)
  ), collapse = "\n")
}
