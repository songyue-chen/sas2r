# Generated R does not need provider credentials. It is still executable local
# code, not an OS sandbox; private input access must be constrained externally.
execution_process_env <- function(startup_file) {
  env <- callr::rcmd_safe_env()
  names <- unique(unlist(lapply(llm_provider_ids(), function(id) llm_provider_spec(id)$credential_envs)))
  current <- Sys.getenv()
  secrets <- llm_registered_secret_values()
  names <- unique(c(names, names(current)[current %in% secrets & nzchar(current)]))
  env[names] <- NA_character_
  env[c("R_ENVIRON_USER", "R_PROFILE_USER")] <- startup_file
  # Saved messages and logs are read as text and matched by pattern: a parent
  # session that advertises colors must not make the child style them.
  env[c("NO_COLOR", "R_CLI_NUM_COLORS")] <- "1"
  env
}

#' Migration program smoke execution and diagnostics
#'
#' Implements dependency-aware program smoke planning, isolated callr subprocess
#' execution, log/hash capture, and bounded agent diagnostics.

#' @noRd
# The revision record, rather than the caller's choice of field, owns code.
revision_code <- function(entry) {
  if (is.character(entry)) return(paste(entry, collapse = "\n"))
  if (!is.list(entry)) return("")
  code <- entry$assembled_r %||% entry$r_code %||% entry$code
  if (is.null(code) && !is.null(entry$r_path) && file.exists(entry$r_path)) {
    code <- readLines(entry$r_path, warn = FALSE)
  }
  paste(code %||% "", collapse = "\n")
}

# Use the same executable body for target classification and caller lookup.
smoke_program_expressions <- function(code) {
  exprs <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) expression())
  # The emitted startup block is already performed by the smoke runtime.
  # Skip only that exact block; arbitrary caller setup still needs its context.
  boot <- parse(text = module_bootstrap(), keep.source = FALSE)
  if (length(exprs) && identical(exprs[[1L]], boot[[1L]])) exprs <- exprs[-1L]
  exprs
}

# Only a direct, top-level call with literal arguments is independent of its
# caller's scope and control flow. Everything else runs with the real caller;
# do not pull a line out of a function/loop or invent argument values.
standalone_smoke_call <- function(code, name) {
  exprs <- smoke_program_expressions(code)
  literal <- function(e) {
    is.atomic(e) || is.null(e) ||
      (is.call(e) && as.character(e[[1L]])[1L] %in% c("+", "-") &&
         length(e) == 2L && is.numeric(e[[2L]]))
  }
  # Earlier caller statements may create datasets, set options, or bind names
  # used indirectly by the macro, even when its explicit arguments are literal.
  for (e in utils::head(exprs, 1L)) {
    if (is.call(e) && as.character(e[[1L]])[1L] %in% c("<-", "=")) e <- e[[3L]]
    if (!is.call(e) || !identical(e[[1L]], as.name(name))) next
    args <- as.list(e)[-1L]
    safe <- vapply(seq_along(args), function(i) {
      !identical(args[[i]], quote(expr = )) && literal(args[[i]])
    }, logical(1))
    if (all(safe)) return(paste(deparse(e, width.cutoff = 500L), collapse = "\n"))
  }
  NULL
}

#' Build a program smoke execution plan
#'
#' Resolves upstream dependency prefix and identifies real call sites to smoke-test
#' a generated program component without inventing synthetic arguments.
#' Returns exact deferred reasons when execution is not possible.
#'
#' @param graph A dependency graph from `build_dependency_graph()`.
#' @param component_id Component identifier to test.
#' @param selected_revisions Named list of generated R code or revision records.
#' @param execute Logical indicating if execution is globally enabled (default TRUE).
#' @return A named list representing the smoke plan.
#' @noRd
build_program_smoke_plan <- function(
  graph,
  component_id,
  selected_revisions,
  execute = TRUE
) {
  abort_if(!is.character(component_id) || length(component_id) != 1L || !nzchar(component_id),
    "{.arg component_id} must be a non-empty string", "sas2r_invalid_argument")

  if (!isTRUE(execute)) {
    return(list(
      status = "deferred",
      reason = "execute_disabled",
      component_id = component_id
    ))
  }

  nodes <- if (is.list(graph) && !is.null(graph$nodes)) graph$nodes else tibble::tibble()
  edges <- if (is.list(graph) && !is.null(graph$edges)) graph$edges else tibble::tibble()

  # Check for dynamic or unresolved dependencies
  if (nrow(edges) > 0L && nrow(nodes) > 0L) {
    comp_node_ids <- nodes$node_id[nodes$component_id == component_id]
    comp_edges <- edges[edges$to %in% comp_node_ids, ]
    if (nrow(comp_edges) > 0L) {
      has_dynamic <- any(comp_edges$resolution %in% c("dynamic", "unresolved") |
                         comp_edges$from %in% nodes$node_id[nodes$type == "unresolved_dependency"])
      if (has_dynamic) {
        return(list(
          status = "deferred",
          reason = "dynamic_call_unresolved",
          component_id = component_id
        ))
      }
    }
  }

  # Check if target component exists in selected revisions
  if (!component_id %in% names(selected_revisions)) {
    return(list(
      status = "deferred",
      reason = "missing_dependency",
      component_id = component_id
    ))
  }

  # Check upstream dependency closure
  deps <- dependency_closure(graph, component_id)
  # Startup bindings come from autoexec.R in both smoke and bundle execution.
  # Selected setup translations are source context, not executable programs.
  deps <- setdiff(deps, nodes$component_id[nodes$type == "setup"])
  if (length(deps) > 0L) {
    missing_deps <- setdiff(deps, names(selected_revisions))
    if (length(missing_deps) > 0L) {
      return(list(
        status = "deferred",
        reason = "missing_dependency",
        component_id = component_id,
        missing = missing_deps
      ))
    }
  }

  target_code <- revision_code(selected_revisions[[component_id]])
  is_callable_def <- FALSE

  # Also inspect parsed code: if it only defines functions and has no top-level execution
  parsed_exprs <- smoke_program_expressions(target_code)
  if (length(parsed_exprs) > 0L) {
    all_fn_assigns <- TRUE
    for (i in seq_along(parsed_exprs)) {
      expr <- parsed_exprs[[i]]
      if (is.call(expr) && (identical(expr[[1L]], as.name("<-")) || identical(expr[[1L]], as.name("=")))) {
        rhs <- expr[[3L]]
        if (is.call(rhs) && identical(rhs[[1L]], as.name("function"))) {
          next
        }
      }
      all_fn_assigns <- FALSE
      break
    }
    if (all_fn_assigns) {
      is_callable_def <- TRUE
    }
  }

  call_site <- NULL
  waiting_on <- character()
  if (is_callable_def) {
    comp_node_ids <- nodes$node_id[nodes$component_id == component_id]
    macro_calls <- if (nrow(edges)) edges[edges$from %in% comp_node_ids &
      edges$type == "calls_macro" & edges$resolution == "resolved", , drop = FALSE] else edges
    reason <- "no_callable_path"
    if (nrow(macro_calls)) {
      reason <- "caller_context_required"
      for (j in seq_len(nrow(macro_calls))) {
        caller <- nodes$component_id[match(macro_calls$to[j], nodes$node_id)]
        if (is.na(caller) || identical(caller, component_id)) next
        if (!caller %in% names(selected_revisions)) {
          waiting_on <- c(waiting_on, caller)
          next
        }
        call_site <- standalone_smoke_call(revision_code(selected_revisions[[caller]]),
                                           macro_calls$detail[j])
        if (!is.null(call_site)) break
      }
    }
    if (is.null(call_site)) return(list(
      status = "deferred", reason = if (length(waiting_on)) "caller_not_generated" else reason,
      component_id = component_id, waiting_on = unique(waiting_on)))
  }

  included_modules <- character()
  if (!is.null(graph$execution_order)) {
    include_edges <- edges[edges$type == "includes" & edges$resolution == "resolved", ]
    included_modules <- unique(nodes$component_id[match(include_edges$from, nodes$node_id)])
    if (component_id %in% included_modules) return(list(
      status = "deferred", reason = "included_caller_context_required",
      component_id = component_id))
    included_modules <- intersect(included_modules, deps)
    deps <- setdiff(deps, included_modules)
  }
  list(
    status = "runnable",
    component_id = component_id,
    included_modules = included_modules,
    replay_program_count = if (is.null(graph$execution_order)) 1L else
      max(1L, length(intersect(c(deps, component_id), graph$execution_order))),
    dependency_prefix = deps,
    call_site = call_site,
    selected_revisions = selected_revisions
  )
}

# Every smoke execution gets fresh writable libraries. Optional raw retention
# uses the existing keep_raw_attempts policy, rather than copying all datasets.
prepare_program_smoke <- function(state, plan, attempt_dir) {
  executions <- file.path(attempt_dir, "executions")
  dir.create(executions, recursive = TRUE, showWarnings = FALSE)
  dir <- tempfile(paste0(plan$component_id, "_"), tmpdir = executions)
  dir.create(dir)
  helpers <- file.path(dir, "sas2r-helpers.R")
  file.copy(state$runtime$helpers, helpers)
  formats <- state$runtime$formats %||% file.path(dirname(state$runtime$helpers), "_sas2r_formats.R")
  if (file.exists(formats)) file.copy(formats, file.path(dir, "_sas2r_formats.R"))
  libraries <- build_attempt_library_map(state$project, dir)
  write_autoexec(state$project, dir, library_map = libraries)
  execute_ids <- c(plan$dependency_prefix, plan$component_id)
  ids <- unique(c(execute_ids, plan$included_modules))
  programs <- file.path(dir, "programs")
  dir.create(programs)
  files <- stats::setNames(file.path(programs, paste0(ids, ".R")), ids)
  for (id in plan$included_modules) {
    file <- state$graph$nodes$source_file[match(id, state$graph$nodes$component_id)]
    files[id] <- file.path(dir, canonical_include_staged_path(file, state$project$project_dir))
  }
  for (i in seq_along(ids)) {
    dir.create(dirname(files[i]), recursive = TRUE, showWarnings = FALSE)
    writeLines(revision_code(plan$selected_revisions[[ids[i]]]), files[i])
  }
  replay <- file.path(dir, "run.R")
  writeLines(c(
    "# Partial component smoke replay; not a validated final bundle.",
    "local({",
    "old <- getwd()",
    "on.exit(setwd(old), add = TRUE)",
    sprintf("setwd(%s)", encodeString(normalizePath(dir, winslash = "/"), quote = '\"')),
    'source("autoexec.R", local = environment(), chdir = TRUE)',
    vapply(files[execute_ids], function(f) sprintf("source(%s, local = environment())", encodeString(f, quote = '\"')), character(1)),
    plan$call_site %||% character(),
    "})"
  ), replay)
  plan$input_project <- state$project
  plan$input_hashes <- state$input_manifest %||% list()
  plan$input_metadata <- state$input_metadata %||% input_hash_manifest(state$project, metadata_only = TRUE)
  plan$code_hashes <- stats::setNames(lapply(files, function(f) unname(cli::hash_file_sha256(f))), ids)
  plan$replay_script <- replay
  plan$raw_output_retention <- if (isTRUE(state$keep_raw_attempts)) "keep_raw_attempts" else "prune_unselected"
  plan$record_dir <- file.path(attempt_dir, "logs")
  list(plan = plan, attempt_dir = dir, runtime = list(
    autoexec = file.path(dir, "autoexec.R"), helpers = helpers,
    output_dirs = c(vapply(libraries, function(entry) entry$write_path, character(1)),
                    libraries = file.path(dir, "libraries"), tlf = file.path(dir, "tlf"))))
}

#' Run a program smoke test in a fresh callr subprocess
#'
#' Sources resolved dependency prefix and target R component in an isolated
#' callr subprocess, capturing exit status, logs, timing, and error conditions.
#'
#' @param plan A smoke plan from `build_program_smoke_plan()`.
#' @param runtime List or path specifying registry and helpers runtime files.
#' @param attempt_dir Directory path of the attempt.
#' @param timeout Subprocess execution timeout in seconds (default 60). For
#'   ordered sessions, this allowance applies per replayed root program.
#' @return A named list representing the smoke execution result.
#' @noRd
run_program_smoke <- function(
  plan,
  runtime,
  attempt_dir,
  timeout = 60
) {
  abort_if(!is.list(plan) || is.null(plan$status),
    "{.arg plan} must be a valid smoke plan from build_program_smoke_plan()", "sas2r_invalid_argument")

  component_id <- plan$component_id %||% "unknown"

  if (identical(plan$status, "deferred")) {
    signal_program_smoke_event(
      "program_smoke_deferred",
      component_id = component_id,
      path = attempt_dir,
      reason = plan$reason
    )
    return(list(
      schema_version = MIGRATION_SCHEMA_VERSION,
      execution_id = paste0("exec_", substr(migration_hash(list(comp = component_id, time = Sys.time())), 1L, 16L)),
      component_id = component_id,
      attempt_dir = attempt_dir,
      passed = FALSE,
      deferred = TRUE,
      reason = plan$reason,
      exit_status = NA_integer_,
      elapsed_sec = 0,
      condition = NULL,
      executed_component_ids = character(),
      executed_call_ids = character(),
      stdout_path = NA_character_,
      stderr_path = NA_character_,
      input_hashes = list(),
      output_hashes = list()
    ))
  }

  per_program_timeout <- timeout
  timeout <- timeout * (plan$replay_program_count %||% 1L)

  execution_id <- paste0("exec_", substr(migration_hash(list(comp = component_id, time = Sys.time(), plan = plan)), 1L, 16L))
  attempt_id <- if (is.character(attempt_dir)) basename(attempt_dir)

  signal_program_smoke_event(
    "program_smoke_started",
    component_id = component_id,
    attempt_id = attempt_id,
    execution_id = execution_id,
    path = attempt_dir
  )

  logs_dir <- file.path(attempt_dir, "logs")
  dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)

  stdout_path <- slash_path(file.path(logs_dir, paste0("smoke_", component_id, "_", execution_id, "_stdout.log")))
  stderr_path <- slash_path(file.path(logs_dir, paste0("smoke_", component_id, "_", execution_id, "_stderr.log")))

  # Resolve runtime files: a bundle's own autoexec.R when there is one (it
  # loads the helpers and formats beside it), else the files named one by one.
  autoexec_file <- NULL
  registry_file <- NULL
  helpers_file <- NULL
  formats_file <- NULL

  if (is.list(runtime)) {
    autoexec_file <- runtime$autoexec
    registry_file <- runtime$registry
    helpers_file <- runtime$helpers
    formats_file <- runtime$formats
  } else if (is.character(runtime) && length(runtime) == 1L) {
    if (file.exists(file.path(runtime, "autoexec.R"))) {
      autoexec_file <- file.path(runtime, "autoexec.R")
    }
    if (file.exists(file.path(runtime, "sas2r-helpers.R"))) {
      helpers_file <- file.path(runtime, "sas2r-helpers.R")
    }
    if (file.exists(file.path(runtime, "_sas2r_formats.R"))) {
      formats_file <- file.path(runtime, "_sas2r_formats.R")
    }
  }

  if (is.null(helpers_file) || !file.exists(helpers_file)) {
    helpers_file <- system.file("templates", "sas2r-helpers.R", package = "sas2r")
  }

  # Build code chunks for dependencies and target
  dep_codes <- list()
  if (length(plan$dependency_prefix) > 0L) {
    for (d in plan$dependency_prefix) {
      entry <- plan$selected_revisions[[d]]
      code_str <- revision_code(entry)
      dep_codes[[d]] <- code_str
    }
  }

  target_code <- revision_code(plan$selected_revisions[[component_id]])

  call_site_str <- if (is.character(plan$call_site)) {
    plan$call_site
  } else if (is.list(plan$call_site)) {
    plan$call_site$text %||% plan$call_site$expression %||% ""
  } else {
    ""
  }

  smoke_runner_fn <- function(autoexec_file, registry_file, helpers_file, formats_file, dep_codes, target_code, call_site, component_id, population_specs, observe_population, format_condition, format_call, format_call_names) {
    # Initialize fresh environment
    execution_env <- new.env(parent = globalenv())

    if (!is.null(autoexec_file) && nzchar(autoexec_file) && file.exists(autoexec_file)) {
      sys.source(autoexec_file, envir = execution_env, chdir = TRUE)
    } else {
      if (!is.null(registry_file) && nzchar(registry_file) && file.exists(registry_file)) {
        sys.source(registry_file, envir = execution_env)
      }
      if (!is.null(helpers_file) && nzchar(helpers_file) && file.exists(helpers_file)) {
        sys.source(helpers_file, envir = execution_env)
      }
      if (!is.null(formats_file) && nzchar(formats_file) && file.exists(formats_file)) {
        sys.source(formats_file, envir = execution_env)
      }
    }

    registry_seed <- get0(".sas2r_registry", envir = execution_env, inherits = FALSE)
    executed_components <- character()
    executed_calls <- character()
    diagnostics <- new.env(parent = emptyenv())
    diagnostics$current <- component_id
    diagnostics$population_checks <- list()
    diagnostics$log_notes <- list()
    diagnostics$call_names <- character()
    execute_component <- function(id, code) {
      diagnostics$current <- id
      diagnostics$call_names <- character()
      if (!is.null(registry_seed)) assign(".sas2r_registry", registry_seed, envir = execution_env)
      # Notes sas_uninitialized() records belong to the program that is running.
      if (exists(".sas2r_log_notes", envir = execution_env, inherits = FALSE)) rm(".sas2r_log_notes", envir = execution_env)
      observer <- observe_population(population_specs[[id]], execution_env)
      on.exit({
        diagnostics$population_checks[[id]] <- observer$finish()
        observer$restore()
        diagnostics$log_notes[[id]] <- get0(".sas2r_log_notes", envir = execution_env, inherits = FALSE)
      })
      withCallingHandlers(eval(parse(text = code), envir = execution_env),
        error = function(e) {
          calls <- sys.calls()
          diagnostics$call_names <- format_call_names(calls, lapply(seq_along(calls), sys.function))
        })
      diagnostics$call_names <- character()
    }

    tryCatch({

    if (length(dep_codes) > 0L) {
      for (nm in names(dep_codes)) {
        execute_component(nm, dep_codes[[nm]])
        executed_components <- c(executed_components, nm)
      }
    }

    # Keep the observer active for callable programs through their call site.
    execute_component(component_id, paste(target_code, call_site, sep = "\n"))
    executed_components <- c(executed_components, component_id)

    if (!is.null(call_site) && nzchar(call_site)) {
      executed_calls <- c(executed_calls, "call_site_1")
    }

    list(
      success = TRUE,
      executed_components = executed_components,
      executed_calls = executed_calls,
      population_checks = diagnostics$population_checks,
      log_notes = diagnostics$log_notes
    )
    }, error = function(e) {
      message("Error: ", conditionMessage(e))
      list(
      success = FALSE, executed_components = executed_components,
      executed_calls = executed_calls, failed_component_id = diagnostics$current,
      population_checks = diagnostics$population_checks, log_notes = diagnostics$log_notes,
      # The same record a bundle failure gets, so both are classified alike.
      condition = c(format_condition(e, format_call),
                    list(call_names = diagnostics$call_names, component_id = diagnostics$current))
    )})
  }

  startup_file <- tempfile("sas2r-empty-startup-")
  file.create(startup_file)
  on.exit(unlink(startup_file), add = TRUE)
  t_start <- Sys.time()
  res <- tryCatch(
    callr::r(
      smoke_runner_fn,
      args = list(
        autoexec_file = autoexec_file,
        registry_file = registry_file,
        helpers_file = helpers_file,
        formats_file = formats_file,
        dep_codes = dep_codes,
        target_code = target_code,
        call_site = call_site_str,
        component_id = component_id,
        population_specs = plan$population_specs %||% list(),
        observe_population = observe_source_population,
        format_condition = execution_condition,
        format_call = execution_call_text,
        format_call_names = execution_call_names
      ),
      stdout = stdout_path,
      stderr = stderr_path,
      wd = attempt_dir,
      timeout = timeout,
      env = execution_process_env(startup_file), user_profile = FALSE, system_profile = FALSE
    ),
    error = function(e) e
  )
  t_end <- Sys.time()
  elapsed_sec <- as.numeric(difftime(t_end, t_start, units = "secs"))

  passed <- !inherits(res, "error") && isTRUE(res$success)
  condition <- NULL
  if (!is.null(plan$input_project) && !identical(plan$input_metadata, input_hash_manifest(plan$input_project, metadata_only = TRUE))) {
    passed <- FALSE
    res <- simpleError("Source input files changed during program execution")
  }

  if (!passed) {
    condition <- if (inherits(res, "error")) execution_condition(res) else res$condition
    if (any(grepl("timeout", condition$class, fixed = TRUE))) {
      condition$timeout_setting <- "migration.smoke_timeout"
      condition$timeout_seconds <- timeout
      condition$timeout_per_program <- per_program_timeout
      condition$message <- paste0(condition$message, "; effective smoke timeout = ", timeout,
        " seconds; migration.smoke_timeout = ", per_program_timeout,
        " seconds", if (!is.null(plan$replay_program_count) && plan$replay_program_count > 1L) " per replayed root",
        ". Increase this setting for a longer smoke check; no translation defect established.")
    }
    err_msg <- condition$message
    signal_program_smoke_event(
      "program_smoke_failed",
      component_id = component_id,
      attempt_id = attempt_id,
      execution_id = execution_id,
      path = stderr_path,
      reason = if (!is.null(condition$component_id) && !identical(condition$component_id, component_id))
        paste0("blocked by ", condition$component_id, ": ", err_msg) else err_msg
    )
  } else {
    signal_program_smoke_event(
      "program_smoke_passed",
      component_id = component_id,
      attempt_id = attempt_id,
      execution_id = execution_id,
      path = stdout_path
    )
  }

  # Include all writable libraries, not just WORK. Hashes and paths remain in
  # the permanent record even when the default retention policy prunes data.
  output_hashes <- list()
  output_files <- list()
  output_dirs <- if (is.list(runtime)) runtime$output_dirs
  output_dirs <- output_dirs %||% c(work = file.path(attempt_dir, "work"))
  for (libref in names(output_dirs)) {
    files <- list.files(output_dirs[[libref]], full.names = TRUE, recursive = TRUE)
    for (f in files[!dir.exists(files)]) {
      relative <- substring(f, nchar(output_dirs[[libref]]) + 2L)
      key <- if (identical(libref, "work")) relative else paste(libref, relative, sep = "/")
      output_hashes[[key]] <- unname(cli::hash_file_sha256(f))
      output_files[[key]] <- normalizePath(f, winslash = "/", mustWork = TRUE)
    }
  }

  result <- list(
    schema_version = MIGRATION_SCHEMA_VERSION,
    execution_id = execution_id,
    component_id = component_id,
    attempt_dir = slash_path(attempt_dir),
    passed = passed,
    deferred = FALSE,
    exit_status = if (passed) 0L else 1L,
    elapsed_sec = elapsed_sec,
    condition = condition,
    failed_component_id = condition$component_id %||% NULL,
    blocked_by = if (!is.null(condition$component_id) && !identical(condition$component_id, component_id)) condition$component_id,
    population_checks = res$population_checks %||% list(),
    log_notes = run_log_notes(res$log_notes),
    executed_component_ids = if (passed) c(names(dep_codes), component_id) else (res$executed_components %||% character()),
    executed_call_ids = if (passed && nzchar(call_site_str)) "call_site_1" else character(),
    stdout_path = stdout_path,
    stderr_path = stderr_path,
    scope = "program_smoke",
    reference_compared = FALSE,
    raw_output_retention = plan$raw_output_retention %||% "caller_managed",
    replay_script = plan$replay_script,
    input_hashes = plan$input_hashes %||% list(),
    input_metadata = plan$input_metadata %||% list(),
    code_hashes = plan$code_hashes %||% list(),
    output_files = output_files,
    output_hashes = output_hashes,
    created_at = strftime(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  record_dir <- plan$record_dir %||% logs_dir
  dir.create(record_dir, recursive = TRUE, showWarnings = FALSE)
  # Logs must survive pruning of the execution's writable directories too.
  if (!identical(record_dir, logs_dir)) {
    file.copy(c(stdout_path, stderr_path), record_dir, overwrite = TRUE)
    result$stdout_path <- file.path(record_dir, basename(stdout_path))
    result$stderr_path <- file.path(record_dir, basename(stderr_path))
  }
  result$record_path <- file.path(record_dir, paste0(execution_id, "_record.json"))
  atomic_write_json(result, result$record_path)
  result
}

#' Produce bounded diagnostics for an agent worker
#'
#' Formats execution diagnostics strictly adhering to the specified policy.
#' Every policy sends recognized technical error facts and code-verified names.
#' Arbitrary messages, log contents and dataset previews remain local.
#'
#' @param execution Smoke or bundle execution result record.
#' @param policy Evidence policy ("code_only", "bounded", or "full").
#' @return A named list representing bounded diagnostics.
#' @noRd
# Provider-bound errors are reconstructed from recognized kinds and identifiers
# already present in source/code. Arbitrary messages and logs stay local.
agent_error_facts <- function(condition, source_code = "") {
  if (!length(condition)) return(list(kind = "none", identifiers = character(),
    condition_class = character(), source_location = NA_character_, condition_message = ""))
  # Live rlang conditions have parents; persisted records retain the formatted
  # cause in their message. Match individual lines, never copy their contents.
  causes <- list(condition)
  while (inherits(condition$parent, "condition")) {
    condition <- condition$parent
    causes <- c(causes, list(condition))
  }
  raw_classes <- unique(unlist(lapply(causes, function(e) e$class %||% class(e))))
  messages <- unlist(lapply(causes, function(e) if (inherits(e, "condition"))
    conditionMessage(e) else e$message %||% ""), use.names = FALSE)
  # A saved subprocess message can carry terminal styling; match the plain text.
  messages <- cli::ansi_strip(messages)
  lines <- trimws(gsub("^[[:space:]!\u2716\u2139]+", "",
    unlist(strsplit(messages, "\n", fixed = TRUE)), perl = TRUE))
  if ("rlang_error" %in% raw_classes) lines <- sub("^[xi] ", "", lines)
  name <- "([A-Za-z_][A-Za-z0-9_.]*)"
  variable_pattern <- paste0("^", name, ": variable ", name, " is not in the data[.]?$")
  variable_errors <- Filter(length, regmatches(lines, regexec(variable_pattern, lines, perl = TRUE)))

  source_code <- paste(source_code, collapse = "\n")
  facts <- new.env(parent = emptyenv())
  facts$identifiers <- unique(tolower(regmatches(source_code,
    gregexpr("[A-Za-z_][A-Za-z0-9_.]*", source_code, perl = TRUE))[[1L]]))
  facts$calls <- character()
  facts$namespace_refs <- character()
  facts$argument_names <- character()
  walk <- function(x) {
    if (is.call(x)) {
      facts$calls <- c(facts$calls, paste(deparse(x), collapse = " "))
      if (identical(x[[1L]], as.name("::")) && length(x) == 3L &&
          (is.name(x[[2L]]) || is_scalar_character(x[[2L]])) &&
          (is.name(x[[3L]]) || is_scalar_character(x[[3L]]))) {
        facts$namespace_refs <- c(facts$namespace_refs, paste0(x[[2L]], "::", x[[3L]]))
      }
      facts$argument_names <- c(facts$argument_names, setdiff(names(x), ""))
      # Generated functions can stop without retaining a call in the stack.
      # Ground both identifiers in the same call in the selected code.
      if (length(variable_errors) && is.symbol(x[[1L]]) && is.null(facts$variable_error)) {
        for (matched in variable_errors) {
          if (!identical(as.character(x[[1L]]), matched[2L])) next
          args <- as.list(x)[-1L]
          matches_arg <- vapply(args, function(arg) {
            !identical(arg, quote(expr = )) && (is.symbol(arg) || is.character(arg)) &&
              identical(tolower(as.character(arg)), tolower(matched[3L]))
          }, logical(1))
          if (any(matches_arg)) {
            facts$variable_error <- matched[2:3]
            break
          }
        }
      }
      # Registry calls express one dataset name as two literal arguments.
      fn <- as.character(x[[1L]])
      if (utils::tail(fn, 1L) %in% c("lib_read", "lib_exists", "lib_write")) {
        args <- as.list(x)[-1L]
        if (utils::tail(fn, 1L) == "lib_write") args <- args[-1L]
        if (length(args) >= 2L && all(vapply(args[1:2], function(a)
            is.character(a) && length(a) == 1L, logical(1))))
          facts$identifiers <- unique(c(facts$identifiers, tolower(paste(args[[1L]], args[[2L]], sep = "."))))
      }
    }
    if (is.call(x) || is.expression(x)) for (i in seq_along(x)) {
      if (!identical(x[[i]], quote(expr = ))) walk(x[[i]])
    }
  }
  parsed <- tryCatch(parse(text = source_code), error = function(e) expression())
  walk(parsed)
  quote_mark <- paste0("['", intToUtf8(96), "\"]")
  patterns <- c(dataset_not_found = paste0("^Dataset not found: ", name, "$"),
    object_not_found = paste0("^object ", quote_mark, name, quote_mark, " not found$"),
    function_not_found = paste0("^could not find function ", quote_mark, name, quote_mark, "$"),
    column_not_found = paste0("^[Cc]olumn ", quote_mark, name, quote_mark, " (doesn't exist|not found)[.]?$"),
    missing_argument = paste0("^argument ", quote_mark, name, quote_mark, " is missing, with no default$"),
    invalid_argument = paste0("^invalid (?:value .* for )?", quote_mark, name, quote_mark,
      "(?: argument| / getOption.*)$"),
    unused_argument = paste0("^unused arguments? \\(", name, "\\s*=.*\\)$"))
  kind <- "unclassified_error"; found_names <- character()
  for (candidate in names(patterns)) {
    matched <- lines[grepl(patterns[[candidate]], lines, perl = TRUE)]
    if (!length(matched)) next
    found <- sub(patterns[[candidate]], "\\1", matched, perl = TRUE)
    found <- unique(found[tolower(found) %in% facts$identifiers])
    if (length(found)) { kind <- candidate; found_names <- found; break }
  }
  # Verify the exact pair, including case and leading dots. A name elsewhere
  # in the source cannot establish which package export was requested.
  if (kind == "unclassified_error" && length(facts$namespace_refs)) {
    pattern <- paste0("^", quote_mark, "([A-Za-z_.][A-Za-z0-9_.]*)", quote_mark,
      " is not an exported object from ", quote_mark, "namespace:([A-Za-z][A-Za-z0-9.]*)", quote_mark, "[.]?$")
    matched <- lines[grepl(pattern, lines)]
    found_names <- intersect(sub(pattern, "\\2::\\1", matched), facts$namespace_refs)
    if (length(found_names)) kind <- "not_exported"
  }
  called_function <- variable_message <- NULL
  if (kind == "unclassified_error" && length(facts$variable_error)) {
    kind <- "column_not_found"
    called_function <- facts$variable_error[1L]
    found_names <- facts$variable_error[2L]
    variable_message <- sprintf("%s: variable %s is not in the data", called_function, found_names)
  }
  # Base R printing uses unquoted parameter names. Keep its value-free
  # diagnostic verbatim; numeric values (e.g. invalid digits) remain local.
  printing_error <- lines[grepl("^invalid printing (width|digits)( -?[0-9]+)?$", lines)]
  printing_message <- NULL
  if (kind == "unclassified_error" && length(printing_error)) {
    found_names <- sub("^invalid printing (width|digits).*$", "\\1", printing_error[1L])
    kind <- "invalid_argument"
    printing_message <- paste("invalid printing", found_names)
  }
  # Fixed labels carry no interpolated values: row sizes and type-error values
  # are deliberately discarded. Cover ordinary base R and dplyr failures.
  fixed <- c(non_numeric_operand = "^non-numeric argument to binary operator$",
    data_mask_pronoun = paste0("^Can't subset ", quote_mark, "?\\.(data|env)",
      quote_mark, "? outside of a data mask context[.]?$"),
    missing_boolean = "^missing value where TRUE/FALSE needed$",
    empty_argument = "^argument is of length zero$",
    subscript_out_of_bounds = "^subscript out of bounds$",
    undefined_columns = "^undefined columns selected$",
    differing_row_counts = "^arguments imply differing number of rows: [0-9, ]+$",
    unused_argument = "^unused arguments? \\(.*\\)$")
  if (kind == "unclassified_error") for (candidate in names(fixed)) {
    if (any(grepl(fixed[[candidate]], lines, perl = TRUE))) { kind <- candidate; break }
  }
  if (kind == "unclassified_error") {
    frames <- unlist(lapply(causes, function(e) e$call_names), use.names = FALSE)
    if (any(c("stop_fake_data_subset", "[[.rlang_fake_data_pronoun", "$.rlang_fake_data_pronoun") %in% frames))
      kind <- "data_mask_pronoun"
    # Without an attached package a bare pronoun can fail at lookup, before
    # rlang sees it. Require a matching subset call in the parsed code.
    for (pronoun in c(".data", ".env")) {
      if (paste0("object '", pronoun, "' not found") %in% lines &&
          any(startsWith(facts$calls, paste0(pronoun, "[[")) | startsWith(facts$calls, paste0(pronoun, "$"))))
        kind <- "data_mask_pronoun"
    }
  }
  # One row-size failure has many wordings. Sizes are discarded; whether the
  # offending value was empty is kept, because that is not a data count and it
  # points at an absent column or NULL. A column name is sent only when the
  # selected code assigns that name as a call argument.
  if (kind == "unclassified_error") {
    size_error <- execution_size_error(lines, raw_classes)
    if (!is.null(size_error)) {
      kind <- if (size_error$zero_length) "zero_length_value" else "differing_row_counts"
      found_names <- intersect(size_error$names, facts$argument_names)
    }
  }
  if (kind == "unclassified_error" && "vctrs_error_incompatible_type" %in% raw_classes)
    kind <- "incompatible_types"
  if (kind == "unclassified_error" && "vctrs_error_subscript_oob" %in% raw_classes)
    kind <- "subscript_out_of_bounds"
  if (kind == "unclassified_error" && "rlang_error" %in% raw_classes &&
      any(grepl("^.* must be a logical vector, not ", lines))) kind <- "filter_not_logical"
  helper_kinds <- c(sas2r_column_order_mismatch = "source_column_order",
    sas2r_dataset_not_found = "dataset_not_found",
    sas2r_unknown_libref = "unknown_library", sas2r_libref_member_error = "invalid_member",
    sas2r_lib_read_arguments = "lib_read_arguments", sas2r_lib_write_arguments = "lib_write_arguments",
    sas2r_library_unavailable = "library_unavailable", sas2r_write_format = "unsupported_write_format")
  helper <- intersect(raw_classes, names(helper_kinds))
  if (length(helper)) {
    kind <- unname(helper_kinds[helper[1L]])
    called_function <- variable_message <- NULL
    names_in_condition <- unlist(lapply(causes, function(e) e$identifiers), use.names = FALSE)
    found_names <- unique(c(found_names, names_in_condition[tolower(names_in_condition) %in% facts$identifiers]))
  }
  classes <- intersect(raw_classes,
    c("error", "condition", "simpleError", "rlang_error", "dplyr:::mutate_error",
      "dplyr:::filter_error", "subscriptOutOfBoundsError", "sas2r_execution_timeout",
      "vctrs_error_incompatible_type", "vctrs_error_incompatible_size",
      "vctrs_error_subscript_oob", names(helper_kinds)))
  # A call is safe only if it occurs verbatim in the supplied code tree.
  call_text <- unlist(lapply(causes, function(e) execution_call_text(e$call)), use.names = FALSE)
  location <- intersect(call_text, facts$calls)
  location <- if (length(location)) location[1L] else NA_character_
  labels <- c(source_column_order = "SAS column order mismatch: place LENGTH declarations before SET ahead of remaining input columns in descriptor order",
    dataset_not_found = "Dataset not found", object_not_found = "Object not found",
    column_not_found = "Column not found", function_not_found = "Function not found",
    missing_argument = "Required argument missing", invalid_argument = "Invalid argument",
    unused_argument = "Unused argument",
    data_mask_pronoun = paste("A qualified or out-of-scope pronoun cannot access the data mask.",
      DATA_MASK_PRONOUN_GUIDANCE),
    not_exported = "Object is not exported by the package namespace",
    non_numeric_operand = "Non-numeric operand in arithmetic", missing_boolean = "Missing value in an if/while condition",
    empty_argument = "Zero-length argument in a condition", subscript_out_of_bounds = "Subscript out of bounds",
    undefined_columns = "Undefined columns selected", differing_row_counts = "Incompatible row counts",
    zero_length_value = "Zero-length value where one per row is required; an absent column or NULL is a common cause",
    incompatible_types = "Incompatible column types", filter_not_logical = "Filter condition must be logical",
    unknown_library = "Library is not registered", invalid_member = "Invalid dataset member name",
    lib_read_arguments = 'Invalid helper arguments; use lib_read("lib", "member")',
    lib_write_arguments = 'Invalid helper arguments; use lib_write(data, "lib", "member")',
    library_unavailable = "Library directory or writable path unavailable",
    unsupported_write_format = "Unsupported dataset write format",
    unclassified_error = "Execution failed; inspect the local diagnostics")
  list(kind = kind, identifiers = found_names, condition_class = classes,
    source_location = location, called_function = called_function,
    condition_message = variable_message %||% printing_message %||% paste0(labels[[kind]],
      if (length(found_names)) paste0(": ", paste(found_names, collapse = ", "))))
}

# Recognize a row-size failure as base R, dplyr, tibble and vctrs word it.
# Returns whether the offending value was empty and the column names the
# message gives, or NULL when the lines describe something else. Sizes are
# never returned: they can come from data.
execution_size_error <- function(lines, classes = character()) {
  name <- "`([A-Za-z_][A-Za-z0-9_.]*)`"
  matches <- function(pattern) Filter(length, regmatches(lines, regexec(pattern, lines, perl = TRUE)))
  result <- function(zero_length, names = character()) list(zero_length = zero_length, names = names)
  # dplyr: `x` must be size 2 or 1, not 0.
  hit <- matches(paste0("^", name, " must be size [0-9]+(?: or 1)?, not ([0-9]+)[.]?$"))
  if (length(hit)) return(result(identical(hit[[1L]][3L], "0"), hit[[1L]][2L]))
  # base R: replacement has 0 rows, data has 2
  hit <- matches("^replacement has ([0-9]+) rows?, data has [0-9]+$")
  if (length(hit)) return(result(identical(hit[[1L]][2L], "0")))
  # tibble::add_column(): New column has 0 rows.
  hit <- matches("^New columns? ha(?:s|ve) ([0-9]+) rows?[.]?$")
  if (length(hit)) return(result(identical(hit[[1L]][2L], "0")))
  # tibble::tibble(): one "Size n: Column `x`." line for each column.
  if ("tibble_error_incompatible_size" %in% classes ||
      any(grepl("^Tibble columns must have compatible sizes[.]?$", lines))) {
    columns <- matches(paste0("^[*\u2022] Size ([0-9]+): Column ", name, "[.]?$"))
    empty <- Filter(function(m) identical(m[2L], "0"), columns)
    named <- if (length(empty)) empty else columns
    return(result(length(empty) > 0L, vapply(named, `[[`, character(1), 3L)))
  }
  # vctrs: Can't recycle input of size 3 to size 2.
  #        Can't recycle `a` (size 2) to match `b` (size 3).
  if ("vctrs_error_incompatible_size" %in% classes ||
      any(grepl("^Can't recycle .* to (?:size [0-9]+|match .* \\(size [0-9]+\\))[.]?$", lines, perl = TRUE))) {
    return(result(any(grepl("^Can't recycle (?:input of size 0|.* \\(size 0\\)) to ", lines, perl = TRUE))))
  }
  NULL
}

bounded_agent_diagnostics <- function(execution,
                                      policy = c("code_only", "bounded", "full"),
                                      source_code = "") {
  # All provider-bound policies share the no-record boundary. Historical
  # bounded/full labels no longer authorize previews or raw stderr.
  policy <- as.character(policy)[1L]
  if (is.na(policy) || !policy %in% c("code_only", "bounded", "full")) policy <- "code_only"
  facts <- agent_error_facts(execution$condition, source_code)
  affected_ids <- unique(c(execution$component_id, execution$executed_component_ids))
  list(schema_version = "execution-facts-v3", policy = policy,
    execution_id = execution$execution_id, component_id = execution$component_id,
    passed = execution$passed, exit_status = execution$exit_status,
    failed_component_id = execution$failed_component_id %||% execution$condition$component_id,
    failed_callee_component_id = execution$failed_callee_component_id,
    repair_component_id = execution$repair_component_id,
    attributable_execution_failure = execution$attributable_execution_failure,
    blocked_by = execution$blocked_by,
    condition_kind = facts$kind, condition_identifiers = facts$identifiers,
    condition_message = if (isTRUE(execution$passed)) "" else facts$condition_message,
    condition_class = facts$condition_class, source_location = facts$source_location,
    affected_identifiers = nonempty(affected_ids),
    stdout_path = execution$stdout_path, stderr_path = execution$stderr_path,
    log_excerpt = character(), stack_frames = character(),
    dataset_rows = NULL, output_previews = NULL)
}

#' Build a bundle execution plan
#'
#' Schedules root entry-point programs in stable dependency order.
#' Included modules and functions are loaded through generated interfaces
#' and are not independently double-run.
#'
#' @param graph A dependency graph from `build_dependency_graph()` or `sas2r_project`.
#' @return A named list representing the bundle execution plan with `$execution_order`,
#'   `$root_programs`, and `$included_modules`.
#' @noRd
build_bundle_execution_plan <- function(graph) {
  g <- if (inherits(graph, "sas2r_project")) {
    build_dependency_graph(graph)
  } else if (is.list(graph) && !is.null(graph$nodes) && !is.null(graph$edges)) {
    graph
  } else {
    cli::cli_abort("{.arg graph} must be a dependency graph or project", class = "sas2r_invalid_argument")
  }

  nodes <- g$nodes
  edges <- g$edges

  schedule <- tryCatch(stable_dependency_schedule(g), error = function(e) tibble::tibble())

  program_nodes <- nodes[nodes$type == "source_unit", ]
  candidate_roots <- unique(program_nodes$component_id)

  inc_edges <- if (nrow(edges) > 0L) edges[edges$type == "includes" & edges$resolution == "resolved", ] else tibble::tibble()
  if (nrow(inc_edges) > 0L) {
    # Includes point from the included file's first unit to the call site.
    included <- nodes$component_id[nodes$node_id %in% inc_edges$from]
    candidate_roots <- setdiff(candidate_roots, included)
  }

  ordered_roots <- character()
  if (nrow(schedule) > 0L) {
    sched_roots <- schedule$component_id[schedule$component_id %in% candidate_roots]
    rem_roots <- setdiff(candidate_roots, sched_roots)
    ordered_roots <- unique(c(sched_roots, rem_roots))
  } else {
    ordered_roots <- candidate_roots
  }

  if (!is.null(g$execution_order)) ordered_roots <- g$execution_order
  included_modules <- setdiff(unique(nodes$component_id), ordered_roots)

  list(
    execution_order = ordered_roots,
    root_programs = ordered_roots,
    included_modules = included_modules,
    all_components = unique(nodes$component_id)
  )
}

#' Run a complete migration bundle attempt
#'
#' Executes root programs in graph dependency order from an immutable snapshot
#' in a fresh callr subprocess, capturing logs, timing, before/after input hashes,
#' output inventory, and atomically finalizes record.json.
#'
#' @param state Migration state object.
#' @param sequence Optional explicit sequence number.
#' @param parent_attempt_id Optional parent attempt identifier.
#' @param timeout Subprocess execution timeout in seconds (default 120).
#' @return Completed attempt record.
#' @noRd
run_bundle_attempt <- function(
  state,
  sequence = NULL,
  parent_attempt_id = NULL,
  timeout = 120
) {
  state <- normalize_migration_state(state)
  paths <- state$paths %||% migration_paths(state$out_dir %||% tempfile())

  attempt <- init_attempt(
    paths,
    kind = "bundle",
    parent_attempt_id = parent_attempt_id,
    sequence = sequence
  )

  before_hashes <- state$input_manifest %||% input_hash_manifest(state$project %||% state)
  bundle_dir <- snapshot_selected_bundle(state, attempt)
  attempt$helper_hash <- unname(cli::hash_file_sha256(file.path(bundle_dir, "sas2r-helpers.R")))
  attempt$revision_manifest <- lapply(state$selected_revisions, function(rev) list(
    revision_id = rev$revision_id, r_hash = migration_hash(revision_code(rev)),
    binding_hash = rev$contract$binding$binding_hash %||% rev$binding$binding_hash,
    source_hash = rev$contract$binding$source_hash %||% rev$binding$source_hash,
    affected_outputs = rev$affected_outputs %||% rev$contract$affected_outputs))
  plan <- build_bundle_execution_plan(state$graph)
  # Root programs with unresolved blocking findings are not executed. Their
  # outputs are assessed as not executed, never as produced or as missing.
  deferred <- state$diagnostics$deferred_components %||% list()
  deferred <- deferred[names(deferred) %in% plan$execution_order]
  if (!is.null(state$graph$execution_order) && length(deferred)) {
    first <- min(match(names(deferred), plan$execution_order))
    for (id in plan$execution_order[seq.int(first, length(plan$execution_order))])
      if (is.null(deferred[[id]])) deferred[[id]] <- "An earlier program in migration.execution_order is deferred."
  }
  exec_order <- setdiff(plan$execution_order, names(deferred))
  scope <- list(execution_scope = if (length(deferred)) "partial" else "complete",
    deferred_component_ids = names(deferred) %||% character(), deferred_reasons = deferred)
  failed_checks <- Filter(function(id) identical(state$selected_revisions[[id]]$checks$pass, FALSE),
    unique(c(exec_order, unlist(lapply(exec_order, function(id) dependency_closure(state$graph, id))))))
  if (length(failed_checks)) {
    id <- failed_checks[[1L]]
    failures <- stats::setNames(lapply(failed_checks, function(cid) list(
      component_id = cid, class = "sas2r_mechanical_check_failure",
      message = paste(state$selected_revisions[[cid]]$checks$errors, collapse = "; ")
    )), failed_checks)
    return(do.call(complete_attempt, c(list(attempt, passed = FALSE, deferred = TRUE,
      reason = "mechanical_checks_failed", exit_status = NA_integer_,
      execution_order = exec_order, executed_component_ids = character(),
      condition = failures[[id]], mechanical_failures = failures,
      input_hashes_before = before_hashes, input_hashes_after = before_hashes,
      output_hashes = list()), scope)))
  }
  program_files <- vapply(exec_order, function(cid) {
    rev <- state$selected_revisions[[cid]]
    rev$staged_file %||% rev$contract$staged_file %||% paste0(cid, ".R")
  }, character(1))

  logs_dir <- attempt$logs_dir
  stdout_path <- slash_path(file.path(logs_dir, "bundle_stdout.log"))
  stderr_path <- slash_path(file.path(logs_dir, "bundle_stderr.log"))

  bundle_runner_fn <- function(bundle_dir, execution_order, program_files, population_specs, observe_population, format_call_names) {
    execution_env <- new.env(parent = globalenv())

    # The bundle's own autoexec.R loads the runtime, exactly as a program
    # launched by a person would; an older bundle without one is loaded by hand.
    autoexec_file <- file.path(bundle_dir, "autoexec.R")
    reg_file <- file.path(bundle_dir, "_sas2r_registry.R")
    helpers_file <- file.path(bundle_dir, "sas2r-helpers.R")
    formats_file <- file.path(bundle_dir, "_sas2r_formats.R")

    if (file.exists(autoexec_file)) {
      sys.source(autoexec_file, envir = execution_env, chdir = TRUE)
    } else {
      if (file.exists(reg_file)) sys.source(reg_file, envir = execution_env)
      if (file.exists(helpers_file)) sys.source(helpers_file, envir = execution_env)
      if (file.exists(formats_file)) sys.source(formats_file, envir = execution_env)
    }

    registry_seed <- get(".sas2r_registry", envir = execution_env)
    output_dirs <- lapply(registry_seed, function(binding) binding$write_path)
    status_file <- file.path(bundle_dir, "_sas2r_bundle_progress.json")
    executed <- character()
    population_checks <- list()
    log_notes <- list()
    diagnostics <- new.env(parent = emptyenv())
    for (item in execution_order) {
      assign(".sas2r_registry", registry_seed, envir = execution_env)
      # Notes sas_uninitialized() records belong to the program that is running.
      if (exists(".sas2r_log_notes", envir = execution_env, inherits = FALSE)) rm(".sas2r_log_notes", envir = execution_env)
      writeLines(jsonlite::toJSON(list(current = item, executed = executed, population_checks = population_checks,
        log_notes = log_notes), auto_unbox = TRUE), status_file)
      candidates <- c(
        file.path(bundle_dir, program_files[[item]]),
        file.path(bundle_dir, item),
        file.path(bundle_dir, paste0(item, ".R")),
        file.path(bundle_dir, paste0(item, ".r"))
      )
      target_file <- candidates[file.exists(candidates)][1L]
      if (is.na(target_file) || !file.exists(target_file)) {
        all_r <- list.files(bundle_dir, pattern = "\\.[rR]$", full.names = TRUE)
        matching <- all_r[tools::file_path_sans_ext(basename(all_r)) == item]
        if (length(matching) > 0L) target_file <- matching[1L]
      }

      if (!is.na(target_file) && file.exists(target_file)) {
        observer <- observe_population(population_specs[[item]], execution_env)
        diagnostics$call_names <- character()
        tryCatch({
          withCallingHandlers(sys.source(target_file, envir = execution_env),
            error = function(e) {
              calls <- sys.calls()
              diagnostics$call_names <- format_call_names(calls, lapply(seq_along(calls), sys.function))
            })
          diagnostics$call_names <- character()
        }, finally = {
          population_checks[[item]] <- observer$finish()
          observer$restore()
          log_notes[[item]] <- get0(".sas2r_log_notes", envir = execution_env, inherits = FALSE)
          writeLines(jsonlite::toJSON(list(current = item, executed = executed,
            population_checks = population_checks, log_notes = log_notes,
            call_names = diagnostics$call_names), auto_unbox = TRUE), status_file)
        })
        bindings <- get(".sas2r_registry", envir = execution_env)
        for (lib in names(bindings)) output_dirs[[lib]] <- unique(c(output_dirs[[lib]], bindings[[lib]]$write_path))
        executed <- c(executed, item)
        writeLines(jsonlite::toJSON(list(current = NA_character_, executed = executed, population_checks = population_checks,
          log_notes = log_notes), auto_unbox = TRUE), status_file)
      } else {
        stop(sprintf("Target program %s not found in bundle", item))
      }
    }
    list(success = TRUE, executed = executed, population_checks = population_checks,
      log_notes = log_notes, output_dirs = output_dirs,
      files_read = get0(".sas2r_files_read", envir = execution_env, inherits = FALSE),
      presence_tested = get0(".sas2r_presence_tested", envir = execution_env, inherits = FALSE))
  }

  startup_file <- tempfile("sas2r-empty-startup-")
  file.create(startup_file)
  on.exit(unlink(startup_file), add = TRUE)
  t_start <- Sys.time()
  res <- tryCatch(
    callr::r(
      bundle_runner_fn,
      args = list(
        bundle_dir = bundle_dir,
        execution_order = exec_order,
        program_files = program_files,
        population_specs = source_population_specs(state$project, exec_order),
        observe_population = observe_source_population,
        format_call_names = execution_call_names
      ),
      wd = attempt$attempt_dir,
      stdout = stdout_path,
      stderr = stderr_path,
      timeout = timeout,
      env = execution_process_env(startup_file), user_profile = FALSE, system_profile = FALSE
    ),
    error = function(e) e
  )
  t_end <- Sys.time()
  elapsed_sec <- as.numeric(difftime(t_end, t_start, units = "secs"))

  passed <- !inherits(res, "error") && isTRUE(res$success)
  after <- input_manifest_scan(state$project %||% state)
  after_hashes <- after$manifest
  input_changed <- !identical(before_hashes, after_hashes)
  # The programs may have read an outside file under a name the source builds
  # while it runs, which no scan of the source can know beforehand. They may
  # also have tested for such a member or listed its library without reading.
  untracked <- if (passed) unique(c(
    untracked_input_reads(res$files_read, after$files, attempt$attempt_dir),
    untracked_presence_tests(res$presence_tested, after, attempt$attempt_dir))) else character()
  if (input_changed) {
    # Preserve an existing runtime diagnosis (for example a removed input).
    # Integrity evidence is additional context, never a replacement for it.
    if (passed) res <- simpleError("Source input files changed since run initialization")
    passed <- FALSE
  }

  status_file <- file.path(bundle_dir, "_sas2r_bundle_progress.json")
  prog_info <- if (file.exists(status_file)) {
    or_null(jsonlite::fromJSON(status_file, simplifyVector = FALSE))
  }

  executed_ids <- if (passed) {
    exec_order
  } else if (!is.null(prog_info$executed)) {
    as.character(prog_info$executed)
  } else {
    res$executed %||% character()
  }

  failed_cid <- if (!passed) {
    if (!is.null(prog_info$current) && !is.na(prog_info$current)) {
      as.character(prog_info$current)
    } else {
      setdiff(exec_order, executed_ids)[1L]
    }
  }

  condition <- NULL
  if (!passed) {
    condition <- execution_condition(res)
    condition$call_names <- as.character(unlist(prog_info$call_names, use.names = FALSE))
    condition$input_changed <- input_changed
    if (any(grepl("timeout", condition$class, fixed = TRUE))) {
      condition$timeout_setting <- "migration.bundle_timeout"
      condition$timeout_seconds <- timeout
      condition$message <- paste0(condition$message, "; migration.bundle_timeout = ", timeout,
        " seconds. Increase this setting for a longer study run; no translation defect established.")
    }
    condition$component_id <- failed_cid
  }

  output_hashes <- attempt_output_hashes(attempt$attempt_dir)

  completed_rec <- complete_attempt(
    attempt,
    passed = passed,
    exit_status = if (passed) 0L else 1L,
    elapsed_sec = elapsed_sec,
    execution_order = exec_order,
    executed_component_ids = executed_ids,
    execution_scope = scope$execution_scope,
    deferred_component_ids = scope$deferred_component_ids,
    deferred_reasons = scope$deferred_reasons,
    population_checks = res$population_checks %||% prog_info$population_checks %||% list(),
    log_notes = run_log_notes(res$log_notes %||% prog_info$log_notes),
    condition = condition,
    stdout_path = stdout_path,
    stderr_path = stderr_path,
    input_hashes_before = before_hashes,
    input_hashes_after = after_hashes,
    untracked_inputs = untracked,
    output_dirs = res$output_dirs %||% list(),
    output_hashes = output_hashes,
    execution_context = list(
      sources = lapply(state$selected_revisions, function(rev) rev$contract$binding$source_hash %||% rev$binding$source_hash),
      source_configuration = scan_config_fields(state$config),
      environment = agent_package_facts(state$config$allowlist), locale = Sys.getlocale()),
    run_binding = state$binding %||% state$run_binding %||% list()
  )

  completed_rec
}

# callr wraps the child's condition, and a package such as dplyr wraps the
# cause in its own. The deepest cause supplies the message, as before. The
# classes of every level below callr's wrapper and the first recorded call are
# kept as well: they say what kind of failure it was and where in the code.
# A smoke run calls this inside the program's own process, where only base R,
# `pkg::` calls and the arguments are certain to be the current code.
execution_condition <- function(error, format_call = execution_call_text) {
  while (inherits(error, "callr_error") && inherits(error$parent, "condition")) error <- error$parent
  chain <- list(error)
  while (inherits(error$parent, "condition")) {
    error <- error$parent
    chain <- c(chain, list(error))
  }
  first <- function(get) {
    for (level in chain) {
      value <- get(level)
      if (!is.null(value)) return(value)
    }
    NULL
  }
  list(message = cli::ansi_strip(conditionMessage(error)),
       class = unique(unlist(lapply(chain, class), use.names = FALSE)),
       call = first(function(e) format_call(conditionCall(e))),
       identifiers = first(function(e) e$identifiers),
       population_check = first(function(e) e$population_check))
}

# Capture only bare function names while the stack is live, never arguments or
# environments. The coordinator checks these names against selected source code.
execution_call_names <- function(calls, functions = NULL) {
  # The handler is called "h" by base R. Stop before the actual signalling
  # functions, not before a matching name: a project can itself define h/stop.
  # Function objects are used only here and are never recorded or returned.
  signalling <- which(vapply(functions, function(fun)
    identical(fun, base::stop) || identical(fun, base::signalCondition) ||
      identical(fun, base::.handleSimpleError), logical(1)))
  if (length(signalling)) calls <- utils::head(calls, signalling[1L] - 1L)
  calls <- Filter(function(x) is.call(x) && is.name(x[[1L]]), calls)
  unname(vapply(calls, function(x) as.character(x[[1L]]), ""))
}

# Calls in persisted execution records may already be formatted. Keep absent
# calls absent, including the legacy deparse(NULL) representation.
execution_call_text <- function(call) {
  if (is.null(call)) return(NULL)
  if (is.character(call)) {
    if (!length(call) || all(is.na(call))) return(NULL)
    text <- paste(call[!is.na(call)], collapse = " ")
  } else {
    text <- paste(deparse(call), collapse = " ")
  }
  if (!nzchar(text) || identical(text, "NULL")) NULL else text
}
