# Reuse the scanner's decision. This check only compares ordinary literal
# assignments; it does not interpret R control flow or resolve dynamic paths.
# It also asks for the call itself where leaving it out changes what the
# program reads: a LIBNAME statement of a program or macro whose own path was
# selected. Without the call the libref is unknown, or stays on the library
# the startup gave it. Nothing is asked of a startup unit, whose R is never
# run (autoexec.R performs its LIBNAME statements), nor for a statement that
# falls back to the configured library or clears to it, which autoexec.R has
# already put in force.
component_library_bindings <- function(project, component_id) {
  if (is.null(project$libref_registry)) return(NULL)
  statements <- component_statements(project, component_id)
  bindings <- effective_librefs(project)$bindings
  bindings[bindings$use_file %in% unique(statements$file), , drop = FALSE]
}

check_component_library_assignments <- function(code, project, component_id) {
  expressions <- tryCatch(parse(text = code), error = function(e) NULL)
  if (is.null(expressions)) return(character())
  statements <- component_statements(project, component_id)
  nodes <- project$graph$nodes
  startup <- !is.null(nodes) && any(nodes$component_id == component_id & nodes$type == "setup")
  states_libname <- !startup &&
    any(grepl("^\\s*libname\\s", statements$text, ignore.case = TRUE))
  # Without a call to compare or a statement to ask for, the registry is not
  # walked at all.
  if (!states_libname && !"sas2r_libname_assign" %in% all.names(expressions, unique = TRUE))
    return(character())
  bindings <- component_library_bindings(project, component_id)
  if (is.null(bindings) || !nrow(bindings)) return(character())
  errors <- character()
  assigned <- character()
  undecided <- FALSE
  direct <- 0L
  env <- new.env(parent = emptyenv())
  env$.sas2r_execution_root <- project$libref_registry$project_root
  visit <- function(expr) {
    if (!is.call(expr) && !is.expression(expr) && !is.pairlist(expr)) return()
    if (is.call(expr) && (identical(expr[[1L]], as.name("sas2r_libname_assign")) ||
        identical(expr[[1L]], quote(sas2r::sas2r_libname_assign)))) {
      call <- tryCatch(match.call(sas2r_libname_assign, expr), error = function(e) NULL)
      literal <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
      direct <<- direct + 1L
      if (literal(call$libref)) assigned <<- c(assigned, tolower(call$libref)) else undecided <<- TRUE
      if (literal(call$libref) && literal(call$read_path)) {
        rows <- bindings[bindings$libref == tolower(call$libref), , drop = FALSE]
        # Unknown/conditional bindings cannot justify rejecting a path. Multiple
        # established paths remain valid: explicit source reassignments matter.
        if (nrow(rows) && all(rows$status == "bound") && all(!is.na(rows$selected_path))) {
          paths <- unique(vapply(rows$selected_path, sas2r_assignment_path, "", env = env))
          actual <- sas2r_assignment_path(call$read_path, env)
          if (!actual %in% paths) errors <<- c(errors, paste0(
            "lint_error [library_binding]: ", call$libref, " assignment resolves to ", actual,
            "; preflight selected ", paste(paths, collapse = " or "),
            ". Use the resolved LIBNAME plan, including configured fallbacks."))
        }
      }
    }
    for (i in seq_along(expr)) if (!identical(expr[[i]], quote(expr = ))) visit(expr[[i]])
  }
  visit(expressions)
  # A libref held in a variable may be any of them, and so may a call made
  # through do.call() or a function that was handed the helper: nothing is
  # asked then.
  undecided <- undecided || sum(all.names(expressions) == "sas2r_libname_assign") > direct
  if (states_libname && !undecided) {
    resolved <- bindings[bindings$kind == "statement" & bindings$status == "bound" &
      bindings$action %in% "assign" & bindings$selection_origin %in% "source" &
      bindings$libref != "work" & !is.na(bindings$selected_path) &
      bindings$unit_id %in% statements$unit_id, , drop = FALSE]
    resolved <- resolved[!resolved$libref %in% assigned & !duplicated(resolved$libref), , drop = FALSE]
    for (i in seq_len(nrow(resolved))) {
      row <- resolved[i, , drop = FALSE]
      lines <- emit_libref_statement(row, project$config$libraries)
      errors <- c(errors, paste0(
        "lint_error [library_binding]: the SAS source assigns a library at line ", row$use_line,
        " and the R code has no sas2r_libname_assign() call for ", row$libref,
        ". Add the resolved LIBNAME operation where the statement stands: ",
        paste(lines[!startsWith(lines, "#")], collapse = " ")))
    }
    errors <- c(errors, library_rebinding_errors(expressions, bindings[bindings$kind == "statement" &
      bindings$unit_id %in% statements$unit_id & !bindings$libref %in% c("work", resolved$libref), ,
      drop = FALSE], env, project$config$libraries))
  }
  unique(errors)
}

# A libref the unit binds more than once reads a different folder after each
# statement, so one call that names any of the folders is not enough: the
# calls have to bind the folders in the order of the statements. This is
# decided only for what can be read off the code: every LIBNAME operation of
# the program is a top-level call with a literal libref and path, and every
# statement for the libref was resolved. A call inside a branch, a loop or a
# function, a computed name or path, and a statement the plan left conditional
# or unbound are not interpreted; the review keeps those, and it keeps where
# each call stands among the steps that read the library.
library_rebinding_errors <- function(expressions, rows, env, seed) {
  helpers <- c("sas2r_libname_assign", "sas2r_libname_clear")
  literal <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  operations <- lapply(as.list(expressions), function(expr) {
    if (!is.call(expr)) return(NULL)
    name <- if (is.name(expr[[1L]])) as.character(expr[[1L]]) else
      if (is.call(expr[[1L]]) && identical(expr[[1L]][[1L]], as.name("::")) &&
          identical(expr[[1L]][[2L]], as.name("sas2r"))) as.character(expr[[1L]][[3L]]) else ""
    if (!name %in% helpers) return(NULL)
    call <- tryCatch(match.call(get(name, mode = "function"), expr), error = function(e) NULL)
    list(libref = if (literal(call$libref)) tolower(call$libref) else NA_character_,
      binding = if (name == "sas2r_libname_clear") "<clear>" else
        if (literal(call$read_path)) sas2r_assignment_path(call$read_path, env) else NA_character_)
  })
  operations <- Filter(Negate(is.null), operations)
  if (sum(all.names(expressions) %in% helpers) > length(operations) ||
      any(vapply(operations, function(op) is.na(op$libref), logical(1)))) return(character())
  # Each binding once: saying it again changes nothing.
  changes <- function(x) x[c(TRUE, x[-1L] != x[-length(x)])]
  errors <- character()
  for (libref in unique(rows$libref[duplicated(rows$libref)])) {
    stated <- rows[rows$libref == libref, , drop = FALSE]
    stated <- stated[order(stated$unit_id, stated$use_line), , drop = FALSE]
    bound <- stated$status == "bound" & !is.na(stated$selected_path)
    if (!all(bound | stated$action %in% "clear")) next
    expected <- ifelse(bound, vapply(stated$selected_path, function(path)
      if (is.na(path)) NA_character_ else sas2r_assignment_path(path, env), ""), "<clear>")
    actual <- vapply(Filter(function(op) identical(op$libref, libref), operations), `[[`, "", "binding")
    if (anyNA(actual)) next
    # A first statement that only leaves the configured library in force
    # needs no call, as for a libref bound once.
    optional <- cumprod(bound & !stated$selection_origin %in% "source")
    accepted <- lapply(c(0L, seq_len(sum(optional))), function(skipped)
      changes(expected[seq_along(expected) > skipped]))
    if (any(vapply(accepted, identical, logical(1), changes(unname(actual))))) next
    lines <- unlist(lapply(seq_len(nrow(stated)), function(i) {
      emitted <- emit_libref_statement(stated[i, , drop = FALSE], seed)
      paste0("line ", stated$use_line[[i]], ": ", paste(emitted[!startsWith(emitted, "#")], collapse = " "))
    }))
    errors <- c(errors, paste0(
      "lint_error [library_binding]: the SAS source binds ", libref, " more than once and the R code's ",
      "LIBNAME calls for it do not follow the statements. Each step reads the library its nearest ",
      "LIBNAME statement above it bound. Perform each operation where its statement stands: ",
      paste(lines, collapse = "; ")))
  }
  errors
}
