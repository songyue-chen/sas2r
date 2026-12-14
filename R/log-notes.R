# What SAS would write to its log as a note, kept for the report.
#
# A SAS DATA step that reads a variable no input supplies does not stop: it
# reads the variable as missing and logs "Variable X is uninitialized". The
# generated R does the same through sas_uninitialized() (R/runtime-data.R),
# which records each case where the program runs. A MERGE in which more than
# one dataset repeats a BY value does not stop either: SAS pairs the rows in
# order and logs "MERGE statement has more than one data set with repeats of
# BY values", and sas_merge() (R/runtime-sort-merge.R) records that. This file
# carries those records into the run report and holds the one check on how
# sas_uninitialized() is called. Nothing here reads a dataset or changes a
# run's status.

SAS_NAME_PATTERN <- "^[A-Za-z_][A-Za-z0-9_]{0,31}$"

#' The notes generated programs recorded, one entry per program and subject
#'
#' The records come from the process that ran generated code, so only plain
#' SAS names, a known type and counts are kept.
#'
#' @param notes A list, component id to the entries sas_uninitialized() and
#'   sas_merge() wrote.
#' @return The same shape: one `uninitialized_variable` entry per variable
#'   with `times`, the number of places that read it, then one `merge_repeats`
#'   entry per list of BY variables with `times`, the number of merges, and
#'   `groups`, the most BY groups one of them paired in order. Components
#'   without a valid entry are left out.
#' @noRd
run_log_notes <- function(notes) {
  out <- list()
  if (!is.list(notes)) return(out)
  # One value as text; "" when it is absent.
  text <- function(x) {
    x <- as.character(unlist(x, use.names = FALSE))
    if (length(x) && !is.na(x[1L])) x[1L] else ""
  }
  count <- function(x) suppressWarnings(as.integer(text(x)))
  # A saved record read back with simplification holds a data frame per program.
  rows_of <- function(x) if (is.data.frame(x)) lapply(seq_len(nrow(x)), function(i) lapply(as.list(x), `[[`, i)) else
    if (is.list(x)) x else list()
  by_names <- function(x) strsplit(text(x$by), " ", fixed = TRUE)[[1L]]
  for (cid in names(notes)) {
    if (!nzchar(cid)) next
    recorded <- Filter(is.list, rows_of(notes[[cid]]))
    entries <- Filter(function(x) identical(text(x$note), "uninitialized_variable") &&
      grepl(SAS_NAME_PATTERN, text(x$variable)), recorded)
    key <- tolower(vapply(entries, function(x) text(x$variable), ""))
    variables <- lapply(unique(key), function(name) {
      same <- entries[key == name]
      rows <- vapply(same, function(x) count(x$rows), 0L)
      times <- vapply(same, function(x) count(x$times), 0L)
      list(note = "uninitialized_variable", variable = text(same[[1L]]$variable),
        type = if (identical(text(same[[1L]]$type), "character")) "character" else "numeric",
        rows = if (all(is.na(rows))) NA_integer_ else max(rows, na.rm = TRUE),
        times = sum(ifelse(is.na(times), 1L, times)))
    })
    merges <- Filter(function(x) identical(text(x$note), "merge_repeats") &&
      length(by_names(x)) > 0L && all(grepl(SAS_NAME_PATTERN, by_names(x))), recorded)
    key <- tolower(vapply(merges, function(x) text(x$by), ""))
    repeats <- lapply(unique(key), function(name) {
      same <- merges[key == name]
      groups <- vapply(same, function(x) count(x$groups), 0L)
      times <- vapply(same, function(x) count(x$times), 0L)
      list(note = "merge_repeats", by = text(same[[1L]]$by),
        groups = if (all(is.na(groups))) NA_integer_ else max(groups, na.rm = TRUE),
        times = sum(ifelse(is.na(times), 1L, times)))
    })
    if (length(variables) || length(repeats)) out[[cid]] <- c(variables, repeats)
  }
  out
}

#' The notes a report shows
#'
#' Those of the selected bundle attempt, or of the last attempt that ran when
#' none is selected. With no bundle attempt at all, each program's own check
#' run is used. Each entry says whether the SAS source names the variable.
#' @noRd
report_log_notes <- function(state, attempts = NULL) {
  bundles <- Filter(function(x) identical(x$kind, "bundle") && !isTRUE(x$deferred),
    attempts$completed_attempts %||% list())
  notes <- if (!is.null(state$selected_attempt)) state$selected_attempt$log_notes else
    if (length(bundles)) utils::tail(bundles, 1L)[[1L]]$log_notes else {
      smoke <- lapply(state$selected_revisions %||% list(), function(rev) rev$smoke$log_notes)
      own <- lapply(names(smoke), function(cid) smoke[[cid]][[cid]])
      stats::setNames(own, names(smoke))
    }
  notes <- run_log_notes(notes)
  known <- source_identifiers(state$project)
  lapply(notes, function(entries) lapply(entries, function(entry) {
    if (identical(entry$note, "uninitialized_variable")) {
      entry$named_in_source <- if (is.null(known)) NA else tolower(entry$variable) %in% known
    }
    entry
  }))
}

#' The entries of one kind, per program; programs without one are left out
#' @noRd
log_notes_of <- function(notes, kind) {
  kept <- lapply(notes %||% list(), function(entries)
    Filter(function(entry) identical(entry$note, kind), entries))
  kept[lengths(kept) > 0L]
}

#' One sentence per note, for the Markdown and the HTML report
#' @noRd
log_note_sentences <- function(notes) {
  counted <- function(value) {
    value <- suppressWarnings(as.integer(value %||% NA_integer_))
    if (length(value) == 1L && !is.na(value)) value
  }
  unlist(lapply(names(notes), function(cid) vapply(notes[[cid]], function(entry) {
    if (identical(entry$note, "merge_repeats")) {
      groups <- counted(entry$groups)
      return(paste0(cid, ": MERGE statement has more than one data set with repeats of BY values (BY ",
        entry$by, "). The program paired the rows in order, as SAS does",
        if (!is.null(groups)) sprintf(", in %d BY group%s", groups, if (groups == 1L) "" else "s"), "."))
    }
    rows <- counted(entry$rows)
    paste0(cid, ": Variable ", entry$variable, " is uninitialized. No input supplied it, so the program read it as missing",
      if (!is.null(rows)) sprintf(" in %d row%s", rows, if (rows == 1L) "" else "s"), ".",
      if (identical(entry$named_in_source, FALSE))
        " The SAS source never names this variable: check the generated program.")
  }, "")), use.names = FALSE)
}

LOG_NOTES_INTRODUCTION <- paste(
  "A SAS DATA step that reads a variable no input supplies does not stop.",
  "It reads the variable as missing and writes a note to its log.",
  "The generated programs do the same; SAS would log each note below.",
  "Check whether the input was expected to carry the variable.")

MERGE_NOTES_INTRODUCTION <- paste(
  "A MERGE in which more than one dataset repeats a BY value does not stop either.",
  "SAS pairs the rows of such a BY group in order, keeps the last row of the shorter dataset",
  "for the rows that remain, and writes a note to its log.",
  "The generated programs do the same.",
  "The result is seldom what a many-to-many join would give:",
  "check that the SAS program means it.")

#' The paragraphs that introduce the notes a report holds
#' @noRd
log_note_introductions <- function(notes) {
  c(if (length(log_notes_of(notes, "uninitialized_variable"))) LOG_NOTES_INTRODUCTION,
    if (length(log_notes_of(notes, "merge_repeats"))) MERGE_NOTES_INTRODUCTION)
}

log_note_report_lines <- function(notes) {
  sentences <- log_note_sentences(notes)
  if (!length(sentences)) return(character())
  c("## SAS log notes", "", as.vector(rbind(log_note_introductions(notes), "")),
    paste0("- ", sentences), "")
}

#' Every name the project's SAS code uses, in lower case
#' @return A character vector, or `NULL` when the source is not available.
#' @noRd
source_identifiers <- function(project) {
  statements <- project$statements
  if (!is.data.frame(statements) || !nrow(statements)) return(NULL)
  text <- statements$text[statements$type == "code"]
  unique(tolower(unlist(regmatches(text, gregexpr("[A-Za-z_][A-Za-z0-9_]*", text, perl = TRUE)), use.names = FALSE)))
}

#' Names written in sas_uninitialized() that the SAS source never uses
#'
#' The helper stands for a variable a SAS step reads, so a name written out
#' in the call must be one the project's SAS code uses. A name computed at
#' run time, as inside a translated macro, cannot be read here; the report
#' marks it when the run recorded it.
#'
#' @param code Generated R code.
#' @param project The scanned project.
#' @return Messages, one per unknown name; empty when all are known.
#' @noRd
check_uninitialized_names <- function(code, project) {
  known <- source_identifiers(project)
  if (is.null(known)) return(character())
  code <- paste(code %||% "", collapse = "\n")
  exprs <- if (grepl("sas_uninitialized", code, fixed = TRUE))
    tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  if (is.null(exprs)) return(character())
  string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  written <- function(value) {
    if (string(value)) return(value)
    if (is.call(value) && identical(value[[1L]], quote(c))) {
      entries <- as.list(value)[-1L]
      if (length(entries) && all(vapply(entries, string, logical(1)))) return(vapply(entries, identity, ""))
    }
    NULL
  }
  seen <- new.env(parent = emptyenv())
  seen$names <- character()
  visit <- function(e) {
    if (is.call(e)) {
      head <- e[[1L]]
      name <- if (is.name(head)) as.character(head) else if (is.call(head) && length(head) == 3L &&
        is.name(head[[3L]])) as.character(head[[3L]]) else ""
      if (identical(name, "sas_uninitialized")) {
        arguments <- as.list(e)[-1L]
        labels <- names(arguments) %||% rep("", length(arguments))
        positional <- arguments[!nzchar(labels)]
        # Piped, the frame is not among the arguments and the names come first.
        value <- if ("vars" %in% labels) arguments[[match("vars", labels)]] else
          if (length(positional) >= 2L) positional[[2L]] else if (length(positional) == 1L) positional[[1L]]
        seen$names <- c(seen$names, written(value))
      }
    }
    if (is.call(e) || is.expression(e) || is.pairlist(e)) for (i in seq_along(e)) {
      if (!identical(e[[i]], quote(expr = ))) visit(e[[i]])
    }
  }
  visit(exprs)
  unknown <- unique(seen$names[!tolower(seen$names) %in% known])
  vapply(unknown, function(name) paste0(
    "unbacked_variable_name: sas_uninitialized() names ", name,
    ", which the SAS source never uses. Use it only for a variable a SAS step reads"), "", USE.NAMES = FALSE)
}
