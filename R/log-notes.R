# What SAS would write to its log as a note, kept for the report.
#
# A SAS DATA step that reads a variable no input supplies does not stop: it
# reads the variable as missing and logs "Variable X is uninitialized". The
# generated R does the same through sas_uninitialized() (R/runtime-data.R),
# which records each case where the program runs. A MERGE in which more than
# one dataset repeats a BY value does not stop either: SAS pairs the rows in
# order and logs "MERGE statement has more than one data set with repeats of
# BY values", and sas_merge() (R/runtime-sort-merge.R) records that. A
# character value longer than its variable's length is cut, mostly without a
# word in the log; sas_attrib(), sas_set() and sas_merge() count what they
# cut. This file carries those records into the run report and holds the one
# check on how sas_uninitialized() is called. Nothing here reads a dataset or
# changes a run's status.

SAS_NAME_PATTERN <- "^[A-Za-z_][A-Za-z0-9_]{0,31}$"

#' The notes generated programs recorded, one entry per program and subject
#'
#' The records come from the process that ran generated code, so only plain
#' SAS names, a known type and counts are kept.
#'
#' @param notes A list, component id to the entries sas_uninitialized(),
#'   sas_merge(), sas_set() and sas_attrib() wrote.
#' @return The same shape: one `uninitialized_variable` entry per variable
#'   with `times`, the number of places that read it, then one `merge_repeats`
#'   entry per list of BY variables with `times`, the number of merges, and
#'   `groups`, the most BY groups one of them paired in order, then one
#'   `character_truncation` entry per operation, variable and length with the
#'   counts added up and `times`, the number of statements run that the counts
#'   cover. Components without a valid entry are left out.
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
    cuts <- Filter(function(x) identical(text(x$note), "character_truncation") &&
      text(x$operation) %in% TRUNCATION_OPERATIONS && grepl(SAS_NAME_PATTERN, text(x$variable)) &&
      isTRUE(count(x$width) >= 1L) && isTRUE(count(x$values) >= 0L) && isTRUE(count(x$cut) >= 0L) &&
      isTRUE(count(x$cut) <= count(x$values)), recorded)
    key <- vapply(cuts, function(x) paste(text(x$operation), tolower(text(x$variable)), count(x$width)), "")
    truncated <- lapply(unique(key), function(name) {
      same <- cuts[key == name]
      total <- function(field) sum(vapply(same, function(x) count(x[[field]]), 0L), na.rm = TRUE)
      highest <- function(field) {
        seen <- vapply(same, function(x) count(x[[field]]), 0L)
        if (all(is.na(seen))) NA_integer_ else max(seen, na.rm = TRUE)
      }
      width <- count(same[[1L]]$width)
      declared <- highest("declared")
      times <- vapply(same, function(x) count(x$times), 0L)
      entry <- list(note = "character_truncation", operation = text(same[[1L]]$operation),
        variable = text(same[[1L]]$variable), width = width, longest = highest("longest"),
        cut = total("cut"), values = total("values"), multibyte = total("multibyte"),
        times = sum(ifelse(is.na(times) | times < 1L, 1L, times)))
      # A longer length declared by a dataset read later; absent otherwise.
      if (!is.na(declared) && declared > width) entry$declared <- declared
      entry
    })
    truncated <- Filter(function(entry) entry$cut > 0L || !is.null(entry$declared), truncated)
    if (length(variables) || length(repeats) || length(truncated)) out[[cid]] <- c(variables, repeats, truncated)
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
    if (identical(entry$note, "character_truncation")) {
      bytes <- function(n) sprintf("%d byte%s", n, if (n == 1L) "" else "s")
      cut <- counted(entry$cut) %||% 0L
      longest <- counted(entry$longest)
      several <- counted(entry$multibyte) %||% 0L
      declared <- counted(entry$declared)
      # The counts cover every statement of the kind that cut the variable
      # while the program ran; a statement that ran twice counts twice.
      times <- counted(entry$times) %||% 1L
      who <- if (identical(entry$operation, "assignment")) {
        if (times > 1L) paste(times, "assignments") else "An assignment"
      } else if (times > 1L) paste(times, entry$operation, "statements") else entry$operation
      return(paste0(cid, ": ", if (cut > 0L) {
        paste0(who, " cut ", cut, " of ", entry$values, " value", if (identical(counted(entry$values), 1L)) "" else "s",
          " of ", entry$variable, " to its length of ", bytes(entry$width), ".",
          if (!is.null(longest)) paste0(" The longest held ", bytes(longest), "."))
      } else {
        paste0(who, " read ", entry$variable, " at its length of ", bytes(entry$width), " and cut no value.")
      }, if (several > 0L) paste0(" ", several, " of the cut values held characters outside ASCII, which take more",
        " than one byte here and may take one in the SAS session: compare those."),
      if (!is.null(declared)) paste0(" A dataset read later declares a length of ", declared,
        ", for which SAS writes a warning to its log.")))
    }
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

TRUNCATION_OPERATIONS <- c("assignment", "SET", "MERGE")

TRUNCATION_NOTES_INTRODUCTION <- paste(
  "A SAS character variable keeps the length it is first given.",
  "A longer value assigned to it, or read into it by SET or MERGE, is cut to that length and the step goes on.",
  "The generated programs do the same and count what they cut; no value is shown here.",
  "They count a length in bytes of UTF-8 text, which for plain ASCII text is the count SAS uses.",
  "For other characters the encoding of the SAS session decides, and a note says when a cut value held any.",
  "A cut is not a translation error and nothing is repaired:",
  "check that the SAS program means the length it declares.")

#' The paragraphs that introduce the notes a report holds
#' @noRd
log_note_introductions <- function(notes) {
  c(if (length(log_notes_of(notes, "uninitialized_variable"))) LOG_NOTES_INTRODUCTION,
    if (length(log_notes_of(notes, "merge_repeats"))) MERGE_NOTES_INTRODUCTION,
    if (length(log_notes_of(notes, "character_truncation"))) TRUNCATION_NOTES_INTRODUCTION)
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
