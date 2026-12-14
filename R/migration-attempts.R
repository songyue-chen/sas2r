#' Migration attempts lifecycle and immutability management
#'
#' Manages isolated attempt directories, snapshots, attempt IDs, status records,
#' and immutability guarantees.

#' Generate a canonical attempt identifier
#'
#' @param kind Attempt kind (e.g. "smoke", "bundle", "program").
#' @param sequence Integer sequence number.
#' @return Formatted attempt identifier string.
#' @noRd
new_attempt_id <- function(kind, sequence) {
  if (!is.character(kind) || length(kind) != 1L || !nzchar(kind)) {
    cli::cli_abort(
      "{.arg kind} must be a non-empty string",
      class = "sas2r_invalid_argument"
    )
  }
  if (is.null(sequence) || length(sequence) != 1L || is.na(sequence) || as.integer(sequence) < 1L) {
    cli::cli_abort(
      "{.arg sequence} must be a positive integer",
      class = "sas2r_invalid_argument"
    )
  }
  sprintf("%s_attempt_%03d", kind, as.integer(sequence))
}

#' Initialize an isolated attempt directory and record
#'
#' Creates subdirectories for `bundle/`, `work/`, `outputs/`, `logs/`, and writes
#' an initial incomplete `record.json`.
#'
#' @param paths Migration paths object or output directory path.
#' @param kind Attempt kind (default "smoke").
#' @param parent_attempt_id Optional parent attempt identifier.
#' @param sequence Optional explicit sequence number.
#' @return A named list representing the initialized attempt record.
#' @noRd
init_attempt <- function(paths, kind = "smoke", parent_attempt_id = NULL, sequence = NULL) {
  if (!is.character(kind) || length(kind) != 1L || !nzchar(kind)) {
    cli::cli_abort(
      "{.arg kind} must be a non-empty string",
      class = "sas2r_invalid_argument"
    )
  }

  if (is.character(paths) && length(paths) == 1L) paths <- migration_paths(paths)
  if (!is.list(paths)) cli::cli_abort("paths must be a migration_paths object or output directory", class = "sas2r_invalid_argument")
  attempts_root <- if (identical(kind, "bundle")) paths$bundle_attempts else paths$smoke_tests
  if (is.null(attempts_root)) {
    cli::cli_abort("paths must be a migration_paths object or output directory", class = "sas2r_invalid_argument")
  }

  dir.create(attempts_root, recursive = TRUE, showWarnings = FALSE)

  if (is.null(sequence)) {
    existing <- list.dirs(attempts_root, full.names = FALSE, recursive = FALSE)
    pattern <- paste0("^", kind, "_attempt_([0-9]+)$")
    matching <- existing[grepl(pattern, existing)]
    if (length(matching) == 0L) {
      sequence <- 1L
    } else {
      nums <- as.integer(sub(pattern, "\\1", matching))
      nums <- nums[!is.na(nums)]
      sequence <- if (length(nums) > 0L) max(nums) + 1L else 1L
    }
  } else {
    if (is.na(sequence) || as.integer(sequence) < 1L) {
      cli::cli_abort(
        "{.arg sequence} must be a positive integer",
        class = "sas2r_invalid_argument"
      )
    }
    sequence <- as.integer(sequence)
  }

  attempt_id <- new_attempt_id(kind, sequence)
  attempt_dir <- file.path(attempts_root, attempt_id)
  bundle_dir <- file.path(attempt_dir, "bundle")
  work_dir <- file.path(attempt_dir, "work")
  outputs_dir <- file.path(attempt_dir, "outputs")
  logs_dir <- file.path(attempt_dir, "logs")

  dir.create(attempt_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(bundle_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(outputs_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)

  created_at <- strftime(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  record <- list(
    schema_version = MIGRATION_SCHEMA_VERSION,
    attempt_id = attempt_id,
    run_id = paths$run_id,
    kind = kind,
    sequence = sequence,
    parent_attempt_id = parent_attempt_id,
    attempt_dir = normalizePath(attempt_dir, winslash = "/", mustWork = FALSE),
    bundle_dir = normalizePath(bundle_dir, winslash = "/", mustWork = FALSE),
    work_dir = normalizePath(work_dir, winslash = "/", mustWork = FALSE),
    outputs_dir = normalizePath(outputs_dir, winslash = "/", mustWork = FALSE),
    logs_dir = normalizePath(logs_dir, winslash = "/", mustWork = FALSE),
    completed = FALSE,
    created_at = created_at
  )

  rec_path <- file.path(attempt_dir, "record.json")
  jsonlite::write_json(
    unclass(record),
    rec_path,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )

  structure(record, class = "sas2r_migration_attempt")
}

#' Complete an attempt record and mark it immutable
#'
#' Updates an attempt record with final completion status, timing, and hashes,
#' and persists it to `record.json`. A completed record cannot be modified again.
#'
#' @param record Attempt record from `init_attempt()`.
#' @param ... Additional metadata fields to merge into record.
#' @return Completed attempt record.
#' @noRd
complete_attempt <- function(record, ...) {
  if (!is.list(record) || is.null(record$attempt_id)) {
    cli::cli_abort(
      "{.arg record} must be a valid attempt record",
      class = "sas2r_invalid_argument"
    )
  }

  if (isTRUE(record$completed)) {
    cli::cli_abort(
      "Attempt {.val {record$attempt_id}} is already completed and immutable.",
      class = "sas2r_immutable_attempt"
    )
  }

  record$completed <- TRUE
  record$completed_at <- strftime(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  extra <- list(...)
  if (length(extra) > 0L) {
    for (nm in names(extra)) {
      record[[nm]] <- extra[[nm]]
    }
  }

  rec_path <- file.path(record$attempt_dir, "record.json")
  tmp_path <- file.path(record$attempt_dir, paste0("record_", substr(migration_hash(Sys.time()), 1L, 8L), ".tmp"))

  jsonlite::write_json(
    unclass(record),
    tmp_path,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
  file.rename(tmp_path, rec_path)

  structure(record, class = "sas2r_migration_attempt")
}

#' Read an attempt record from disk
#'
#' @param attempt_dir Directory path of the attempt.
#' @return Named list representing the attempt record, or NULL if not found.
#' @noRd
read_attempt_record <- function(attempt_dir) {
  if (is.null(attempt_dir) || !is.character(attempt_dir) || length(attempt_dir) != 1L) {
    return(NULL)
  }
  rec_file <- file.path(attempt_dir, "record.json")
  if (!file.exists(rec_file)) {
    return(NULL)
  }
  tryCatch(
    jsonlite::fromJSON(rec_file, simplifyVector = TRUE, simplifyDataFrame = FALSE),
    error = function(e) NULL
  )
}

#' Build a hash manifest of configured inputs
#'
#' @param project A `sas2r_project`, `sas2r_migration_state`, or directory/list.
#' @param metadata_only Use size and modification time for inexpensive smoke checks.
#' @return A named list of file hashes (or metadata) for configured input files.
#' @noRd
# The outside files read through a library that the configuration does not
# bind: members that exist and that no step of the study produces. A study
# bound only by configuration has none, and no file is looked up for it. The
# key names the libref, the file and the folder: the first folder the source
# binds the libref to gives the plain key, each further folder its number.
# `place` is where the member stands, its folder and its own name, and `path`
# the file that this resolves to; the two differ where the member is a link.
# `hashed` holds the places of the files of the configured libraries.
source_bound_input_files <- function(project, effective, lib_roots,
                                     hashed = list(place = character())) {
  none <- data.frame(key = character(), libref = character(), place = character(),
                     path = character(), stringsAsFactors = FALSE)
  lineage <- project$lineage
  if (is.null(effective) || is.null(lineage) || !"binding_id" %in% names(lineage)) return(none)
  bindings <- effective$bindings
  folder <- normalizePath(bindings$selected_path, winslash = "/", mustWork = FALSE)
  # A configured library's own folder needs no lookup: its listing holds every
  # member in it. Any other folder is looked up, and a member counts as
  # covered only when that listing holds the member's own name in its own
  # folder. Lying below a configured library is not enough, because the
  # listing leaves out names that start with a dot and the generated output
  # tree. That a link in a library points to the member's file is not enough
  # either: the link keeps its name and its content while the member moves
  # to another folder, or appears in this one, and the link is pointed after
  # it. The other way round, a member that is a link can appear, go or point
  # elsewhere while the file it pointed to stays as it was. So every name is
  # an entry of its own. A member takes the value a configured library has
  # for the same file, so the file is not hashed again for the member. Two
  # names in configured libraries for one file are each hashed.
  roots <- unlist(lib_roots, use.names = FALSE)
  outside <- !is.na(bindings$selected_path) & !folder %in% roots
  if (!any(outside)) return(none)
  found <- none
  # The members looked for, found or not: a member that is not there now is
  # in the manifest as soon as it is. `read` holds the folder and the member
  # of each read the scan sees, `named` the names it takes from elsewhere.
  watched <- list(read = character())
  rows <- lineage$role == "reads" & lineage$binding_id %in% bindings$binding_id[outside]
  if (any(rows)) {
    inputs <- tryCatch(preflight_inputs(project, effective, rows = rows), error = function(e) NULL)
    looked <- inputs[inputs$status %in% c("available", "missing", "created_if_missing") &
                       !is.na(inputs$library_path), , drop = FALSE]
    if (length(looked$library_path)) watched$read <- paste(
      normalizePath(looked$library_path, winslash = "/", mustWork = FALSE),
      tolower(sub("^[^.]+[.]", "", looked$dataset)), sep = "\r")
    inputs <- inputs[inputs$status == "available" & !is.na(inputs$path), , drop = FALSE]
    if (length(inputs$path)) found <- data.frame(
      key = paste0("libname:", tolower(sub("[.].*$", "", inputs$dataset)), "/", basename(inputs$path)),
      libref = tolower(sub("[.].*$", "", inputs$dataset)), place = entry_place(inputs$path),
      path = normalizePath(inputs$path, winslash = "/", mustWork = FALSE), stringsAsFactors = FALSE)
  }
  named <- source_named_input_files(project, effective, outside, folder)
  watched <- c(watched, attr(named, "watched"))
  finish <- function(files) {
    attr(files, "watched") <- watched
    files
  }
  found <- rbind(found, named)
  covered <- found$place %in% hashed$place
  found <- found[!duplicated(found$place) & !covered, , drop = FALSE]
  if (!nrow(found)) return(finish(none))
  # A libref the source binds to several folders can hold a member of the
  # same name in each, and the key says which folder a member stands in. The
  # number is the place of the folder's path among the paths the source binds
  # the libref to. It is taken from the text of the source alone: not from
  # the files found, and not from the folders that exist. A member that moves
  # from one of these folders to another therefore gets another key, also
  # where no second folder holds a file of its name, and also where the
  # folder it moves into was not there when the run started. A folder that
  # no binding accounts for is written out, so that no two members share a key.
  libref <- tolower(bindings$libref)
  named <- paste(libref, bindings$source_path_expression, sep = "\r")
  paths <- unique(named[!is.na(libref) & !is.na(bindings$source_path_expression)])
  position <- stats::ave(seq_along(paths), sub("\r.*$", "", paths), FUN = seq_along)
  at <- position[match(named[outside], paths)][
    match(paste(found$libref, dirname(found$place), sep = "\r"),
          paste(libref, folder, sep = "\r")[outside])]
  found$key <- paste0(found$key, ifelse(is.na(at), paste0(" @ ", dirname(found$place)),
                                        ifelse(!is.na(at) & at > 1L, paste0(" #", at), "")))
  found <- found[order(found$key, found$place, method = "radix"), , drop = FALSE]
  rownames(found) <- NULL
  finish(found)
}

# A program can name an input where the scan reads no dataset: as an argument
# of a macro call, as the default of a macro parameter, as the value of a
# macro variable. The statement that reads it then holds a macro variable, so
# the name in the source is the only trace before the programs run. Each such
# name of a source-bound library is an outside input where a folder the
# source binds that library to holds a file for it. Which of several folders
# a name refers to is not followed: looking the library up at each place a
# name stands costs more than the scan itself in a large study, and a file
# tracked without need only makes the check stricter. A name the scan saw as
# a read or a write has had its own answer, and a name with no file adds
# nothing. `outside` marks the bindings of source-bound folders and `folder`
# holds the resolved folder of every binding.
source_named_input_files <- function(project, effective, outside, folder) {
  none <- data.frame(key = character(), libref = character(), place = character(),
                     path = character(), stringsAsFactors = FALSE)
  statements <- project$statements
  bindings <- effective$bindings
  # One row per libref and folder. A LIBNAME statement comes before the reads
  # that use it in the table, so its row gives the engine.
  libref <- tolower(bindings$libref)
  rows <- which(outside & !is.na(libref) & grepl("^[a-z_][a-z0-9_]*$", libref))
  rows <- rows[!duplicated(paste(libref[rows], folder[rows], sep = "\r"))]
  if (!length(rows) || !is.data.frame(statements) || !nrow(statements)) return(none)
  pattern <- paste0("(?i)(?<![A-Za-z0-9_&.])(?:", paste(unique(libref[rows]), collapse = "|"),
                    ")[.][A-Za-z_][A-Za-z0-9_]*(?![A-Za-z0-9_&.])")
  at <- which(statements$type == "code" & grepl(pattern, statements$text, perl = TRUE))
  if (!length(at)) return(none)
  text <- statements$text[at]
  found_at <- gregexpr(pattern, text, perl = TRUE)
  names_at <- lapply(regmatches(text, found_at), tolower)
  known <- tolower(project$lineage$dataset)
  # A name can stand in a quoted string only after the first quote of its
  # statement. Only such a statement is scanned for its strings, and only for
  # a name the scan has not seen, so a large study pays for few statements.
  quote_at <- regexpr("['\"]", text)
  quoted <- vapply(seq_along(text), function(i) quote_at[[i]] > 0L &&
    any(found_at[[i]] > quote_at[[i]] & !names_at[[i]] %in% known), logical(1))
  if (any(quoted)) {
    distinct <- unique(text[quoted])
    blanked <- blank_data_strings(distinct)[match(text[quoted], distinct)]
    names_at[quoted] <- lapply(regmatches(blanked, gregexpr(pattern, blanked, perl = TRUE)), tolower)
  }
  named <- setdiff(unique(as.character(unlist(names_at))), known)
  if (!length(named)) return(none)
  # The names and the folders they are looked up in go back with the files:
  # a named member is looked for in each of them, with a file there or not.
  finish <- function(files) {
    attr(files, "watched") <- list(named = named, libref = libref[rows], folder = folder[rows])
    files
  }
  listings <- new.env(parent = emptyenv())
  list_once <- function(path) {
    if (is.null(listings[[path]])) {
      files <- list.files(path, full.names = TRUE)
      listings[[path]] <- files[!dir.exists(files)]
    }
    listings[[path]]
  }
  # A folder can hold a member only where one of its files has the member's
  # name before the extension. One libref bound to many folders would
  # otherwise cost a lookup for every pair of a name and a folder, and almost
  # all of those find nothing. Which file stands for a member stays with the
  # lookup itself.
  named_lib <- sub("[.].*$", "", named)
  named_member <- sub("^[^.]+[.]", "", named)
  # A folder of a libref that no name refers to is not listed at all.
  rows <- rows[libref[rows] %in% named_lib]
  pairs <- do.call(rbind, lapply(seq_along(rows), function(j) {
    stems <- tolower(sub("[.][^.]*$", "", basename(list_once(folder[rows[[j]]]))))
    held <- which(named_lib == libref[rows[[j]]] & named_member %in% stems)
    data.frame(name = held, row = rep(j, length(held)))
  }))
  pairs <- pairs[order(pairs$name, pairs$row), , drop = FALSE]
  if (!nrow(pairs)) return(finish(none))
  engine <- vapply(rows, function(i) binding_read_engine(bindings[i, ], effective$seed), character(1))
  paths <- vapply(seq_len(nrow(pairs)), function(k) {
    j <- pairs$row[[k]]
    hit <- tryCatch(sas2r_lib_member_file(list(read_path = folder[rows[[j]]], engine = engine[[j]]),
      named_member[[pairs$name[[k]]]], list_files = list_once), error = function(e) NULL)
    hit$path %||% NA_character_
  }, character(1))
  if (all(is.na(paths))) return(finish(none))
  held <- !is.na(paths)
  finish(data.frame(key = paste0("libname:", named_lib[pairs$name[held]], "/", basename(paths[held])),
    libref = named_lib[pairs$name[held]], place = entry_place(paths[held]),
    path = normalizePath(paths[held], winslash = "/", mustWork = FALSE), stringsAsFactors = FALSE))
}

# Where the folder of a library leads that the source binds through a link.
# A LIBNAME statement names a path, and every member of the library stands in
# the folder that path leads to. Where a part of the path is a link, the link
# can be pointed at another folder while every name the manifest holds for
# the library keeps its content. The names then stand in another folder, and
# a program that reaches the folder they left, or the one they came to, in
# another way finds a member gone or a member new. So the manifest holds the
# folder such a path leads to, and pointing the link elsewhere is a change,
# also where the other folder has the same files. A path with no link in it
# leads where the source says and has no entry. The key numbers the paths of
# a libref as the key of a member does.
#
# R reads the target of a symbolic link on Unix-alikes, and there each part
# of the path is asked whether it is a link. On Windows `Sys.readlink()`
# answers "" for every path, also for a link and for a junction, while
# `normalizePath()` follows both. There a path passes through a link when it
# leads to another folder than its text reads.
INPUT_FOLDER_LEADS_TO <- "leads to"
links_are_readable <- function() .Platform$OS.type != "windows"

# A path as its text reads, with no look at the file system: one kind of
# separator, no `.` part, no doubled separator, and each `..` taken with the
# part before it. A backslash separates on Windows and is part of a name
# elsewhere.
path_as_written <- function(path, windows = .Platform$OS.type == "windows") {
  if (windows) path <- chartr("\\", "/", path)
  start_of <- if (windows) "^(//[^/]+/[^/]+|[A-Za-z]:)?/*" else "^/*"
  vapply(path, function(one) {
    if (is.na(one)) return(NA_character_)
    start <- regmatches(one, regexpr(start_of, one))
    kept <- character()
    for (part in strsplit(substring(one, nchar(start) + 1L), "/+")[[1L]]) {
      if (part == "..") kept <- utils::head(kept, -1L)
      else if (nzchar(part) && part != ".") kept <- c(kept, part)
    }
    paste0(sub("/+$", "/", start), paste(kept, collapse = "/"))
  }, character(1), USE.NAMES = FALSE)
}
source_library_folder_links <- function(bindings, project_root) {
  libref <- tolower(bindings$libref)
  named <- paste(libref, bindings$source_path_expression, sep = "\r")
  paths <- unique(named[!is.na(libref) & !is.na(bindings$source_path_expression)])
  if (!length(paths)) return(list())
  position <- stats::ave(seq_along(paths), sub("\r.*$", "", paths), FUN = seq_along)
  written <- sub("^[^\r]*\r", "", paths)
  # A relative path starts at the project root, as it does where the library
  # is bound. A path that holds a macro variable or a macro call names no
  # folder before SAS expands it, and neither does a relative path without a
  # root. A slash at the end is dropped: with it, a last part that is a link
  # reads as the folder it leads to.
  rooted <- is.character(project_root) && length(project_root) == 1L && !is.na(project_root)
  full <- ifelse(is_abs_path(written), written,
                 if (rooted) file.path(project_root, written) else NA_character_)
  full <- sub("(?<=[^/\\\\])[/\\\\]+$", "", full, perl = TRUE)
  through_link <- !is.na(full) & !grepl("[&%]", written)
  concrete <- full[through_link]
  through_link[through_link] <- if (links_are_readable()) {
    vapply(concrete, function(path) {
      parts <- path
      while (!identical(dirname(parts[[1L]]), parts[[1L]])) parts <- c(dirname(parts[[1L]]), parts)
      # The target of a path that is not there is missing, not empty.
      target <- Sys.readlink(parts)
      any(!is.na(target) & nzchar(target))
    }, logical(1), USE.NAMES = FALSE)
  } else {
    # Both sides are read the same way, so a folder that is not there yet,
    # which is handed back as it was given, is no link.
    path_as_written(normalizePath(concrete, winslash = "/", mustWork = FALSE)) !=
      path_as_written(concrete)
  }
  if (!any(through_link)) return(list())
  keys <- paste0("libname:", sub("\r.*$", "", paths), " folder",
                 ifelse(position > 1L, paste0(" #", position), ""))[through_link]
  leads <- paste(INPUT_FOLDER_LEADS_TO,
                 normalizePath(full[through_link], winslash = "/", mustWork = FALSE))
  stats::setNames(as.list(leads), keys)[order(keys, method = "radix")]
}

# Where a file stands: the folder as it resolves, and the file's own name. A
# link is a name in its folder whatever it points to, so the name is kept as
# it is and only the folder is resolved.
entry_place <- function(paths) {
  paths <- as.character(paths)
  if (!length(paths)) return(character())
  folders <- dirname(paths)
  distinct <- unique(folders)
  paste0(normalizePath(distinct, winslash = "/", mustWork = FALSE)[match(folders, distinct)],
         "/", basename(paths))
}

# What the manifest holds for a name whose content is not tracked: a link to
# nothing, or a link in a configured library to a generated file.
INPUT_PRESENT_ONLY <- "present; content not tracked"

# The statements with the contents of their quoted strings blanked. A quoted
# string is data, so a name in it names no input. A statement is left as it
# stands where SAS takes a string as a dataset name or as code: the dataset
# of a hash object, OPEN(), EXIST(), CALL SYMPUT, CALL SYMPUTX and CALL
# EXECUTE. The scan reads no dataset there, so the string is the only trace
# of the input. For EXIST() the run leaves no trace either: a test that a
# member is there reads no file, and a member that has gone has none to read.
blank_data_strings <- function(text) {
  blanked <- vapply(text, mask_strings, "", USE.NAMES = FALSE)
  taken <- grepl("(?i)\\b(?:dataset\\s*:|(?:open|exist)\\s*\\(|call\\s+symputx?\\s*\\(|call\\s+execute\\s*\\()",
                 blanked, perl = TRUE)
  blanked[taken] <- text[taken]
  blanked
}

input_hash_manifest <- function(project, metadata_only = FALSE) {
  input_manifest_scan(project, metadata_only)$manifest
}

# The manifest and, beside it, the files it holds: each by the place where
# its name stands and by the path that resolves to. The two differ for a
# link, which is a member of its own beside the file it points to. A run
# compares the files its programs read with these. `covered` says what else
# a later scan would notice: every file below a configured library (`roots`),
# outside the generated output (`excluded`), each member the source names in
# a library it binds (`watched`), and the names that are tracked as being
# there without their content (`present`).
input_manifest_scan <- function(project, metadata_only = FALSE) {
  if (is.null(project)) return(list(manifest = list(), files = character()))

  # Extract project if state was passed
  p <- if (is.list(project) && !is.null(project[["project", exact = TRUE]])) project[["project", exact = TRUE]] else project

  # Extract library roots
  lib_roots <- list()
  eff <- NULL
  if (inherits(p, "sas2r_project") && !is.null(p$libref_registry)) {
    eff <- tryCatch(effective_librefs(p), error = function(e) NULL)
    if (!is.null(eff) && !is.null(eff$seed)) {
      for (nm in names(eff$seed)) {
        if (tolower(nm) == "work") next
        entry <- eff$seed[[nm]]
        pth <- entry$path %||% entry$read_path
        if (!is.null(pth) && nzchar(pth) && dir.exists(pth)) {
          lib_roots[[tolower(nm)]] <- normalizePath(pth, winslash = "/", mustWork = FALSE)
        }
      }
    }
  }

  if (length(lib_roots) == 0L && is.list(p)) {
    cfg_libs <- p$config$libraries %||% p$libraries %||% list()
    for (nm in names(cfg_libs)) {
      if (tolower(nm) == "work") next
      entry <- cfg_libs[[nm]]
      pth <- if (is.character(entry)) entry else (entry$path %||% entry$read_path)
      if (!is.null(pth) && nzchar(pth) && dir.exists(pth)) {
        lib_roots[[tolower(nm)]] <- normalizePath(pth, winslash = "/", mustWork = FALSE)
      }
    }
  }

  excluded <- normalizePath(if (is.list(p)) p$input_manifest_exclude %||% character() else character(), winslash = "/", mustWork = FALSE)
  # A generated output tree may sit below a library, but cannot contain the
  # library itself: excluding that tree would erase all source evidence.
  for (root in lib_roots) if (length(excluded) && any(root == excluded | startsWith(root, paste0(excluded, "/"))))
    cli::cli_abort("Input library {.path {root}} lies inside the generated output root; choose a separate output directory", class = "sas2r_config_error")
  manifest <- list()
  in_output <- function(paths) {
    inside <- logical(length(paths))
    for (exclude in excluded)
      inside <- inside | paths == exclude | startsWith(paths, paste0(exclude, "/"))
    inside
  }
  # A name whose content is not tracked: a link to nothing, or a link to a
  # generated file. That the name is there is tracked, since a test for the
  # member or a listing of its folder rests on it.
  # A file that went between the listing and this look is no link: for a
  # path that is not there the target is missing, not empty.
  link_to_nothing <- function(path) {
    target <- Sys.readlink(path)
    !is.na(target) && nzchar(target)
  }
  present <- character()
  # The files hashed for the configured libraries: the place of each, the
  # file it resolves to and its key, kept per library so that a large library
  # costs no repeated copying.
  hashed <- list()
  for (lib in names(lib_roots)) {
    root <- lib_roots[[lib]]
    files <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = FALSE)
    files <- sort(files, method = "radix")
    # Roots are canonical, so ordinary generated paths can be excluded without
    # touching files that parallel workers may already have removed.
    for (exclude in excluded)
      files <- files[files != exclude & !startsWith(files, paste0(exclude, "/"))]
    resolved <- normalizePath(files, winslash = "/", mustWork = FALSE)
    place <- entry_place(files)
    keys <- paste0(lib, "/", substring(files, nchar(root) + 2L))
    generated <- in_output(resolved)
    # An entry below a folder that is a link has its name in the library and
    # another in the folder it stands in. The library holds only the first,
    # whether it tracks the content or only that the entry is there: a
    # member of that folder can move or appear while the link is pointed
    # after it.
    below_link <- dirname(files) != dirname(place)
    entry <- ifelse(below_link, files, place)
    kept <- logical(length(files))
    for (i in seq_along(files)) {
      f <- files[[i]]
      info <- file.info(f)
      if (isTRUE(info$isdir)) next
      if (is.na(info$isdir) || generated[[i]]) {
        # A folder that itself resolves into the generated output holds
        # generated files under another name, and stays left out.
        if ((generated[[i]] || link_to_nothing(f)) && !in_output(dirname(place[[i]]))) {
          manifest[[keys[[i]]]] <- INPUT_PRESENT_ONLY
          present <- c(present, entry[[i]])
        }
        next
      }
      h <- if (metadata_only) list(size = info$size, mtime = as.numeric(info$mtime)) else
        tryCatch(as.character(cli::hash_file_sha256(f)), error = function(e) "")
      manifest[[keys[[i]]]] <- h
      kept[[i]] <- TRUE
    }
    hashed[[lib]] <- list(place = entry[kept], file = resolved[kept], key = keys[kept])
  }
  hashed <- list(place = unlist(lapply(hashed, `[[`, "place"), use.names = FALSE),
                 file = unlist(lapply(hashed, `[[`, "file"), use.names = FALSE),
                 key = unlist(lapply(hashed, `[[`, "key"), use.names = FALSE))

  # A LIBNAME in the SAS source binds input files as well. The files of a
  # configured library are listed above. For a library bound to another
  # folder, only the members the programs read are listed, and only those
  # whose own name the listing above does not hold: the statement can name a
  # folder far larger than the study.
  members <- source_bound_input_files(p, eff, lib_roots, hashed)
  # The folder each of these libraries leads to, where the source reaches it
  # through a link.
  if (!is.null(eff)) manifest <- c(manifest,
    source_library_folder_links(eff$bindings, p$libref_registry$project_root))
  # Generated files are left out of the manifest, so an outside input inside
  # the generated output root would be left out with them. That is refused,
  # as it is for a configured library.
  inside <- in_output(members$path)
  if (any(inside))
    cli::cli_abort(paste("Input file {.path {members$path[inside][[1L]]}}, read through a LIBNAME",
      "statement in the SAS source, lies inside the generated output root;",
      "choose a separate output directory"), class = "sas2r_config_error")
  # A member takes the value a library or another member has for the same
  # file, whichever of them is the link, and is not hashed again. The
  # listing of the configured libraries above hashes each of its entries.
  values <- new.env(parent = emptyenv())
  in_library <- match(members$path, hashed$file)
  held <- logical(nrow(members))
  for (i in seq_len(nrow(members))) {
    path <- members$path[i]
    info <- file.info(path)
    if (isTRUE(info$isdir)) next
    if (is.na(info$isdir)) {
      if (link_to_nothing(members$place[i])) {
        manifest[[members$key[i]]] <- INPUT_PRESENT_ONLY
        present <- c(present, members$place[i])
      }
      next
    }
    if (!is.na(in_library[[i]])) values[[path]] <- manifest[[hashed$key[[in_library[[i]]]]]]
    if (is.null(values[[path]])) values[[path]] <- if (metadata_only)
      list(size = info$size, mtime = as.numeric(info$mtime)) else
      tryCatch(as.character(cli::hash_file_sha256(path)), error = function(e) "")
    manifest[[members$key[i]]] <- values[[path]]
    held[[i]] <- TRUE
  }

  # The names whose content is tracked. The file a link points to is not
  # among them for that reason alone: under its own name in its own folder it
  # can appear or go while the link, pointed after it, stays as it was.
  list(manifest = manifest,
       files = unique(c(hashed$place, members$place[held])),
       covered = list(roots = unlist(lib_roots, use.names = FALSE), excluded = excluded,
                      watched = attr(members, "watched"), present = present))
}

# What a run tested for or listed, without reading it, where nothing would
# notice a change. lib_exists() notes the file it found and each folder it
# searched before that did not hold the member; lib_members() notes the
# folders it listed. A file found is judged at the place of its name, as a
# file read is: a link is a member of its own, whatever it points to. A
# member that was not there is covered where its folder is listed in full,
# as every folder of a configured library is apart from the hidden ones, or
# where the source names the member for that folder, so that the manifest
# takes the file in once it is there. A listing rests on every member of
# its folder, so only a folder listed in full covers it. The place is given
# as the file, as the member's place in its folder, or as the folder.
untracked_presence_tests <- function(tested, scan, attempt_dir) {
  tested <- unique(as.character(unlist(tested, use.names = FALSE)))
  if (!length(tested)) return(character())
  parts <- strsplit(tested, "\t", fixed = TRUE)
  kind <- vapply(parts, `[[`, character(1), 1L)
  member <- tolower(vapply(parts, `[[`, character(1), 2L))
  noted <- vapply(parts, function(part) paste(part[-(1:2)], collapse = "\t"), character(1))
  resolved <- normalizePath(noted, winslash = "/", mustWork = FALSE)
  # A file found is judged at the place of its name, a folder as it resolves.
  at <- ifelse(kind == "found", entry_place(noted), resolved)
  below <- function(paths, folders) vapply(paths, function(path) {
    any(path == folders | startsWith(path, paste0(folders, "/")))
  }, logical(1), USE.NAMES = FALSE)
  attempt_dir <- normalizePath(attempt_dir, winslash = "/", mustWork = FALSE)
  own <- below(at, attempt_dir) & below(resolved, attempt_dir)
  covered <- scan$covered
  listed_in_full <- !below(at, covered$excluded) & vapply(at, function(folder) {
    inside <- covered$roots[folder == covered$roots | startsWith(folder, paste0(covered$roots, "/"))]
    length(inside) > 0L && any(!grepl("(^|/)[.]", substring(folder, nchar(inside) + 2L)))
  }, logical(1), USE.NAMES = FALSE)
  watched <- covered$watched
  named_here <- vapply(seq_along(at), function(i) {
    any(paste0(watched$libref[watched$folder == at[[i]]], ".", member[[i]]) %in% watched$named)
  }, logical(1))
  # A test needs the name to be tracked, with its content or without.
  noticed <- ifelse(kind == "found", at %in% c(scan$files, covered$present),
    listed_in_full | (kind == "absent" & (paste(at, member, sep = "\r") %in% watched$read | named_here)))
  unique(ifelse(kind == "absent", paste0(at, "/", member), at)[!own & !noticed])
}

# The files a run read that it did not write itself and that the input
# manifest does not hold. A change to such a file during the run would go
# unnoticed, so a run that read one is not accepted as it stands. Every write
# of a run is redirected below its attempt directory, and only a file there is
# the run's own: the output root also holds what earlier runs saved, and a
# write folder the generated code names for itself can be any folder.
untracked_input_reads <- function(read, tracked, attempt_dir) {
  read <- as.character(unlist(read, use.names = FALSE))
  read <- read[!is.na(read) & nzchar(read)]
  if (!length(read)) return(character())
  # A file is judged at the place of its name. A member that is a link is
  # tracked only where the manifest holds the link itself: the file it
  # points to can be tracked while the link appears, goes or moves.
  place <- unique(entry_place(read))
  attempt_dir <- normalizePath(as.character(unlist(attempt_dir, use.names = FALSE)),
                               winslash = "/", mustWork = FALSE)
  inside <- function(paths) startsWith(paths, paste0(attempt_dir[1L], "/"))
  own <- length(attempt_dir) == 1L &
    inside(place) & inside(normalizePath(place, winslash = "/", mustWork = FALSE))
  setdiff(place[!own], tracked)
}

# What the report says about them. A library inside the output directory is
# refused when it is bound in the configuration, so for a file there the
# advice starts with the output directory. That holds for a link to a file
# there as well, wherever the link itself stands.
untracked_input_note <- function(untracked, output_root) {
  if (!length(untracked)) return(NULL)
  root <- normalizePath(output_root %||% "", winslash = "/", mustWork = FALSE)
  inside <- nzchar(root) & (startsWith(untracked, paste0(root, "/")) |
    startsWith(normalizePath(untracked, winslash = "/", mustWork = FALSE), paste0(root, "/")))
  paste0("untracked_input: ", paste(untracked, collapse = ", "),
    ". The programs read this input, tested whether it is there or listed its folder, and it ",
    "was not tracked for changes, so a change to it during the run would not have been noticed. ",
    if (any(inside)) paste0("No file inside the output directory is tracked",
      if (!all(inside)) paste0(" (", paste(untracked[inside], collapse = ", "), ")"),
      ": choose a separate output directory, then bind the library of the input in the ",
      "configuration to have every file in it tracked.")
    else "Bind its library in the configuration to have every file in it tracked.")
}

# Explicit roots prevent smoke work and bundle finalization sharing a directory.
migration_attempt_dirs <- function(paths) {
  roots <- c(paths$bundle_attempts, paths$smoke_tests)
  dirs <- unlist(lapply(roots, function(root) {
    if (!dir.exists(root)) return(character())
    list.dirs(root, recursive = FALSE, full.names = TRUE)
  }), use.names = FALSE)
  dirs[grepl("^[a-z]+_attempt_[0-9]+$", basename(dirs))]
}

#' @param state Migration state object.
#' @param attempt Initialized attempt record or attempt directory path.
#' @return The canonical path to the populated attempt bundle directory.
#' @noRd
snapshot_selected_bundle <- function(state, attempt) {
  if (is.null(state)) {
    cli::cli_abort("{.arg state} must be provided", class = "sas2r_invalid_argument")
  }
  if (is.null(attempt)) {
    cli::cli_abort("{.arg attempt} must be provided", class = "sas2r_invalid_argument")
  }

  attempt_dir <- if (is.list(attempt)) attempt$attempt_dir else normalizePath(attempt, winslash = "/", mustWork = FALSE)
  bundle_dir <- file.path(attempt_dir, "bundle")
  dir.create(bundle_dir, recursive = TRUE, showWarnings = FALSE)

  # 1. Runtime helpers
  if (!is.null(state$runtime) && !is.null(state$runtime$helpers) && file.exists(state$runtime$helpers)) {
    file.copy(state$runtime$helpers, file.path(bundle_dir, "sas2r-helpers.R"), overwrite = TRUE)
  } else if (!is.null(state$paths) && file.exists(file.path(state$paths$state, "sas2r-helpers.R"))) {
    file.copy(file.path(state$paths$state, "sas2r-helpers.R"), file.path(bundle_dir, "sas2r-helpers.R"), overwrite = TRUE)
  } else {
    write_helpers(bundle_dir)
  }

  # 2. Formats
  if (!is.null(state$project) && inherits(state$project, "sas2r_project")) {
    fcat <- tryCatch(compile_format_catalog(state$project), error = function(e) list(catalog = list()))
    if (!is.null(fcat$catalog)) {
      # The dates the selected programs declare where they write datasets,
      # so a program of this bundle run on its own reads them back as numbers.
      write_formats(fcat$catalog, bundle_dir,
        output_date_registry(lapply(state$selected_revisions, revision_code)))
    } else {
      writeLines(c("# sas2r: no format catalog definitions", ""), file.path(bundle_dir, "_sas2r_formats.R"))
    }
  } else {
    writeLines(c("# sas2r: no format catalog definitions", ""), file.path(bundle_dir, "_sas2r_formats.R"))
  }

  # 3. Attempt registry with copy-on-write mapping
  if (!is.null(state$project)) {
    lib_map <- build_attempt_library_map(state$project, attempt_dir)
    write_autoexec(state$project, bundle_dir, library_map = lib_map, output_root = attempt_dir)
    for (libref in names(lib_map)) {
      w_dir <- lib_map[[libref]]$write_path
      if (!is.null(w_dir) && nzchar(w_dir)) {
        dir.create(w_dir, recursive = TRUE, showWarnings = FALSE)
      }
    }
  } else {
    work_dir <- file.path(attempt_dir, "work")
    write_autoexec(NULL, bundle_dir, library_map = list(
      work = list(read_path = work_dir, write_path = work_dir, engine = "rds", write = "rds")))
  }

  # 4. Active generated programs and contracts
  if (!is.null(state$selected_revisions) && length(state$selected_revisions) > 0L) {
    for (cid in names(state$selected_revisions)) {
      rev <- state$selected_revisions[[cid]]
      rel_name <- rev$staged_file %||% rev$contract$staged_file %||% paste0(cid, ".R")
      dest_path <- file.path(bundle_dir, rel_name)
      dir.create(dirname(dest_path), recursive = TRUE, showWarnings = FALSE)

      code_str <- rev$r_code %||% rev$assembled_r %||% rev$code
      if (is.null(code_str) && !is.null(rev$r_path) && file.exists(rev$r_path)) {
        code_str <- paste(readLines(rev$r_path, warn = FALSE), collapse = "\n")
      }
      if (!is.null(code_str)) {
        writeLines(code_str, dest_path)
      }

      if (!is.null(rev$contract$macro_contract) && startsWith(rel_name, "R/macros/")) {
        emit_macro_artifacts(list(code = code_str, macro_contract = rev$contract$macro_contract,
                                  llm_authored = "llm_authored" %in% rev$contract$flags),
                             rev$contract$macro_contract$name, bundle_dir)
      }
      if (!is.null(rev$contract)) {
        contract_dest <- file.path(bundle_dir, paste0(cid, ".contract.json"))
        atomic_write_json(rev$contract, contract_dest)
      }
    }
  }

  write_bundle_entrypoint(state, bundle_dir)
  normalizePath(bundle_dir, winslash = "/", mustWork = FALSE)
}

#' Resume migration attempts from on-disk attempt records
#'
#' Discovers and reuses only completed attempt records whose bindings match
#' the current run binding. Interrupted or incomplete attempts are excluded.
#'
#' @param paths Migration paths object or output directory path.
#' @param run_binding Current run binding definition or hash list.
#' @return A named list containing `paths`, `reusable_attempt_ids`, `incomplete_attempt_ids`,
#'   `completed_attempts`, and `latest_completed`.
#' @noRd
resume_migration_attempts <- function(paths, run_binding = NULL) {
  if (is.character(paths) && length(paths) == 1L) paths <- migration_paths(paths)
  attempt_dirs <- migration_attempt_dirs(paths)

  reusable_ids <- character()
  incomplete_ids <- character()
  completed_list <- list()
  latest_completed <- NULL
  max_seq <- -1L

  for (adir in attempt_dirs) {
    aid <- basename(adir)
    rec <- read_attempt_record(adir)
    if (is.null(rec) || !isTRUE(rec$completed)) {
      incomplete_ids <- c(incomplete_ids, aid)
      next
    }

    binding_matches <- TRUE
    if (!is.null(run_binding) && !is.null(rec$run_binding) && length(rec$run_binding) > 0L) {
      if (is.character(run_binding) && is.character(rec$run_binding)) {
        binding_matches <- identical(run_binding, rec$run_binding)
      } else if (is.list(run_binding) && is.list(rec$run_binding)) {
        h1 <- migration_hash(run_binding)
        h2 <- migration_hash(rec$run_binding)
        binding_matches <- identical(h1, h2)
      }
    }

    if (!binding_matches) {
      next
    }

    reusable_ids <- c(reusable_ids, aid)
    completed_list[[aid]] <- rec

    seq_num <- as.integer(rec$sequence %||% 0L)
    if (seq_num > max_seq) {
      max_seq <- seq_num
      latest_completed <- rec
    }
  }

  list(
    paths = paths,
    reusable_attempt_ids = reusable_ids,
    incomplete_attempt_ids = incomplete_ids,
    completed_attempts = completed_list,
    latest_completed = latest_completed
  )
}

#' Select a non-regressive candidate attempt as authoritative
#'
#' Checks status ranking and target-by-target assessment to ensure candidate does not
#' regress compared to any previously selected attempt, then atomically writes
#' `selected.json`.
#'
#' @param paths Migration paths object or output directory path.
#' @param candidate Completed attempt record.
#' @param assessment Assessment or bundle status record.
#' @param previous Optional previous selected attempt record.
#' @return Selection record.
#' @noRd
select_attempt <- function(paths, candidate, assessment, previous = NULL) {
  if (!is.list(candidate) || is.null(candidate$attempt_id)) {
    cli::cli_abort("{.arg candidate} must be a valid attempt record", class = "sas2r_invalid_argument")
  }
  if (!isTRUE(candidate$completed)) {
    cli::cli_abort(
      "Cannot select incomplete attempt {.val {candidate$attempt_id}}",
      class = "sas2r_incomplete_attempt"
    )
  }

  status_str <- if (is.list(assessment)) (assessment$status %||% "blocked") else as.character(assessment)

  sel_path <- if (is.list(paths) && !is.null(paths$selected)) {
    paths$selected
  } else if (is.character(paths) && length(paths) == 1L) {
    file.path(paths, ".sas2r", "selected.json")
  } else {
    cli::cli_abort("{.arg paths} must be a migration_paths object or directory path", class = "sas2r_invalid_argument")
  }

  prev_rec <- previous
  if (is.null(prev_rec) && file.exists(sel_path)) {
    prev_rec <- tryCatch(
      jsonlite::fromJSON(sel_path, simplifyVector = TRUE, simplifyDataFrame = FALSE),
      error = function(e) NULL
    )
  }

  if (!is.null(candidate$run_id) && !identical(prev_rec$run_id, candidate$run_id)) prev_rec <- NULL
  if (!is.null(prev_rec)) {
    reasons <- source_history_regressions(prev_rec$assessment$evidence_histories,
                                           assessment$evidence_histories)
    if (length(reasons)) cli::cli_abort(paste(reasons, collapse = "; "),
                                       class = "sas2r_regressive_selection")

    if ((isTRUE(prev_rec$execution_passed) && !isTRUE(candidate$passed)) ||
        (identical(candidate$execution_order, prev_rec$execution_order) &&
         length(setdiff(prev_rec$executed_component_ids, candidate$executed_component_ids)) > 0L)) {
      cli::cli_abort("Candidate attempt lost previously completed program execution",
                     class = "sas2r_regressive_selection")
    }

    components <- unchanged_source_components(prev_rec$assessment$evidence_histories,
                                               assessment$evidence_histories)
    targets <- comparable_output_targets(prev_rec$assessment, assessment, components)
    lost <- setdiff(passed_output_checks(prev_rec$assessment, targets), passed_output_checks(assessment, targets))
    lost_population <- setdiff(passed_population_checks(prev_rec, components), passed_population_checks(candidate, components))
    if (length(lost) || length(lost_population)) {
      cli::cli_abort(paste("Candidate lost established non-reference checks:",
        paste(c(lost, lost_population), collapse = ", ")), class = "sas2r_regressive_selection")
    }

  }

  sel_rec <- list(
    schema_version = MIGRATION_SCHEMA_VERSION,
    attempt_id = candidate$attempt_id,
    run_id = candidate$run_id,
    selected_at = strftime(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    status = status_str,
    assessment = assessment,
    attempt_dir = candidate$attempt_dir,
    outputs_dir = candidate$outputs_dir,
    output_dirs = candidate$output_dirs %||% list(),
    output_hashes = candidate$output_hashes %||% list(),
    execution_order = candidate$execution_order,
    execution_passed = isTRUE(candidate$passed),
    population_checks = candidate$population_checks %||% list(),
    log_notes = candidate$log_notes %||% list(),
    executed_component_ids = candidate$executed_component_ids %||% character()
  )

  dir.create(dirname(sel_path), recursive = TRUE, showWarnings = FALSE)
  atomic_write_json(sel_rec, sel_path)

  structure(sel_rec, class = "sas2r_selected_attempt")
}

#' Prune work and outputs from rejected attempts
#'
#' Removes `work/` and `outputs/` directories of non-selected attempts while
#' preserving code snapshots, logs, patches, assessments, hashes, and usage.
#'
#' @param paths Migration paths object or output directory path.
#' @param keep_raw Logical indicating if raw candidate outputs should be kept.
#' @return A named list reporting `selected_attempt_id`, `pruned_attempts`, and `removed_paths`.
#' @noRd
prune_rejected_attempt_outputs <- function(paths, keep_raw = FALSE) {
  sel_path <- if (is.list(paths) && !is.null(paths$selected)) {
    paths$selected
  } else if (is.character(paths) && length(paths) == 1L) {
    file.path(paths, ".sas2r", "selected.json")
  } else {
    cli::cli_abort("{.arg paths} must be a migration_paths object or directory path", class = "sas2r_invalid_argument")
  }

  if (!file.exists(sel_path)) {
    return(list(
      selected_attempt_id = NULL,
      pruned_attempts = character(),
      removed_paths = character()
    ))
  }

  sel <- tryCatch(
    jsonlite::fromJSON(sel_path, simplifyVector = TRUE, simplifyDataFrame = FALSE),
    error = function(e) NULL
  )
  selected_id <- sel$attempt_id

  if (is.character(paths) && length(paths) == 1L) paths <- migration_paths(paths)
  attempt_dirs <- migration_attempt_dirs(paths)

  pruned_attempts <- character()
  removed_paths <- character()

  for (adir in attempt_dirs) {
    aid <- basename(adir)
    if (identical(aid, selected_id)) next

    subdirs <- list.dirs(adir, full.names = TRUE, recursive = FALSE)
    for (sd in subdirs) {
      s_name <- basename(sd)
      if (s_name %in% c("bundle", "logs")) next
      if (isTRUE(keep_raw) && !s_name %in% c("work", "outputs")) next

      unlink(sd, recursive = TRUE, force = TRUE)
      removed_paths <- c(removed_paths, sd)
    }
    pruned_attempts <- c(pruned_attempts, aid)
  }

  list(
    selected_attempt_id = selected_id,
    pruned_attempts = pruned_attempts,
    removed_paths = removed_paths
  )
}
