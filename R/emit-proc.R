#' Emit R code for a PROC SORT step
#'
#' Translates a SAS `proc sort` step into a `sas_sort()` call with library I/O,
#' optional descending sort variables, `NODUPKEY` as `nodupkey = TRUE`, and
#' `NODUP` as `dplyr::distinct()`.
#'
#' @param stmts A tibble of statements corresponding to a single `proc_step` unit.
#' @return A list with elements `code` (character), `stmt_map` (integer), and `flags` (character).
#' @noRd
emit_proc_sort <- function(stmts) {
  code_rows <- stmts[stmts$type == "code", ]
  proc <- code_rows$text[code_rows$first_token == "proc"][1]
  reject <- function(flag) list(code = NA_character_, stmt_map = as.integer(code_rows$stmt_id), flags = flag)
  if (!all(code_rows$first_token %in% c("proc", "by", "run", "quit")))
    return(reject("sort_body_deferred"))
  if (grepl("(", proc, fixed = TRUE)) return(reject("sort_dataset_options"))
  if (!proc_options_supported(proc, "sort", c("data", "out"), c("nodupkey", "equals")))
    return(reject("sort_options_deferred"))
  data_in <- eq_captures(proc, "data")
  out <- eq_captures(proc, "out")
  has_nodupkey <- grepl("\\bnodupkey\\b", proc, ignore.case = TRUE)
  has_nodup <- grepl("\\bnodup(recs)?\\b", proc, ignore.case = TRUE) && !has_nodupkey
  by_txt <- code_rows$text[code_rows$first_token == "by"][1]

  if (!length(data_in) || !nzchar(data_in[1])) {
    return(list(code = NA_character_,
                stmt_map = as.integer(code_rows$stmt_id),
                flags = "sort_missing_data"))
  }

  # eq_captures() reads data=x and ignores a trailing (where=/keep=/rename=)
  # group, so options would be dropped without a trace. Refuse until modeled.
  if (grepl("\\(", proc)) {
    return(list(code = NA_character_,
                stmt_map = as.integer(code_rows$stmt_id),
                flags = "sort_dataset_options"))
  }

  if (is.na(by_txt) || !nzchar(trimws(by_txt))) {
    return(list(code = NA_character_,
                stmt_map = as.integer(code_rows$stmt_id),
                flags = "sort_missing_by"))
  }

  toks <- strsplit(trimws(sub("^by\\s+", "", by_txt, ignore.case = TRUE)), "\\s+")[[1]]
  desc_next <- tolower(toks) == "descending"
  by <- tolower(toks[!desc_next])

  if (length(by) == 0L) {
    return(list(code = NA_character_,
                stmt_map = as.integer(code_rows$stmt_id),
                flags = "sort_missing_by"))
  }

  if (!deterministic_names(by)) return(reject("sort_invalid_by"))
  desc_indices <- which(desc_next) + 1L
  desc_indices <- desc_indices[desc_indices <= length(toks)]
  descending <- tolower(toks[desc_indices])
  descending <- descending[!is.na(descending) & nzchar(descending)]

  src <- split_ds(norm_ds(data_in[1]))
  target <- if (length(out) && nzchar(out[1])) split_ds(norm_ds(out[1])) else src

  # NODUPKEY is part of the sort call: sas_sort() compares BY values the way
  # SAS does, which dplyr::distinct() does not for padded character values,
  # blank against missing, or special missing values.
  code <- sprintf('%s <- sas_sort(sas2r_fold_names(lib_read("%s", "%s")), by = c(%s)%s%s)',
                  target[["member"]], src[["lib"]], src[["member"]],
                  paste(sprintf('"%s"', by), collapse = ", "),
                  if (length(descending))
                    sprintf(', descending = c(%s)',
                            paste(sprintf('"%s"', descending), collapse = ", "))
                  else "",
                  if (has_nodupkey) ", nodupkey = TRUE" else "")


  if (has_nodup) {
    code <- paste0(code, ' |>\n  dplyr::distinct(.keep_all = TRUE)')
  }

  writes <- emit_lib_writes(target[["member"]], paste0(target[["lib"]], ".", target[["member"]]))
  code <- paste0(code, "\n", paste(writes, collapse = "\n"))


  list(code = code, stmt_map = as.integer(code_rows$stmt_id), flags = character())
}

#' Compile format catalog from a SAS project
#'
#' Scans all `proc format` units in a project and extracts discrete mappings,
#' numeric ranges, and `other=` defaults. Flags unsupported features like `picture`,
#' `invalue`, and `multilabel`. Conflicting definitions of one name are flagged
#' and omitted because a single startup catalog cannot represent their timing.
#'
#' @param project A `sas2r_project` object.
#' @return A list with elements `catalog` (named list of format definitions) and `flags` (tibble).
#' @noRd
compile_format_catalog <- function(project) {
  st <- project$statements
  fmt_units <- unique(st$unit_id[st$first_token == "proc" &
    grepl("^proc\\s+format\\b", st$text, ignore.case = TRUE)])

  catalog <- list()
  flags <- list()
  definition_units <- list()
  conflicts <- character()

  for (uid in fmt_units) {
    us <- st[st$unit_id == uid & st$type == "code", ]
    for (k in seq_len(nrow(us))) {
      tok <- us$first_token[k]
      txt <- us$text[k]

      if (tok %in% c("picture", "invalue")) {
        nm <- tolower(sub(paste0("^", tok, "\\s+(\\$?\\w+).*$"), "\\1", txt,
                          ignore.case = TRUE))
        flags[[length(flags) + 1L]] <- tibble::tibble(
          unit_id = uid, reason = paste0("format_unsupported:", nm))
      } else if (tok == "value") {
        nm <- tolower(regmatches(txt, regexec("^value\\s+(\\$?[A-Za-z_]\\w*)",
                                              txt, ignore.case = TRUE))[[1]][2])
        if (grepl("\\bmultilabel\\b", txt, ignore.case = TRUE)) {
          flags[[length(flags) + 1L]] <- tibble::tibble(
            unit_id = uid, reason = paste0("format_unsupported:", nm))
        }

        body <- sub("^value\\s+\\$?[A-Za-z_]\\w*\\s*(\\([^)]*\\))?\\s*", "", txt, ignore.case = TRUE)
        pattern <- "((?:'(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|[^=])+?)\\s*=\\s*(?:'((?:[^']|'')*)'|\"((?:[^\"]|\"\")*)\"|([^\\s;]+))"
        m <- gregexec(pattern, body, perl = TRUE)
        matches <- regmatches(body, m)[[1]]

        values <- character()
        ranges <- list()
        other <- NULL

        if (length(matches) > 0L && ncol(matches) > 0L) {
          for (i in seq_len(ncol(matches))) {
            raw_lhs <- trimws(matches[2, i])
            lab <- if (nzchar(matches[3, i])) gsub("''", "'", matches[3, i])
                   else if (nzchar(matches[4, i])) gsub('""', '"', matches[4, i])
                   else matches[5, i]

            if (tolower(raw_lhs) == "other") {
              other <- lab
            } else if (!grepl("^['\"]", raw_lhs) && grepl("-", raw_lhs, fixed = TRUE)) {
              endpoint <- "(low|high|[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+))"
              range_match <- regmatches(tolower(raw_lhs), regexec(paste0("^\\s*", endpoint,
                "\\s*(<)?\\s*-\\s*(<)?\\s*", endpoint, "\\s*$"), tolower(raw_lhs), perl = TRUE))[[1L]]
              if (length(range_match)) {
                lo <- if (range_match[2L] == "low") -Inf else as.numeric(range_match[2L])
                hi <- if (range_match[5L] == "high") Inf else as.numeric(range_match[5L])
                ranges[[length(ranges) + 1L]] <- list(lo = lo, hi = hi,
                  lo_excl = nzchar(range_match[3L]), hi_excl = nzchar(range_match[4L]), label = lab)
              } else if (!is.na(suppressWarnings(as.numeric(raw_lhs)))) {
                values[raw_lhs] <- lab
              } else {
                flags[[length(flags) + 1L]] <- tibble::tibble(unit_id = uid, reason = "format_range_deferred")
              }
            } else {
              items <- trimws(strsplit(raw_lhs, "\\s*,\\s*")[[1]])
              for (item in items) {
                val <- gsub("^['\"]|['\"]$", "", item)
                values[val] <- lab
              }
            }
          }
        }

        # Declaration order does not change discrete values or supported non-overlapping ranges.
        if (length(values)) values <- values[order(names(values), method = "radix")]
        if (length(ranges)) ranges <- ranges[order(
          vapply(ranges, `[[`, numeric(1), "lo"), vapply(ranges, `[[`, numeric(1), "hi"))]
        definition <- list(
          values = if (length(values)) values else c(),
          ranges = if (length(ranges)) ranges else NULL,
          other = other
        )
        definition_units[[nm]] <- unique(c(definition_units[[nm]], uid))
        if (!is.null(catalog[[nm]]) && !identical(catalog[[nm]], definition)) {
          conflicts <- union(conflicts, nm)
        } else {
          catalog[[nm]] <- definition
        }
      }
    }
  }

  for (nm in conflicts) {
    flags[[length(flags) + 1L]] <- tibble::tibble(
      unit_id = definition_units[[nm]], reason = paste0("format_redefined:", nm))
    catalog[[nm]] <- NULL
  }

  list(
    catalog = catalog,
    flags = if (length(flags)) do.call(rbind, flags) else
      tibble::tibble(unit_id = integer(), reason = character())
  )
}

#' Write compiled format catalog to file
#'
#' Emits `_sas2r_formats.R` containing `.sas2r_formats` and, when the
#' generated programs declare output columns as dates, `.sas2r_output_dates`.
#'
#' @param catalog Named list of format definitions from `compile_format_catalog()`.
#' @param out_dir Output directory path.
#' @param output_dates Named list from [output_date_registry()]: output
#'   dataset to a named character vector of column and SAS date format. An
#'   empty list writes nothing extra, so a bundle without declared dates is
#'   byte for byte what it was.
#' @return Invisible destination path.
#' @noRd
write_formats <- function(catalog, out_dir, output_dates = list()) {
  path <- file.path(out_dir, "_sas2r_formats.R")
  writeLines(c("# Generated by sas2r -- format catalog.",
               paste0(".sas2r_formats <- ",
                      paste(deparse(catalog, control = "all"), collapse = "\n")),
               if (length(output_dates)) c(
                 "# Output columns the programs of this bundle give a SAS date format in",
                 "# lib_write(). They are stored as R Date; this list lets lib_read() return",
                 "# the SAS day number to a program run on its own, so date arithmetic is",
                 "# unchanged. It is rebuilt from the programs each time the bundle is written.",
                 paste0(".sas2r_output_dates <- ",
                        paste(deparse(output_dates, control = "all"), collapse = "\n")))),
             path)
  invisible(path)
}

#' Emit placeholder code for a PROC FORMAT unit
#'
#' Formats are compiled at the project level into `_sas2r_formats.R`.
#'
#' @param us A tibble of statements corresponding to a single `proc_step` unit.
#' @return A list with elements `code` (character), `stmt_map` (integer), and `flags` (character).
#' @noRd
emit_proc_format <- function(us) {
  compiled <- compile_format_catalog(list(statements = us))
  if (nrow(compiled$flags)) return(list(code = NA_character_, stmt_map = us$stmt_id,
    flags = unique(compiled$flags$reason)))
  list(code = '# formats compiled into _sas2r_formats.R; use sas_put(x, "name.")',
       stmt_map = us$stmt_id, flags = character())
}

#' Emit placeholder/flag for display-only procs
#'
#' @param us A tibble of statements corresponding to a single `proc_step` unit.
#' @return A list with elements `code` (character), `stmt_map` (integer), and `flags` (character).
#' @noRd
emit_proc_note <- function(us) {
  list(code = NA_character_, stmt_map = us$stmt_id, flags = "display_only")
}
