# Infer actual final datasets and TLF output contracts

# Recognized report targets; this list does not imply format-validation support.
OUTPUT_TLF_EXTENSIONS <- c("pdf", "rtf", "docx", "html", "htm", "png", "jpg", "jpeg")

# The 13 output contract columns, one row per record.
output_contract_table <- function(records) {
  text <- function(field) vapply(records, `[[`, character(1), field)
  text_or_na <- function(field) vapply(records, function(r)
    as.character(r[[field]] %||% NA_character_), character(1))
  tibble::tibble(
    target_id = sprintf("target_%04d", seq_along(records)),
    target_key = text("target_key"),
    kind = text("kind"),
    logical_name = text("logical_name"),
    path_expression = text_or_na("path_expression"),
    resolution = text("resolution"),
    producer_node_id = text_or_na("producer_node_id"),
    required = vapply(records, `[[`, logical(1), "required"),
    reference_path = text_or_na("reference_path"),
    assertions = lapply(records, function(r) r$assertions %||% list()),
    source_file = text_or_na("source_file"),
    line = vapply(records, function(r) as.integer(r$line %||% NA_integer_), integer(1)),
    reason = text("reason")
  )
}

#' Canonical empty output contracts tibble
#' @return A 0-row tibble with all 13 output contract columns.
#' @noRd
empty_output_contracts <- function() {
  output_contract_table(list())
}

#' Classify output target key as TLF or dataset by file extension
#' @noRd
classify_target_kind <- function(key) {
  ext <- tolower(tools::file_ext(key))
  if (ext %in% OUTPUT_TLF_EXTENSIONS) "tlf" else "dataset"
}

#' Validate user-specified outputs configuration or overrides
#'
#' @param overrides Character vector, named list, or NULL.
#' @return Validated overrides structure.
#' @noRd
validate_output_overrides <- function(overrides) {
  if (is.null(overrides)) return(NULL)

  if (is.character(overrides)) {
    abort_if(anyNA(overrides) || !all(nzchar(overrides)),
      "outputs overrides character vector must not contain NA or empty strings",
      "sas2r_output_contract_error")
    return(overrides)
  }

  if (is.list(overrides)) {
    allowed <- c("datasets", "tlfs", "references", "assertions", "profiles", "optional")
    unknown <- setdiff(names(overrides), allowed)
    abort_if(length(unknown) > 0L,
      c("Unknown or unsupported field in outputs configuration: {.val {unknown}}.",
          "i" = "Allowed: {.val {allowed}}."),
      "sas2r_output_contract_error")

    if (!is.null(overrides$datasets)) {
      abort_if(!is.character(overrides$datasets) || anyNA(overrides$datasets),
        "outputs$datasets must be a character vector", "sas2r_output_contract_error")
    }

    if (!is.null(overrides$tlfs)) {
      abort_if(!is.character(overrides$tlfs) || anyNA(overrides$tlfs),
        "outputs$tlfs must be a character vector", "sas2r_output_contract_error")
    }

    abort_if(!is.null(overrides$optional) && (!is.character(overrides$optional) ||
        anyNA(overrides$optional) || any(!nzchar(overrides$optional))),
      "outputs$optional must be a character vector of target names", "sas2r_output_contract_error")

    validate_reference_paths(overrides$references, "outputs$references")
    if (!is.null(overrides$references)) overrides$references <- normalize_target_mapping(overrides$references, "outputs$references")

    if (!is.null(overrides$assertions)) {
      abort_if(!is.list(overrides$assertions) || is.null(names(overrides$assertions)),
        "outputs$assertions must be a named list", "sas2r_output_contract_error")
      overrides$assertions <- normalize_target_mapping(overrides$assertions, "outputs$assertions")
    }

    return(resolve_qc_profiles(overrides))
  }

  cli::cli_abort(
    "outputs must be NULL, a character vector, or a structured named list",
    class = "sas2r_output_contract_error"
  )
}

#' Merge user overrides into inferred output contracts by target_key
#'
#' @param contracts Inferred output contracts tibble.
#' @param overrides Validated user overrides (NULL, character vector, or list).
#' @return Merged output contracts tibble.
#' @noRd
merge_output_overrides <- function(contracts, overrides = NULL) {
  if (is.null(overrides)) return(contracts)

  records <- lapply(seq_len(nrow(contracts)), function(i) lapply(as.list(contracts), `[[`, i))

  find_record_idx <- function(key) {
    if (!length(records)) return(integer(0))
    keys <- vapply(records, `[[`, character(1), "target_key")
    which(keys == key)
  }

  add_or_update_target <- function(raw_key, kind = NULL, ref_path = NA_character_,
                                   assertions = list(), reason = "user_override") {
    clean_p <- gsub("\\\\", "/", trimws(raw_key))
    norm_k <- tolower(clean_p)
    target_kind <- kind %||% classify_target_kind(norm_k)
    final_key <- if (target_kind == "dataset") norm_ds(norm_k) else norm_k

    idx <- find_record_idx(final_key)
    if (length(idx) > 0L) {
      i <- idx[1L]
      records[[i]]$required <<- TRUE
      if (!is.na(ref_path) && nzchar(ref_path)) {
        records[[i]]$reference_path <<- ref_path
      }
      if (length(assertions) > 0L) {
        records[[i]]$assertions <<- assertions
      }
    } else {
      is_dyn <- grepl("&", clean_p)
      records[[length(records) + 1L]] <<- list(
        target_id = "",
        target_key = final_key,
        kind = target_kind,
        logical_name = if (target_kind == "dataset") final_key else clean_p,
        path_expression = if (target_kind == "tlf") clean_p else NA_character_,
        resolution = if (is_dyn) "dynamic" else "declared",
        producer_node_id = NA_character_,
        required = TRUE,
        reference_path = ref_path,
        assertions = assertions,
        source_file = NA_character_,
        line = NA_integer_,
        reason = reason
      )
    }
  }

  if (is.character(overrides)) {
    for (k in overrides) {
      add_or_update_target(k)
    }
  } else if (is.list(overrides)) {
    # 1. Datasets
    if (!is.null(overrides$datasets)) {
      for (ds in overrides$datasets) {
        add_or_update_target(ds, kind = "dataset")
      }
    }
    # 2. TLFs
    if (!is.null(overrides$tlfs)) {
      for (tlf in overrides$tlfs) {
        add_or_update_target(tlf, kind = "tlf")
      }
    }
    # 3. References
    if (!is.null(overrides$references)) {
      for (ref_name in names(overrides$references)) {
        ref_val <- as.character(overrides$references[[ref_name]])
        add_or_update_target(ref_name, ref_path = ref_val)
      }
    }
    # 4. Assertions
    if (!is.null(overrides$assertions)) {
      for (ast_name in names(overrides$assertions)) {
        ast_val <- overrides$assertions[[ast_name]]
        if (!is.list(ast_val)) ast_val <- as.list(ast_val)
        add_or_update_target(ast_name, assertions = ast_val)
      }
    }
  }

  if (is.list(overrides) && length(overrides$optional)) {
    optional <- names(normalize_target_mapping(stats::setNames(as.list(overrides$optional), overrides$optional), "outputs$optional"))
    for (i in seq_along(records)) if (records[[i]]$target_key %in% optional) records[[i]]$required <- FALSE
  }
  if (length(records) == 0L) return(empty_output_contracts())

  out <- output_contract_table(records)
  class(out) <- c("sas2r_output_contracts", "tbl_df", "tbl", "data.frame")
  out
}

#' Infer output contracts for terminal datasets and actual TLF artifact sites
#'
#' Scans project lineage and statements to infer terminal dataset writes and
#' literal PDF, RTF, HTML, and image output sites. Merges user overrides
#' by normalized `target_key`.
#'
#' @param project A `sas2r_project` object or NULL.
#' @param overrides Optional character vector or structured named list of user overrides.
#' @return A `sas2r_output_contracts` tibble with canonical 13 columns.
#' @noRd
infer_output_contracts <- function(project, overrides = NULL) {
  if (!inherits(project, "sas2r_project")) {
    validated_overrides <- validate_output_overrides(overrides)
    if (is.null(validated_overrides)) {
      return(empty_output_contracts())
    }
    return(merge_output_overrides(empty_output_contracts(), validated_overrides))
  }

  if (missing(overrides) && !is.null(project$config$outputs)) {
    overrides <- project$config$outputs
  }
  validated_overrides <- validate_output_overrides(overrides)

  stmts <- project$statements %||% tibble::tibble()
  lineage <- project$lineage %||% tibble::tibble()

  records <- list()
  seen_keys <- character()

  # Helper: register inferred record
  add_inferred_record <- function(target_key, kind, logical_name, path_expression,
                                  resolution, producer_node_id, source_file, line, reason) {
    clean_k <- tolower(gsub("\\\\", "/", target_key))
    if (clean_k %in% seen_keys) {
      idx <- which(seen_keys == clean_k)[1L]
      if (records[[idx]]$resolution == "dynamic" && resolution != "dynamic") {
        records[[idx]]$resolution <<- resolution
        records[[idx]]$path_expression <<- path_expression
      }
      if (is.na(records[[idx]]$source_file) && !is.na(source_file)) {
        records[[idx]]$source_file <<- source_file
        records[[idx]]$line <<- line
        records[[idx]]$producer_node_id <<- producer_node_id
      }
      return(invisible(NULL))
    }
    seen_keys <<- c(seen_keys, clean_k)
    records[[length(records) + 1L]] <<- list(
      target_id = "",
      target_key = clean_k,
      kind = kind,
      logical_name = logical_name,
      path_expression = path_expression,
      resolution = resolution,
      producer_node_id = producer_node_id,
      required = TRUE,
      reference_path = NA_character_,
      assertions = list(),
      source_file = as.character(source_file %||% NA_character_),
      line = as.integer(line %||% NA_integer_),
      reason = reason
    )
  }

  # Helper: node ID for unit
  unit_node_id <- function(u_id, f, l) {
    if (is.na(u_id)) return(NA_character_)
    paste0("node_unit_", substr(migration_hash(list(
      file = f, line = l, unit_id = u_id, type = "source_unit"
    )), 1L, 16L))
  }

  # 1. Infer terminal persistent dataset writes from lineage
  if (nrow(lineage) > 0L) {
    creates <- lineage[lineage$role == "creates", ]
    reads <- lineage[lineage$role == "reads", ]

    if (nrow(creates) > 0L) {
      is_persistent <- sub("\\..*$", "", creates$dataset) != "work"
      persistent_creates <- creates[is_persistent, ]

      unique_persistent_ds <- unique(persistent_creates$dataset)
      for (ds in unique_persistent_ds) {
        ds_readers <- unique(reads$unit_id[reads$dataset == ds])
        is_intermediate_for_persistent <- FALSE
        if (length(ds_readers) > 0L) {
          reader_creates <- creates[creates$unit_id %in% ds_readers, ]
          if (nrow(reader_creates) > 0L) {
            reader_created_persistent <- reader_creates$dataset[sub("\\..*$", "", reader_creates$dataset) != "work"]
            if (length(reader_created_persistent) > 0L && !all(reader_created_persistent == ds)) {
              is_intermediate_for_persistent <- TRUE
            }
          }
        }

        if (!is_intermediate_for_persistent) {
          c_rows <- persistent_creates[persistent_creates$dataset == ds, ]
          last_c <- c_rows[nrow(c_rows), ]
          p_node_id <- unit_node_id(last_c$unit_id, last_c$file, last_c$line)
          norm_name <- norm_ds(tolower(ds))

          add_inferred_record(
            target_key = norm_name,
            kind = "dataset",
            logical_name = norm_name,
            path_expression = NA_character_,
            resolution = "resolved",
            producer_node_id = p_node_id,
            source_file = last_c$file,
            line = last_c$line,
            reason = "terminal_lineage"
          )
        }
      }
    }
  }

  # Harvest filerefs
  filerefs <- extract_filerefs(stmts)

  # The quoted value a pattern captures, else its bare word, else "".
  captured <- function(txt, pattern) {
    m <- regmatches(txt, regexec(pattern, txt, ignore.case = TRUE, perl = TRUE))[[1]][-1L]
    c(m[nzchar(m)], "")[[1L]]
  }
  # A destination may be a fileref; the record then holds the file it names.
  fileref_path <- function(dest) filerefs[[tolower(dest)]] %||% dest
  add_report <- function(raw, reason, clean = raw, kind = "tlf") {
    clean <- gsub("\\\\", "/", clean)
    add_inferred_record(
      target_key = clean, kind = kind, logical_name = clean, path_expression = raw,
      resolution = if (grepl("&", clean)) "dynamic" else "resolved",
      producer_node_id = p_node_id, source_file = src_f, line = l_start, reason = reason
    )
  }
  is_tlf_path <- function(path) tolower(tools::file_ext(path)) %in% OUTPUT_TLF_EXTENSIONS

  # 2. Discover TLF artifact destinations from statements
  for (k in seq_len(nrow(stmts))) {
    txt <- stmts$text[k]
    tok <- tolower(stmts$first_token[k])
    src_f <- as.character(stmts$file[k] %||% "")
    l_start <- as.integer(stmts$line_start[k] %||% 0L)
    u_id <- if ("unit_id" %in% names(stmts)) as.integer(stmts$unit_id[k]) else NA_integer_
    p_node_id <- unit_node_id(u_id, src_f, l_start)

    if (tok == "filename") {
      # a) FILENAME statements pointing to TLFs
      fn_path <- captured(txt, "^filename\\s+[A-Za-z_]\\w*\\s+['\"]([^'\"]+)['\"]")
      if (is_tlf_path(fn_path)) add_report(fn_path, "filename_tlf")
    } else if (tok == "ods") {
      # b) ODS statements
      if (grepl("^ods\\s+([A-Za-z_]\\w*|_all_)\\s+close\\b", txt, ignore.case = TRUE)) next

      # ODS GRAPHICS
      if (grepl("^ods\\s+graphics\\b", txt, ignore.case = TRUE)) {
        img_name <- captured(txt, "imagename\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_.-]+))")
        img_fmt <- captured(txt, "(?:imagefmt|outputfmt)\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_]+))")
        img_dir <- captured(txt, "(?:outdir|gpath|path)\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_./\\\\]+))")
        img_outf <- captured(txt, "outfile\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_./\\\\]+))")
        if (nzchar(img_outf)) {
          add_report(img_outf, "ods_graphics")
        } else if (nzchar(img_name)) {
          fmt_val <- if (nzchar(img_fmt)) img_fmt else "png"
          if (!grepl("\\.[A-Za-z0-9]+$", img_name)) img_name <- paste0(img_name, ".", fmt_val)
          add_report(if (nzchar(img_dir)) file.path(img_dir, img_name) else img_name, "ods_graphics")
        }
        next
      }

      # ODS PDF/RTF/HTML/LISTING/DOCUMENT/etc.
      dest <- tolower(captured(txt, "^ods\\s+([A-Za-z_]\\w*)"))
      if (!nzchar(dest)) dest <- "tlf"
      raw_val <- captured(txt, "(?:file|body|out|filename)\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_&./\\\\]+))")
      if (nzchar(raw_val)) {
        raw_p <- clean_p <- if (grepl("['\"/\\\\]|\\.", raw_val)) raw_val else fileref_path(raw_val)
        pdir <- captured(txt, "(?:path|gpath)\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_./\\\\]+))")
        if (nzchar(pdir) && !is_anchored_path(clean_p) && !startsWith(clean_p, paste0(pdir, "/"))) {
          clean_p <- file.path(pdir, clean_p)
        }
        add_report(raw_p, paste0("ods_", dest), clean = clean_p)
      }
    } else if (tok == "goptions") {
      # c) GOPTIONS statements
      gsf <- captured(txt, "gsfname\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_&]+))")
      if (nzchar(gsf)) add_report(fileref_path(gsf), "goptions")
    } else if (tok == "proc" && grepl("^proc\\s+export\\b", txt, ignore.case = TRUE)) {
      # d) PROC EXPORT statements
      exp_f <- captured(txt, "outfile\\s*=\\s*(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_&./\\\\]+))")
      path <- fileref_path(exp_f)
      if (nzchar(exp_f)) add_report(path, "proc_export", kind = if (is_tlf_path(path)) "tlf" else "file")
    } else if (tok == "file") {
      # e) DATA step FILE statements
      file_dest <- captured(txt, "^file\\s+(?:['\"]([^'\"]+)['\"]|([A-Za-z0-9_&./\\\\]+))")
      path <- fileref_path(file_dest)
      if (nzchar(file_dest) && !tolower(file_dest) %in% c("print", "log")) {
        add_report(path, "data_file", kind = if (is_tlf_path(path)) "tlf" else "file")
      }
    }
  }

  inferred_tbl <- if (length(records)) output_contract_table(records) else empty_output_contracts()

  contracts <- merge_output_overrides(inferred_tbl, validated_overrides)
  rules <- project$config$comparison_rules %||% list()
  unmatched <- setdiff(names(rules$references), contracts$target_key)
  abort_if(length(unmatched),
    c("comparison_rules$references names unknown output targets: {.val {unmatched}}",
      "i" = "Use library-qualified dataset names (an unqualified name means WORK) and declare missing targets in outputs."),
    "sas2r_output_contract_error")
  contracts$reference_path <- vapply(seq_len(nrow(contracts)), function(i)
    output_reference_path(contracts[i, ], rules), character(1))
  contracts
}

#' Write output contracts to JSON file
#'
#' @param contracts A `sas2r_output_contracts` tibble.
#' @param path Output JSON file path.
#' @return The file path invisibly.
#' @noRd
write_output_contracts <- function(contracts, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  json <- jsonlite::toJSON(
    as.data.frame(contracts),
    auto_unbox = TRUE,
    pretty = TRUE,
    dataframe = "rows",
    null = "null",
    digits = NA
  )
  writeLines(as.character(json), path)
  invisible(path)
}

#' @export
print.sas2r_output_contracts <- function(x, ...) {
  cli::cat_line(cli::rule(left = "sas2r output contracts"))
  n <- nrow(x)
  cli::cat_line(paste0("Total targets: ", n))
  if (n > 0L) {
    ds_n <- sum(x$kind == "dataset")
    tlf_n <- sum(x$kind == "tlf")
    cli::cat_line(paste0("  Datasets: ", ds_n, ", TLFs: ", tlf_n))
  }
  invisible(x)
}
