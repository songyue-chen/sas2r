#' Migration Gate: Assess Final Outputs and Deterministic Four-State Bundle Status
#'
#' Evaluates terminal datasets, structural TLF contracts (PDF, RTF, HTML, PNG, JPEG),
#' source-derived lineage evidence, and derives canonical four-state bundle status:
#' blocked, needs_review, migration_ready, validated.

#' Canonical bundle status enum
#' @noRd

#' Locate an output target candidate file within an attempt directory structure
#'
#' @param contract An output contract list or row.
#' @param attempt A migration attempt record, attempt directory, or list.
#' @param report_files Candidate paths already resolved for the full contract set.
#' @return Canonical file path if found, or NA_character_.
#' @noRd
find_attempt_candidate_file <- function(contract, attempt, report_files = NULL) {
  if (is.null(contract) || is.null(attempt)) return(NA_character_)
  if ((contract$resolution %||% "") %in% c("dynamic", "unresolved")) return(NA_character_)

  # If candidate_data is directly provided as data frame
  if (is.data.frame(attempt)) return(NA_character_)

  # Extract attempt directory paths
  attempt_dir <- if (is.list(attempt)) {
    attempt$attempt_dir %||% (if (!is.null(attempt$paths)) attempt$paths$bundle_attempts else NULL)
  } else if (is.character(attempt) && length(attempt) == 1L) {
    attempt
  } else {
    NULL
  }

  outputs_dir <- if (is.list(attempt)) attempt$outputs_dir else NULL
  work_dir <- if (is.list(attempt)) attempt$work_dir else NULL

  t_key <- if (is.data.frame(contract)) contract$target_key[1L] else contract$target_key %||% ""
  l_name <- if (is.data.frame(contract)) contract$logical_name[1L] else contract$logical_name %||% ""
  kind <- if (is.data.frame(contract)) contract$kind[1L] else contract$kind %||% "dataset"

  t_key <- gsub("\\\\", "/", trimws(as.character(t_key)))
  l_name <- gsub("\\\\", "/", trimws(as.character(l_name)))

  if (kind == "dataset") {
    parts <- strsplit(tolower(l_name), ".", fixed = TRUE)[[1L]]
    if (length(parts) != 2L || any(!nzchar(parts))) return(NA_character_)
    libref <- parts[1L]; stem <- parts[2L]
    exts <- c("rds", "xpt", "sas7bdat")
    # The runner records the final LIBNAME bindings, including rebindings.
    # A same-named WORK or other-library member never satisfies this target.
    bound_dir <- if (is.list(attempt)) attempt$output_dirs[[libref]] else NULL
    roots <- if (length(bound_dir)) bound_dir else file.path(c(outputs_dir, attempt_dir), libref)
    candidates <- unique(unlist(lapply(roots, function(root)
      file.path(root, paste0(stem, ".", exts))), use.names = FALSE))
    candidates <- candidates[file.exists(candidates) & !dir.exists(candidates)]
    if (length(candidates) == 1L) return(normalizePath(candidates, winslash = "/", mustWork = TRUE))
    return(NA_character_)
  } else {
    if (!is.null(report_files)) return(unname(report_files[t_key]))
    logical <- if (length(l_name) && !is.na(l_name) && nzchar(l_name)) l_name else t_key
    root <- attempt_dir %||% outputs_dir %||% work_dir
    return(unname(resolve_report_files(stats::setNames(logical, t_key), root, legacy_flattened = FALSE)))
  }
}

# A legacy program may write a literal source path directly in the working
# directory. When that overlaps another contract's tlf/ path, a file with only
# one possible owner disambiguates the layout. Compare ownership between
# distinct normalized destinations.
resolve_report_files <- function(logical, root, legacy_flattened = TRUE) {
  result <- stats::setNames(rep(NA_character_, length(logical)), names(logical))
  if (!length(logical) || !length(root)) return(result)
  by_contract <- vapply(logical, function(path)
    tryCatch(sas2r_tlf_relative_path(path), error = function(e) NA_character_), "")
  relative <- unique(unname(by_contract))
  files_by_path <- rep(NA_character_, length(relative))
  candidates <- lapply(seq_along(relative), function(i) {
    path <- relative[[i]]
    if (is.na(path)) return(character())
    files <- c(file.path(root, "tlf", path), file.path(root, path))
    # Only consider an old stripped path if no other declared report names it.
    compact <- sub("^outputs/", "", path, ignore.case = TRUE)
    others <- tolower(relative[-i])
    if (legacy_flattened && compact != path &&
        !any(tolower(c(compact, file.path("tlf", compact))) %in% others)) {
      files <- c(files, file.path(root, "tlf", compact))
    }
    unique(normalizePath(files[file.exists(files) & !dir.exists(files)], winslash = "/", mustWork = TRUE))
  })
  pending <- which(lengths(candidates) > 0L)
  while (length(pending)) {
    counts <- table(unlist(candidates[pending], use.names = FALSE))
    exclusive <- lapply(candidates[pending], intersect, names(counts)[counts == 1L])
    resolved <- which(lengths(exclusive) > 0L)
    if (!length(resolved)) break
    files_by_path[pending[resolved]] <- vapply(exclusive[resolved], `[[`, "", 1L)
    pending <- pending[-resolved]
  }
  stats::setNames(files_by_path[match(by_contract, relative)], names(logical))
}

attempt_report_files <- function(contracts, attempt) {
  reports <- contracts[contracts$kind %in% c("tlf", "file"), , drop = FALSE]
  if (!is.null(reports$resolution))
    reports <- reports[!reports$resolution %in% c("dynamic", "unresolved"), , drop = FALSE]
  paths <- reports$logical_name %||% reports$target_key
  fallback <- is.na(paths) | !nzchar(paths)
  paths[fallback] <- reports$target_key[fallback]
  root <- attempt$attempt_dir %||% attempt$paths$bundle_attempts %||% attempt$outputs_dir %||% attempt$work_dir
  resolve_report_files(stats::setNames(paths, reports$target_key), root)
}

#' Assess a dataset target output
#'
#' Evaluates file existence, non-empty content, parsability as a dataset,
#' schema comparison, keys, required columns, numeric tolerances, and optional
#' reference dataset comparison. Returns explicit checks and differences.
#'
#' @param contract Output contract specification list or 1-row data frame.
#' @param attempt Migration attempt record, attempt directory, or list.
#' @param comparison_rules Optional list of comparison rules and overrides.
#' @return Named list containing explicit checks, differences, passed flag, and target status.
#' @noRd
unresolved_output_assessment <- function(contract) {
  if (!(contract$resolution %||% "") %in% c("dynamic", "unresolved")) return(NULL)
  output_assessment(
    target_id = contract$target_id, target_key = contract$target_key,
    kind = contract$kind, required = isTRUE(contract$required), passed = FALSE,
    status = "unresolved_target", has_reference = FALSE, reference_passed = FALSE,
    has_assertions = FALSE, differences = list(),
    checks = list(target_resolution = list(name = "target_resolution", passed = FALSE,
      details = paste("Unexpanded source output expression; concrete filenames and family completeness are unknown.",
        "This is not an additional missing file. Review the source producer and declare concrete output targets.",
        "Matching filenames alone do not establish complete coverage."))),
    candidate_path = NA_character_, reference_path = NA_character_)
}

assess_dataset_target <- function(contract, attempt, comparison_rules = list(), project = NULL) {
  unresolved <- unresolved_output_assessment(contract)
  if (!is.null(unresolved)) return(unresolved)
  t_id <- if (is.data.frame(contract)) contract$target_id[1L] else contract$target_id %||% ""
  t_key <- if (is.data.frame(contract)) contract$target_key[1L] else contract$target_key %||% ""
  l_name <- if (is.data.frame(contract)) contract$logical_name[1L] else contract$logical_name %||% ""
  required <- if (is.data.frame(contract)) isTRUE(contract$required[1L]) else isTRUE(contract$required)

  assertions <- if (is.data.frame(contract) && is.list(contract$assertions)) {
    if (length(contract$assertions) > 0L) contract$assertions[[1L]] else list()
  } else {
    contract$assertions %||% list()
  }

  checks <- list()
  diffs <- list(mismatches = list(), cosmetic = list(), structure = list())

  cand_data <- NULL
  cand_path <- NA_character_

  # Check if candidate data frame was directly passed
  if (is.data.frame(attempt)) {
    cand_data <- attempt
    checks$candidate_exists <- list(name = "candidate_exists", passed = TRUE, details = "In-memory data frame provided")
    checks$candidate_readable <- list(name = "candidate_readable", passed = TRUE, details = "In-memory data frame readable")
  } else if (is.list(attempt) && is.data.frame(attempt$candidate_data)) {
    cand_data <- attempt$candidate_data
    checks$candidate_exists <- list(name = "candidate_exists", passed = TRUE, details = "In-memory candidate_data provided")
    checks$candidate_readable <- list(name = "candidate_readable", passed = TRUE, details = "In-memory candidate_data readable")
  } else {
    cand_path <- find_attempt_candidate_file(contract, attempt)
    if (is.na(cand_path) || !file.exists(cand_path)) {
      checks$candidate_exists <- list(
        name = "candidate_exists",
        passed = FALSE,
        details = "Candidate dataset file not found"
      )
      return(output_assessment(
        target_id = t_id,
        target_key = t_key,
        kind = "dataset",
        required = required,
        passed = FALSE,
        status = "missing_candidate",
        has_reference = FALSE,
        reference_passed = FALSE,
        has_assertions = length(assertions) > 0L,
        checks = checks,
        differences = diffs,
        candidate_path = NA_character_,
        reference_path = NA_character_
      ))
    }

    checks$candidate_exists <- list(
      name = "candidate_exists",
      passed = TRUE,
      details = "Candidate file exists",
      path = cand_path, sha256 = unname(cli::hash_file_sha256(cand_path))
    )

    # Read candidate dataset
    ext <- tolower(tools::file_ext(cand_path))
    cand_data <- tryCatch(
      switch(
        ext,
        rds = readRDS(cand_path),
        xpt = haven::read_xpt(cand_path),
        sas7bdat = haven::read_sas(cand_path),
        cli::cli_abort("Unsupported candidate format")
      ),
      error = function(e) NULL
    )
    cand_data <- haven_legacy_attributes(cand_data)

    if (is.null(cand_data) || !inherits(cand_data, "data.frame")) {
      checks$candidate_readable <- list(
        name = "candidate_readable",
        passed = FALSE,
        details = "Failed to read candidate dataset file"
      )
      return(output_assessment(
        target_id = t_id,
        target_key = t_key,
        kind = "dataset",
        required = required,
        passed = FALSE,
        status = "unreadable",
        has_reference = FALSE,
        reference_passed = FALSE,
        has_assertions = length(assertions) > 0L,
        checks = checks,
        differences = diffs,
        candidate_path = cand_path,
        reference_path = NA_character_
      ))
    }

    checks$candidate_readable <- list(
      name = "candidate_readable",
      passed = TRUE,
      details = "Candidate dataset read successfully"
    )
  }

  # Target requirements override global defaults; all dataset quality checks
  # use the same evaluator, including expanded named profiles.
  policy <- effective_dataset_policy(comparison_rules, assertions)
  checks <- c(checks, check_dataset_qc(cand_data, policy))

  # 3. Reference dataset comparison
  ref_path <- output_reference_path(contract, comparison_rules)

  has_ref <- !is.na(ref_path) && nzchar(ref_path)
  ref_passed <- FALSE

  if (has_ref) {
    checks$reference_exists <- reference_file_check(ref_path)
    if (isTRUE(checks$reference_exists$passed)) {
      checks$reference_identity <- list(name = "reference_identity",
        passed = is.na(cand_path) || !identical(normalizePath(ref_path), normalizePath(cand_path, mustWork = FALSE)),
        details = "Reference and candidate must be distinct files",
        sha256 = unname(cli::hash_file_sha256(ref_path)),
        size = unname(file.info(ref_path)$size), mtime = as.character(file.info(ref_path)$mtime))

      ref_ext <- tolower(tools::file_ext(ref_path))
      ref_data <- tryCatch(
        switch(
          ref_ext,
          rds = readRDS(ref_path),
          xpt = haven::read_xpt(ref_path),
          sas7bdat = haven::read_sas(ref_path),
          cli::cli_abort("Unsupported reference format")
        ),
        error = function(e) NULL
      )
      ref_data <- haven_legacy_attributes(ref_data)

      if (is.null(ref_data) || !inherits(ref_data, "data.frame")) {
        checks$reference_readable <- list(
          name = "reference_readable",
          passed = FALSE,
          details = "Failed to read reference dataset"
        )
      } else {
        checks$reference_readable <- list(
          name = "reference_readable",
          passed = TRUE,
          details = "Reference dataset read successfully"
        )

        # Tolerance policy: an explicitly configured tolerance is the whole
        # policy (its unspecified half stays 0); with nothing configured the
        # defaults come from compare_profile(), defined once, so the gate and
        # direct compare_datasets() calls judge by the same rules.
        keys <- policy$keys
        prof <- dataset_comparison_profile(policy)

        # Engine alignment: configured keys are row identity, ahead of the
        # source context's BY/SORT/MERGE keys, which still supply the order
        # contract. With none configured the keys are inferred and validated
        # -- a content-equal reorder or duplicate-key permutation is no longer
        # a wall of positional cell mismatches.
        comp_res <- tryCatch(
          compare_datasets_aligned(ref_data, cand_data, profile = prof, keys = keys,
            context = if (!is.null(project)) build_output_alignment_context(list(
              logical_dataset = l_name, contributing_unit_ids = unique(project$statements$unit_id)), project) else NULL),
          error = identity
        )

        if (!inherits(comp_res, "error")) {
          ref_passed <- isTRUE(comp_res$passed)
          checks$reference_comparison <- list(
            name = "reference_comparison",
            passed = ref_passed,
            details = if (ref_passed) "Comparison passed within tolerance" else
              paste("Differences observed; alignment:", comp_res$structure$alignment_resource_state %||% "complete"),
            summary = comp_res$summary
          )
          diffs$mismatches <- comp_res$details
          diffs$cosmetic <- comp_res$cosmetic
          diffs$structure <- comp_res$structure
          # Full differences and compact digests are local reporting artifacts.
          # Neither serves as evidence for the code-writing agents.
          diffs$digest <- tryCatch(
            unclass(diff_digest(comp_res, label = t_key)),
            error = function(e) NULL
          )
        } else {
          checks$reference_comparison <- list(
            name = "reference_comparison",
            passed = FALSE,
            details = paste("Comparison failed:", conditionMessage(comp_res))
          )
        }
      }
    }
  }

  all_checks_passed <- all(vapply(checks, function(chk) {
    if (is.null(chk$passed) || is.na(chk$passed)) TRUE else isTRUE(chk$passed)
  }, logical(1)))

  status <- if (all_checks_passed) {
    "passed"
  } else if (isFALSE(checks$candidate_exists$passed)) {
    "missing_candidate"
  } else if (isFALSE(checks$candidate_readable$passed)) {
    "unreadable"
  } else {
    "failed"
  }

  output_assessment(
    target_id = t_id,
    target_key = t_key,
    kind = "dataset",
    required = required,
    passed = all_checks_passed,
    status = status,
    has_reference = has_ref && isTRUE(checks$reference_exists$passed),
    reference_passed = if (has_ref) ref_passed else FALSE,
    has_assertions = length(assertions) > 0L,
    checks = checks,
    differences = diffs,
    candidate_path = cand_path,
    reference_path = if (has_ref) ref_path else NA_character_,
    dimensions = list(rows = nrow(cand_data), columns = ncol(cand_data))
  )
}

#' Assess a TLF output target with format-specific structural checks
#'
#' Checks PDF (header/trailer/text), RTF (envelope/text), HTML (structure/tables/text),
#' and PNG/JPEG (magic bytes/dimensions). Treats presentation/cosmetic differences as
#' non-material, and honestly records unavailable extractors. Other formats,
#' including DOCX, require review because format validation is unavailable.
#'
#' @param contract Output contract specification list or 1-row data frame.
#' @param attempt Migration attempt record, attempt directory, or list.
#' @param comparison_rules Optional list of comparison rules and overrides.
#' @return Named list containing explicit checks, differences, passed flag, and target status.
#' @noRd
assess_tlf_target <- function(contract, attempt, comparison_rules = list(), report_files = NULL) {
  unresolved <- unresolved_output_assessment(contract)
  if (!is.null(unresolved)) return(unresolved)
  t_id <- if (is.data.frame(contract)) contract$target_id[1L] else contract$target_id %||% ""
  t_key <- if (is.data.frame(contract)) contract$target_key[1L] else contract$target_key %||% ""
  l_name <- if (is.data.frame(contract)) contract$logical_name[1L] else contract$logical_name %||% ""
  required <- if (is.data.frame(contract)) isTRUE(contract$required[1L]) else isTRUE(contract$required)

  assertions <- if (is.data.frame(contract) && is.list(contract$assertions)) {
    if (length(contract$assertions) > 0L) contract$assertions[[1L]] else list()
  } else {
    contract$assertions %||% list()
  }

  checks <- list()
  diffs <- list(mismatches = list(), cosmetic = list())
  dimensions <- list(width = NA_integer_, height = NA_integer_)

  cand_path <- find_attempt_candidate_file(contract, attempt, report_files)
  if (is.na(cand_path) || !file.exists(cand_path)) {
    checks$candidate_exists <- list(
      name = "candidate_exists",
      passed = FALSE,
      details = "No distinct candidate TLF file could be identified for this destination"
    )
    return(output_assessment(
      target_id = t_id,
      target_key = t_key,
      kind = "tlf",
      required = required,
      passed = FALSE,
      status = "missing_candidate",
      has_reference = FALSE,
      reference_passed = FALSE,
      has_assertions = length(assertions) > 0L,
      dimensions = dimensions,
      checks = checks,
      differences = diffs,
      candidate_path = NA_character_,
      reference_path = NA_character_
    ))
  }

  checks$candidate_exists <- list(
    name = "candidate_exists",
    passed = TRUE,
    details = "Candidate TLF file exists",
    path = cand_path
  )

  file_size <- file.info(cand_path)$size
  if (is.na(file_size) || file_size == 0L) {
    checks$file_nonempty <- list(
      name = "file_nonempty",
      passed = FALSE,
      details = "Candidate TLF file is empty (0 bytes)"
    )
    return(output_assessment(
      target_id = t_id,
      target_key = t_key,
      kind = "tlf",
      required = required,
      passed = FALSE,
      status = "unreadable",
      has_reference = FALSE,
      reference_passed = FALSE,
      has_assertions = length(assertions) > 0L,
      dimensions = dimensions,
      checks = checks,
      differences = diffs,
      candidate_path = cand_path,
      reference_path = NA_character_
    ))
  }

  checks$file_nonempty <- list(
    name = "file_nonempty",
    passed = TRUE,
    details = sprintf("File size: %d bytes", file_size)
  )

  ext <- tolower(tools::file_ext(cand_path))
  if (!nzchar(ext)) ext <- tolower(tools::file_ext(t_key))

  req_text <- assertions$required_text %||% comparison_rules$required_text %||% character()
  has_unavail <- FALSE

  # 1. PDF format checks
  if (ext == "pdf") {
    raw_head <- readBin(cand_path, what = "raw", n = min(file_size, 1024L))
    is_pdf_head <- length(raw_head) >= 5L && identical(raw_head[seq_len(5L)], charToRaw("%PDF-"))

    checks$header_valid <- list(
      name = "header_valid",
      passed = is_pdf_head,
      details = if (is_pdf_head) "Valid %PDF- header" else "Missing %PDF- header"
    )

    tail_n <- min(file_size, 2048L)
    con <- file(cand_path, "rb")
    seek(con, where = max(0L, file_size - tail_n), origin = "start")
    tail_bytes <- readBin(con, what = "raw", n = tail_n)
    close(con)
    # A complete PDF ends with the line %%EOF. A file that still holds the
    # startxref pointer but not that line was cut off, so the pointer alone
    # proves nothing. The end of a PDF can hold compressed data, which may
    # contain a zero byte, so the marker is looked for in the bytes and not
    # in a string. The marker has a line of its own: a line end comes right
    # before it, and only line ends and blanks may follow it.
    eof_at <- max(0L, grepRaw("%%EOF", tail_bytes, fixed = TRUE, all = TRUE))
    is_pdf_tail <- eof_at > 1L &&
      tail_bytes[[eof_at - 1L]] %in% charToRaw("\n\r") &&
      all(tail_bytes[-seq_len(eof_at + 4L)] %in% charToRaw("\n\r \t"))

    checks$trailer_valid <- list(
      name = "trailer_valid",
      passed = is_pdf_tail,
      details = if (is_pdf_tail) "PDF ends with the %%EOF line" else
        "The file does not end with a %%EOF line of its own"
    )

    if (length(req_text) > 0L) {
      force_unavail <- isTRUE(comparison_rules$force_text_extractor_unavailable)
      extracted_text <- NULL
      if (!force_unavail) {
        if (requireNamespace("pdftools", quietly = TRUE)) {
          extracted_text <- tryCatch(pdftools::pdf_text(cand_path), error = function(e) NULL)
        }
        if (is.null(extracted_text)) {
          raw_full <- readBin(cand_path, what = "raw", n = min(file_size, 512L * 1024L))
          full_str <- tryCatch(rawToChar(raw_full), error = function(e) "")
          if (nzchar(full_str) && all(vapply(req_text, function(rt) grepl(tolower(rt), tolower(full_str), fixed = TRUE), logical(1)))) {
            extracted_text <- full_str
          }
        }
      }

      if (is.null(extracted_text)) {
        has_unavail <- TRUE
        checks$text_extraction <- list(
          name = "text_extraction",
          status = "unavailable",
          passed = NA,
          details = "PDF text extractor unavailable"
        )
      } else {
        combined_text <- paste(extracted_text, collapse = "\n")
        missing_text <- req_text[!vapply(req_text, function(rt) grepl(tolower(rt), tolower(combined_text), fixed = TRUE), logical(1))]
        if (length(missing_text) > 0L) {
          checks$required_text <- list(
            name = "required_text",
            passed = FALSE,
            missing_text = missing_text,
            details = paste0("Missing required text: ", paste(missing_text, collapse = ", "))
          )
        } else {
          checks$required_text <- list(
            name = "required_text",
            passed = TRUE,
            details = "All required text found in PDF"
          )
        }
      }
    }

  # 2. RTF format checks
  } else if (ext == "rtf") {
    rtf_lines <- readLines(cand_path, warn = FALSE)
    rtf_content <- paste(rtf_lines, collapse = "\n")
    # Reject other formats without decoding their binary content as RTF text.
    starts_rtf <- grepl("^\\s*\\{\\\\rtf", rtf_content, useBytes = TRUE)
    chars <- if (starts_rtf) strsplit(rtf_content, "", useBytes = TRUE)[[1L]] else character()
    open_b <- sum(chars == "{")
    close_b <- sum(chars == "}")
    envelope_ok <- starts_rtf && (open_b > 0L) && (open_b == close_b)

    checks$envelope_valid <- list(
      name = "envelope_valid",
      passed = envelope_ok,
      details = if (envelope_ok) "Valid RTF envelope" else "Invalid RTF envelope or unbalanced braces"
    )

    if (envelope_ok && length(req_text) > 0L) {
      plain_txt <- gsub("\\\\[a-zA-Z0-9]+ ?", " ", rtf_content)
      plain_txt <- gsub("[{}]", "", plain_txt)
      missing_text <- req_text[!vapply(req_text, function(rt) grepl(tolower(rt), tolower(plain_txt), fixed = TRUE), logical(1))]
      if (length(missing_text) > 0L) {
        checks$required_text <- list(
          name = "required_text",
          passed = FALSE,
          missing_text = missing_text,
          details = paste0("Missing required text: ", paste(missing_text, collapse = ", "))
        )
      } else {
        checks$required_text <- list(
          name = "required_text",
          passed = TRUE,
          details = "All required text found in RTF"
        )
      }
    }

  # 3. HTML format checks
  } else if (ext %in% c("html", "htm")) {
    html_lines <- readLines(cand_path, warn = FALSE)
    html_content <- paste(html_lines, collapse = "\n")
    has_html_tags <- grepl("<html|<!doctype html|<table|<body|<head", html_content, ignore.case = TRUE)

    checks$structure_valid <- list(
      name = "structure_valid",
      passed = has_html_tags,
      details = if (has_html_tags) "Valid HTML document structure" else "Invalid HTML document structure"
    )

    if (length(req_text) > 0L) {
      plain_txt <- gsub("<[^>]+>", " ", html_content)
      plain_txt <- gsub("&nbsp;", " ", plain_txt)
      missing_text <- req_text[!vapply(req_text, function(rt) grepl(tolower(rt), tolower(plain_txt), fixed = TRUE), logical(1))]
      if (length(missing_text) > 0L) {
        checks$required_text <- list(
          name = "required_text",
          passed = FALSE,
          missing_text = missing_text,
          details = paste0("Missing required text: ", paste(missing_text, collapse = ", "))
        )
      } else {
        checks$required_text <- list(
          name = "required_text",
          passed = TRUE,
          details = "All required text found in HTML"
        )
      }
    }

  # 4. PNG and JPEG image checks
  } else if (ext %in% c("png", "jpg", "jpeg")) {
    raw_img <- readBin(cand_path, what = "raw", n = min(file_size, 4096L))
    if (ext == "png") {
      png_sig <- as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A))
      is_sig_ok <- length(raw_img) >= 8L && identical(raw_img[1:8], png_sig)
      checks$signature_valid <- list(
        name = "signature_valid",
        passed = is_sig_ok,
        details = if (is_sig_ok) "Valid PNG signature" else "Invalid PNG signature"
      )

      if (is_sig_ok && length(raw_img) >= 24L) {
        w <- readBin(raw_img[17:20], what = "integer", size = 4, endian = "big")
        h <- readBin(raw_img[21:24], what = "integer", size = 4, endian = "big")
        dimensions$width <- w
        dimensions$height <- h
        dim_ok <- !is.na(w) && !is.na(h) && w > 0 && h > 0
        checks$dimensions_valid <- list(
          name = "dimensions_valid",
          passed = dim_ok,
          details = sprintf("Dimensions: %dx%d", w, h)
        )
      }
    } else {
      is_jpg_sig <- length(raw_img) >= 3L && identical(raw_img[1:3], as.raw(c(0xFF, 0xD8, 0xFF)))
      checks$signature_valid <- list(
        name = "signature_valid",
        passed = is_jpg_sig,
        details = if (is_jpg_sig) "Valid JPEG signature" else "Invalid JPEG signature"
      )
    }
    # Text drawn in an image is pixels, so a text requirement cannot be
    # evaluated here. Say so instead of passing the image without looking.
    if (length(req_text) > 0L) {
      has_unavail <- TRUE
      checks$text_extraction <- list(
        name = "text_extraction",
        status = "unavailable",
        passed = NA,
        details = paste0("Required text was not checked: text cannot be read from a .", ext,
          " image. Review this output for: ", paste(req_text, collapse = ", "))
      )
    }
  } else {
    has_unavail <- TRUE
    checks$format_validation <- list(
      name = "format_validation",
      status = "unavailable",
      passed = NA,
      details = paste0("No built-in format validator for ",
        if (nzchar(ext)) paste0(".", ext) else "extensionless report output",
        "; file existence does not verify format, content, or layout. Review this output.")
    )
  }

  # Reference comparison
  ref_path <- output_reference_path(contract, comparison_rules)

  has_ref <- !is.na(ref_path) && nzchar(ref_path)
  ref_passed <- FALSE
  if (has_ref) {
    checks$reference_exists <- reference_file_check(ref_path)
  }
  if (has_ref && isTRUE(checks$reference_exists$passed)) {
    # No TLF content comparator exists yet, so a reference that merely exists
    # is recorded honestly as not compared; it must never count as validation
    # evidence. passed = NA keeps the target flowing without claiming a pass.
    checks$reference_comparison <- list(
      name = "reference_comparison",
      passed = NA,
      details = "Reference file present; TLF content comparison not implemented, not counted as validation evidence"
    )
    diffs$cosmetic <- list("cosmetic_styling_allowance")
  }

  all_checks_passed <- all(vapply(checks, function(chk) {
    if (is.null(chk$passed) || is.na(chk$passed)) TRUE else isTRUE(chk$passed)
  }, logical(1)))

  status <- if (all_checks_passed) {
    if (has_unavail) "needs_review" else "passed"
  } else if (isFALSE(checks$candidate_exists$passed)) {
    "missing_candidate"
  } else if (isFALSE(checks$file_nonempty$passed)) {
    "unreadable"
  } else {
    "failed"
  }

  output_assessment(
    target_id = t_id,
    target_key = t_key,
    kind = "tlf",
    required = required,
    passed = all_checks_passed && !has_unavail,
    status = status,
    has_reference = has_ref && isTRUE(checks$reference_exists$passed),
    reference_passed = ref_passed,
    has_assertions = length(assertions) > 0L,
    dimensions = dimensions,
    checks = checks,
    differences = diffs,
    candidate_path = cand_path,
    reference_path = if (has_ref) ref_path else NA_character_
  )
}

#' Assess all required migration targets and attach contributing lineage evidence
#'
#' Assesses datasets and TLF targets against inferred/declared contracts, evaluates
#' upstream lineage evidence, and promotes only actually covered components within
#' their unchanged bindings.
#'
#' @param contracts Inferred or configured output contracts.
#' @param attempt Migration attempt record.
#' @param graph Dependency graph.
#' @param evidence_histories Named list of component evidence histories.
#' @param comparison_rules Optional comparison rules and tolerance configuration.
#' @param target_results Existing target observations from this same immutable attempt,
#'   when only source-review history has changed.
#' @return Comprehensive assessment record.
#' @noRd
assess_final_outputs <- function(
  contracts,
  attempt,
  graph = NULL,
  evidence_histories = list(),
  comparison_rules = list(),
  target_results = NULL,
  project = NULL
) {
  # Normalize contracts to a data frame or empty contracts
  contract_df <- if (inherits(contracts, "sas2r_output_contracts") || is.data.frame(contracts)) {
    contracts
  } else if (is.list(contracts) && length(contracts) > 0L && is.list(contracts[[1L]])) {
    # list of contract rows
    as.data.frame(do.call(rbind, lapply(contracts, as.data.frame)))
  } else {
    empty_output_contracts()
  }

  # Check execution status from immutable attempt record
  exec_completed <- isTRUE(attempt$completed)
  exec_passed <- isTRUE(attempt$passed) || identical(attempt$exit_status, 0L)
  exec_deferred <- isTRUE(attempt$deferred) || isTRUE(attempt$runtime_deferred) ||
    identical(attempt$status, "deferred") || (!exec_completed && !exec_passed && isTRUE(attempt$reason == "execute_disabled"))

  deferred_ids <- as.character(unlist(attempt$deferred_component_ids %||% character()))
  exec_summary <- list(
    completed = exec_completed,
    passed = exec_passed,
    exit_status = attempt$exit_status %||% (if (exec_passed) 0L else 1L),
    deferred = exec_deferred,
    reason = attempt$reason %||% NA_character_,
    scope = attempt$execution_scope %||% if (length(deferred_ids)) "partial" else "complete",
    deferred_component_ids = deferred_ids,
    untracked_inputs = as.character(unlist(attempt$untracked_inputs))
  )

  assessed_targets <- list()
  all_req_passed <- TRUE
  any_target_missing <- FALSE
  any_target_failed <- FALSE
  has_reference_evaluated <- FALSE
  has_assertions_evaluated <- FALSE

  if (nrow(contract_df) > 0L) {
    report_files <- attempt_report_files(contract_df, attempt)
    # Which columns the generated programs declared as dates, which of them
    # the bundle stored as dates, and which it left as SAS day numbers and
    # why. Reporting only: it changes no check.
    declared_dates <- tryCatch(attempt_declared_dates(attempt), error = function(e) list())
    for (i in seq_len(nrow(contract_df))) {
      c_row <- contract_df[i, ]
      kind <- c_row$kind %||% "dataset"

      res <- target_results[[c_row$target_key]] %||% if (identical(kind, "tlf")) {
        assess_tlf_target(c_row, attempt, comparison_rules, report_files)
      } else if (identical(kind, "file")) {
        candidate <- find_attempt_candidate_file(c_row, attempt, report_files)
        exists <- !is.na(candidate) && file.exists(candidate)
        output_assessment(c_row$target_id, c_row$target_key, "file", isTRUE(c_row$required),
          FALSE, if (exists) "unassessed_file" else "missing_candidate", FALSE, FALSE, FALSE,
          list(file_contract = list(name = "file_contract", passed = FALSE,
            details = if (exists) "File exists; content requires manual review" else "Required file was not produced")),
          list(), candidate, c_row$reference_path)
      } else {
        assess_dataset_target(c_row, attempt, comparison_rules = comparison_rules, project = project)
      }

      # A target whose producer was deferred in this attempt was not executed.
      # That is neither a produced output nor a missing one.
      if (length(deferred_ids) && !is.null(graph)) {
        writers <- graph_output_writers(graph, c_row$target_key, c_row$producer_node_id)
        skipped <- intersect(writers, deferred_ids)
        if (length(skipped)) {
          reasons <- unique(as.character(unlist(attempt$deferred_reasons[skipped])))
          res$status <- "not_executed"
          res$passed <- FALSE
          res$reason <- paste0("Producer not executed in this attempt: ",
            paste(if (length(reasons)) reasons else skipped, collapse = "; "))
        }
      }
      if (identical(kind, "dataset") && !is.na(c_row$logical_name)) {
        res$date_columns <- tryCatch(date_columns_record(declared_dates[[tolower(c_row$logical_name)]],
          res$candidate_path, res$reference_path), error = function(e) NULL)
      }
      assessed_targets[[c_row$target_key]] <- res

      if (isTRUE(c_row$required)) {
        if (!isTRUE(res$passed)) {
          all_req_passed <- FALSE
          if (identical(res$status, "missing_candidate")) any_target_missing <- TRUE
          else if (!res$status %in% c("not_executed", "unassessed_file")) any_target_failed <- TRUE
        }
        if (isTRUE(res$has_reference) && isTRUE(res$reference_passed)) {
          has_reference_evaluated <- TRUE
        }
        # Assertions count as evaluated only when they were judged against an
        # actually-run reference comparison; mere presence of keys/tolerance in
        # a config is comparison configuration, not equivalence evidence.
        if (isTRUE(res$has_assertions) && isTRUE(res$reference_passed)) {
          has_assertions_evaluated <- TRUE
        }
      }
    }
  }

  # Lineage evidence evaluation and component promotion
  updated_histories <- lapply(evidence_histories, record_bundle_execution, attempt = attempt)
  lineage_summaries <- list()
  has_lineage_review_unavail <- FALSE
  has_lineage_review_only <- FALSE
  all_lineage_cids <- character()

  for (t_key in names(assessed_targets)) {
    tgt_res <- assessed_targets[[t_key]]
    c_lineage <- if (!is.null(graph)) {
      lin <- evidence_for_output_lineage(graph, updated_histories, tgt_res$target_id)
      if (length(lin$upstream_components) == 0L && nzchar(tgt_res$target_key)) {
        lin_key <- evidence_for_output_lineage(graph, updated_histories, tgt_res$target_key)
        if (length(lin_key$upstream_components) > 0L) lin <- lin_key
      }
      lin
    } else {
      list(
        target_id = tgt_res$target_id,
        upstream_components = character(),
        min_level = "runtime_verified",
        review_unavailable = FALSE,
        is_blocked = FALSE,
        blockers = character()
      )
    }
    lineage_summaries[[t_key]] <- c_lineage
    assessed_targets[[t_key]]$source_evidence <- stats::setNames(lapply(c_lineage$upstream_components,
      function(cid) source_evidence_summary(updated_histories[[cid]], attempt$population_checks[[cid]])),
      c_lineage$upstream_components)
    if (isFALSE(tgt_res$checks$reference_comparison$passed)) {
      assessed_targets[[t_key]]$reference_issue <- "reference mismatch; cause unresolved"
    }

    if (isTRUE(tgt_res$required)) {
      all_lineage_cids <- unique(c(all_lineage_cids, c_lineage$upstream_components))
      if (isTRUE(c_lineage$review_unavailable)) {
        has_lineage_review_unavail <- TRUE
      }
      if (identical(c_lineage$min_level, "reviewed_only") || isTRUE(c_lineage$has_review_only)) {
        has_lineage_review_only <- TRUE
      }

      # Promote covered upstream components if target passed
      if (isTRUE(tgt_res$passed) && length(c_lineage$upstream_components) > 0L) {
        for (cid in c_lineage$upstream_components) {
          h <- updated_histories[[cid]]
          if (!is.null(h)) {
            ev <- current_component_evidence(h)
            curr_lvl <- ev$level
            if (isTRUE(ev$review_unavailable) || length(ev$blockers)) next

            if (isTRUE(tgt_res$has_reference) && isTRUE(tgt_res$reference_passed)) {
              # Promote to reference_validated
              if (identical(curr_lvl, "reviewed_only") && isTRUE(exec_passed)) {
                h <- promote_component_evidence(h, "runtime_verified", coverage = paste0("call:", cid))
                h <- promote_component_evidence(h, "output_verified", coverage = paste0("output:", t_key))
                h <- promote_component_evidence(h, "reference_validated", basis_id = paste0("reference:", t_key))
              } else if (identical(curr_lvl, "runtime_verified")) {
                h <- promote_component_evidence(h, "output_verified", coverage = paste0("output:", t_key))
                h <- promote_component_evidence(h, "reference_validated", basis_id = paste0("reference:", t_key))
              } else if (identical(curr_lvl, "output_verified")) {
                h <- promote_component_evidence(h, "reference_validated", basis_id = paste0("reference:", t_key))
              }
            } else {
              # Promote to output_verified
              if (identical(curr_lvl, "reviewed_only") && isTRUE(exec_passed)) {
                h <- promote_component_evidence(h, "runtime_verified", coverage = paste0("call:", cid))
                h <- promote_component_evidence(h, "output_verified", coverage = paste0("output:", t_key))
              } else if (identical(curr_lvl, "runtime_verified")) {
                h <- promote_component_evidence(h, "output_verified", coverage = paste0("output:", t_key))
              }
            }
            updated_histories[[cid]] <- h
          }
        }
      }
    }
  }

  # Static lineage attributes target evidence; it cannot exempt a scheduled
  # component from review (macro-generated output names may have no edge).
  scheduled <- unique(c(names(updated_histories), attempt$execution_order))
  has_lineage_review_unavail <- FALSE
  has_lineage_review_only <- FALSE
  lineage_blockers <- character()
  for (cid in scheduled) {
    ev <- current_component_evidence(updated_histories[[cid]])
    lineage_blockers <- unique(c(lineage_blockers, ev$blockers))
    has_lineage_review_unavail <- has_lineage_review_unavail || is.null(ev$level) || isTRUE(ev$review_unavailable)
    has_lineage_review_only <- has_lineage_review_only || identical(ev$level, "reviewed_only")
  }
  unknown_lineage <- !is.null(graph) && any(vapply(names(assessed_targets), function(key)
    isTRUE(assessed_targets[[key]]$required) &&
      !length(lineage_summaries[[key]]$upstream_components), logical(1)))
  unknown_lineage_targets <- if (unknown_lineage) names(assessed_targets)[vapply(names(assessed_targets), function(key)
    isTRUE(assessed_targets[[key]]$required) && !length(lineage_summaries[[key]]$upstream_components), logical(1))] else character()
  if (unknown_lineage) lineage_blockers <- unique(c(lineage_blockers, "unknown_output_lineage"))

  overall_lineage <- list(
    upstream_components = all_lineage_cids,
    unknown_output_targets = unknown_lineage_targets,
    review_unavailable = has_lineage_review_unavail,
    has_review_only = has_lineage_review_only,
    is_blocked = has_lineage_review_unavail || length(lineage_blockers) > 0L,
    blockers = lineage_blockers,
    has_reference_evaluated = has_reference_evaluated,
    has_assertions_evaluated = has_assertions_evaluated
  )

  assessment <- list(
    schema_version = MIGRATION_SCHEMA_VERSION,
    execution = exec_summary,
    targets = assessed_targets,
    contracts = contract_df,
    lineage_evidence = overall_lineage,
    startup_findings = as.character(project$flags$detail[project$flags$kind %in%
      c("autoexec_bindings_deferred", "autoexec_library_shadows_config")]),
    lineage_by_target = lineage_summaries,
    evidence_histories = updated_histories,
    all_required_passed = all_req_passed,
    passing_targets = names(assessed_targets)[vapply(assessed_targets, function(t) isTRUE(t$passed), logical(1))],
    status = "blocked"
  )

  # Derive bundle status
  assessment$status <- derive_bundle_status(assessment)
  structure(assessment, class = "sas2r_bundle_assessment")
}

#' Derive deterministic four-state bundle status from gate assessment
#'
#' Evaluates execution records, target checks, and lineage evidence to derive
#' canonical status: `blocked`, `needs_review`, `migration_ready`, or `validated`.
#' Strictly ignores model-derived fields.
#'
#' @param assessment Gate assessment record or structured status list.
#' @return Canonical status string from `BUNDLE_STATUSES`.
#' @noRd
derive_bundle_status <- function(assessment) {
  if (is.null(assessment) || !is.list(assessment)) {
    return("blocked")
  }

  exec <- assessment$execution %||% list()
  targets <- assessment$targets %||% list()
  lineage <- assessment$lineage_evidence %||% list()

  exec_completed <- isTRUE(exec$completed)
  exec_passed <- isTRUE(exec$passed) || identical(exec$exit_status, 0L)
  exec_deferred <- isTRUE(exec$deferred) || isTRUE(exec$runtime_deferred) ||
    identical(exec$reason, "execute_disabled") || identical(exec$status, "deferred")

  # 1. Check for blocked conditions
  if (!exec_completed && !exec_deferred) {
    return("blocked")
  }
  if (exec_completed && !exec_passed) {
    return("blocked")
  }

  # Inspect target checks
  any_target_missing <- FALSE
  any_target_failed <- FALSE
  any_target_needs_review <- FALSE
  any_required_targets <- FALSE
  all_required_passed <- TRUE
  has_ref_pass <- FALSE
  has_ast_pass <- FALSE

  if (length(targets) > 0L) {
    for (t in targets) {
      req <- if (is.null(t$required)) TRUE else isTRUE(t$required)
      t_passed <- isTRUE(t$passed)
      t_status <- t$status %||% (if (t_passed) "passed" else "failed")

      if (req) {
        any_required_targets <- TRUE
        if (t_status %in% c("needs_review", "unresolved_target", "not_executed", "unassessed_file")) {
          any_target_needs_review = TRUE
          all_required_passed = FALSE
        } else if (t_status %in% c("missing_candidate", "unreadable")) {
          any_target_missing = TRUE
          all_required_passed = FALSE
        } else if (t_status == "failed" || !t_passed) {
          any_target_failed = TRUE
          all_required_passed = FALSE
        }

        # Only an actually-run, passing reference comparison is validation
        # evidence; a passing existence check next to an uncompared reference
        # is not.
        if (isTRUE(t$has_reference) && isTRUE(t$reference_passed)) {
          has_ref_pass = TRUE
        }
        if (isTRUE(t$has_assertions) && t_passed && isTRUE(t$reference_passed)) {
          has_ast_pass = TRUE
        }
      }
    }
  }

  if (any_target_missing || any_target_failed) {
    return("blocked")
  }

  # 2. Check for needs_review conditions
  if (exec_deferred || !any_required_targets || length(assessment$startup_findings)) {
    return("needs_review")
  }
  # A partial attempt executed only part of the configured pipeline. It can
  # be selected and reported, never presented as ready or validated.
  if (identical(exec$scope, "partial") || length(exec$deferred_component_ids)) {
    return("needs_review")
  }
  # The programs read an outside file that was not tracked for changes, so
  # nothing shows that it stayed the same while the run used it.
  if (length(exec$untracked_inputs)) {
    return("needs_review")
  }
  if (isTRUE(lineage$review_unavailable) || isTRUE(lineage$is_blocked)) {
    return("needs_review")
  }
  if (isTRUE(lineage$has_review_only) || identical(lineage$min_level, "reviewed_only")) {
    return("needs_review")
  }
  if (any_target_needs_review) {
    return("needs_review")
  }

  # 3. Check for validated vs migration_ready
  if (!all_required_passed) {
    return("needs_review")
  }

  # validated requires demonstrated equivalence: a reference comparison that
  # ran and passed (directly, via lineage, or via reference-backed assertions).
  has_validation_evidence <- isTRUE(lineage$has_reference_evaluated) ||
    has_ref_pass ||
    has_ast_pass ||
    identical(lineage$min_level, "reference_validated")

  if (has_validation_evidence) {
    return("validated")
  }

  "migration_ready"
}

# All assessment exits serialize the same explanation used by Markdown.
output_assessment <- function(target_id, target_key, kind, required, passed, status,
                              has_reference, reference_passed, has_assertions,
                              checks, differences, candidate_path, reference_path,
                              dimensions = NULL) {
  result <- list(target_id = target_id, target_key = target_key, kind = kind,
    required = required, passed = passed, status = status, has_reference = has_reference,
    reference_passed = reference_passed, has_assertions = has_assertions,
    checks = checks, differences = differences, candidate_path = candidate_path,
    reference_path = reference_path)
  if (!is.null(dimensions)) result$dimensions <- dimensions
  result$reason <- output_checks_reason(result$checks)
  result
}

output_reference_path <- function(contract, rules = list()) {
  path <- contract$reference_path
  if (is_scalar_character(path)) return(path)
  rules$references[[contract$target_key]] %||% rules$reference_path %||% NA_character_
}

reference_file_check <- function(path) {
  directory <- dir.exists(path)
  exists <- file.exists(path) && !directory
  list(name = "reference_exists", passed = exists, path = path,
    details = paste(if (directory) "Reference path is a directory:" else if (exists)
      "Reference file exists:" else "Reference file not found at", path))
}
