#' Empty alignment context
#'
#' @return An empty alignment context list.
#' @noRd
empty_alignment_context <- function() {
  list(
    by = character(),
    sort = list(vars = character(), descending = logical()),
    merge = list(),
    lineage = list(),
    known_identifiers = character(),
    order_contract = NULL,
    collation = NULL
  )
}

#' Maximum residual group size limit for LSAP solver
#' @noRd
RESIDUAL_GROUP_LIMIT <- 100L

#' Generate row signatures for deterministic multiset grouping
#'
#' @param df A data.frame or tibble.
#' @return A character vector of row signatures.
#' @noRd
row_signatures <- function(df) {
  if (nrow(df) == 0L) return(character(0))
  if (ncol(df) == 0L) return(rep("", nrow(df)))

  col_strs <- lapply(df, function(col) {
    if (is.double(col)) {
      tagged <- haven::is_tagged_na(col)
      # Element-wise: format() chooses one representation for the whole
      # vector, so the same value would hash differently in two frames whose
      # other values differ in magnitude.
      out <- sprintf("%.17g", col)
      if (any(tagged)) {
        out[tagged] <- paste0(".tag_", haven::na_tag(col[tagged]))
      }
      out[is.na(col) & !tagged] <- ".NA"
      out
    } else {
      out <- as.character(col)
      out[is.na(col)] <- "\x01_NA_\x01"
      out
    }
  })

  do.call(paste, c(col_strs, sep = "\x1f"))
}

#' Check if two data frames have identical rows
#'
#' @param df1 First data frame.
#' @param df2 Second data frame.
#' @return Logical scalar.
#' @noRd
is_same_rows <- function(df1, df2) {
  if (nrow(df1) != nrow(df2) || ncol(df1) != ncol(df2)) return(FALSE)
  if (nrow(df1) == 0L) return(TRUE)
  for (i in seq_along(df1)) {
    c1 <- df1[[i]]
    c2 <- df2[[i]]
    same <- na_equal(c1, c2)
    if (is.double(c1) && is.double(c2)) same <- same & na_tags_match(c1, c2)
    if (!all(same)) return(FALSE)
  }
  TRUE
}

#' Normalize comparison frame column names and values
#'
#' Converts column names to lowercase, checks for duplicates, normalizes
#' character strings and factors, and preserves haven tagged NAs.
#'
#' @param df A data.frame or tibble.
#' @param profile A comparison profile (default `compare_profile()`).
#' @return A normalized tibble.
#' @noRd
normalize_output_frame <- function(df, profile = compare_profile()) {
  abort_if(!is.data.frame(df),
    "Expected a data.frame or tibble, got {.cls {class(df)}}.", "sas2r_invalid_frame_error")

  col_names <- tolower(names(df))
  if (anyDuplicated(col_names)) {
    dup_cols <- unique(col_names[duplicated(col_names)])
    cli::cli_abort("Dataset contains duplicated column names after case-folding: {.val {dup_cols}}.",
                   class = "sas2r_duplicate_column_error")
  }

  pad_is_cosmetic <- identical(profile$padding, "cosmetic")
  sas_null_na <- isTRUE(profile$sas_null_equals_na)

  supported_kinds <- c("numeric", "date", "datetime", "time", "character", "logical")
  kinds <- character(ncol(df))
  names(kinds) <- col_names
  notes <- list()
  norm_cols <- list()

  for (i in seq_along(df)) {
    nm <- col_names[i]
    col <- df[[i]]
    col_notes <- character()

    if (inherits(col, "haven_labelled")) {
      col <- haven::zap_labels(col)
      col_notes <- c(col_notes, "zap_labels")
    }

    if (is.factor(col)) {
      col <- as.character(col)
      col_notes <- c(col_notes, "factor_to_character")
    }

    k <- col_kind(col)
    kinds[nm] <- k

    if (is.character(col)) {
      enc <- Encoding(col)
      conv <- enc != "bytes"
      if (any(conv)) {
        col[conv] <- enc2utf8(col[conv])
      }
      if (any(enc != "UTF-8" & enc != "unknown" & enc != "bytes")) {
        col_notes <- c(col_notes, "enc2utf8")
      }
      if (pad_is_cosmetic) {
        col <- sub(" +$", "", col)
      }
      if (sas_null_na) {
        blank <- is.na(col) | !nzchar(col)
        sp <- which(startsWith(col, " "))
        if (length(sp) > 0L) blank[sp] <- blank[sp] | grepl("^ *$", col[sp])
        col[blank] <- NA_character_
      }
    }

    norm_cols[[nm]] <- col
    notes[[nm]] <- col_notes
  }

  unsupported <- kinds[!kinds %in% supported_kinds]
  out <- if (length(norm_cols) > 0L) {
    tibble::as_tibble(norm_cols, .name_repair = "minimal")
  } else {
    tibble::tibble()
  }

  attr(out, "kinds") <- kinds
  attr(out, "unsupported_kinds") <- unsupported
  attr(out, "notes") <- notes
  out
}

#' Infer candidate alignment keys from source contracts and heuristics
#'
#' Forms ordered, deduplicated candidate sets from BY clauses, latest PROC SORT,
#' merge keys, creator lineage, and known identifier columns visible in the schema.
#'
#' @param reference Reference data frame or tibble.
#' @param candidate Candidate data frame or tibble.
#' @param context Optional alignment context list.
#' @return A list of candidate key descriptors with `keys` and `provenance`.
#' @noRd
infer_alignment_keys <- function(reference, candidate, context = NULL) {
  ref_cols <- tolower(names(reference))
  cand_cols <- tolower(names(candidate))
  common_cols <- intersect(ref_cols, cand_cols)

  candidates <- list()
  seen_signatures <- character()

  add_candidate <- function(keys, provenance) {
    keys <- tolower(as.character(keys))
    keys <- keys[nzchar(keys)]
    if (length(keys) == 0L || !all(keys %in% common_cols)) return()

    sig <- paste(keys, collapse = "\t")
    if (sig %in% seen_signatures) return()

    seen_signatures <<- c(seen_signatures, sig)
    candidates[[length(candidates) + 1L]] <<- list(keys = keys, provenance = provenance)
  }
  # A context entry is a plain vector of names, or a list holding them in one of
  # the named fields.
  listed <- function(entry, fields = "vars") {
    as.character(if (is.list(entry)) Find(Negate(is.null), entry[fields]) else entry)
  }

  # 1. Keys the user configured come first: they are row identity.
  add_candidate(context$configured_keys, "configured")

  # 2. Keys from BY, SORT, MERGE and the creator lineage, then single BY and
  # SORT variables.
  add_candidate(listed(context$by), "by")
  add_candidate(listed(context$sort), "sort")
  add_candidate(listed(context$merge, c("by", "keys")), "merge")
  add_candidate(listed(context$lineage, "keys"), "lineage")
  for (v in listed(context$by)) add_candidate(v, "by_subset")
  for (v in listed(context$sort)) add_candidate(v, "sort_subset")

  # 3. Known identifiers, alone and together.
  known_vars <- tolower(as.character(context$known_identifiers))
  known_vars <- known_vars[nzchar(known_vars) & known_vars %in% common_cols]
  for (kv in known_vars) add_candidate(kv, "known_identifiers")
  add_candidate(known_vars, "known_identifiers")

  # 4. Usual clinical keys, from the simplest to the most specific. The first
  # group named varies slowest.
  present <- function(...) intersect(c(...), common_cols)
  subject <- present("usubjid", "subjid", "id", "subject", "row_id", "record_id")
  visit <- present("avisitn", "visitnum", "avisit", "visit")
  param <- present("paramcd", "paramn", "param", "parm")
  dates <- present("adt", "adtm", "astdt", "aendt", "date", "dt")
  combine <- function(...) {
    grid <- rev(expand.grid(rev(list(...)), stringsAsFactors = FALSE))
    for (i in seq_len(nrow(grid))) add_candidate(unlist(grid[i, ]), "heuristic")
  }
  combine(subject)
  combine(subject, common_cols[grepl("seq$", common_cols)])
  combine(subject, param, visit)
  combine(subject, param, dates)
  combine(subject, visit)
  combine(subject, param)
  combine(present("studyid"), subject)

  candidates
}

#' Validate an alignment key candidate across reference and candidate frames
#'
#' Requires all key columns to exist on both sides with matching column kinds,
#' and checks uniqueness of key tuples independently on reference and candidate.
#'
#' @param reference Reference data frame or tibble.
#' @param candidate Candidate data frame or tibble.
#' @param keys Character vector of key column names.
#' @param profile Comparison profile; key validity must be judged under the
#'   same normalization rules as the comparison the keys gate.
#' @param normalized `TRUE` when `reference` and `candidate` are already the
#'   output of [normalize_output_frame()] under `profile`. Normalization is
#'   idempotent, so re-running it would only cost a full pass over both frames
#'   -- once per candidate key, on top of the caller's own pass.
#' @return A list with validation results and matched row pairs if valid.
#' @noRd
validate_alignment_key <- function(reference, candidate, keys,
                                   profile = compare_profile(),
                                   normalized = FALSE) {
  keys <- tolower(as.character(keys))
  keys <- keys[nzchar(keys)]

  result <- function(reason, valid = FALSE, unique_reference = valid, unique_candidate = valid,
                     pairs = tibble::tibble(reference_row = integer(), candidate_row = integer()),
                     only_reference = seq_len(nrow(reference)),
                     only_candidate = seq_len(nrow(candidate))) {
    list(keys = keys, valid = valid, unique_reference = unique_reference,
         unique_candidate = unique_candidate, reason = reason, pairs = pairs,
         only_reference = only_reference, only_candidate = only_candidate)
  }

  if (length(keys) == 0L) return(result("empty_keys"))
  if (!all(keys %in% tolower(names(reference))) || !all(keys %in% tolower(names(candidate)))) {
    return(result("missing_columns"))
  }

  ref_norm <- if (normalized) reference else normalize_output_frame(reference, profile = profile)
  cand_norm <- if (normalized) candidate else normalize_output_frame(candidate, profile = profile)

  for (k in keys) {
    if (col_kind(ref_norm[[k]]) != col_kind(cand_norm[[k]])) return(result("type_mismatch"))
  }

  ref_k <- ref_norm[keys]
  cand_k <- cand_norm[keys]
  unique_ref <- nrow(ref_norm) == 0L || !vctrs::vec_duplicate_any(ref_k)
  unique_cand <- nrow(cand_norm) == 0L || !vctrs::vec_duplicate_any(cand_k)
  if (!unique_ref || !unique_cand) {
    reason <- if (unique_cand) "duplicate_reference" else if (unique_ref) "duplicate_candidate" else "duplicate_both"
    return(result(reason, unique_reference = unique_ref, unique_candidate = unique_cand))
  }
  if (nrow(ref_norm) == 0L && nrow(cand_norm) == 0L) return(result("unique_key", TRUE))

  m <- vctrs::vec_match(ref_k, cand_k)
  matched_ref <- which(!is.na(m))
  matched_cand <- m[matched_ref]
  result("unique_key", TRUE,
    pairs = tibble::tibble(reference_row = as.integer(matched_ref),
                           candidate_row = as.integer(matched_cand)),
    only_reference = which(is.na(m)),
    only_candidate = setdiff(seq_len(nrow(cand_norm)), matched_cand))
}

#' Key columns that, taken alone, keep unpaired rows apart
#'
#' Row matching ran to its end and left rows over on both sides. For each key
#' column this pairs the left-over rows on the other key columns through
#' [validate_alignment_key()], so a key value is equal, missing or repeated
#' here exactly as it is in the comparison. A column is recorded when the
#' other columns name one left-over row on each side and at least one of the
#' resulting pairs differs on the column left out. A column whose removal
#' leaves a repeated key is ambiguous and is not recorded; neither is a
#' difference that takes two key columns to explain. A row can count toward
#' more than one column, so the counts are not to be added up.
#'
#' The record holds column names and counts, never a key value. It changes
#' neither the pairing nor the verdict.
#'
#' @param ref_norm,cand_norm Normalized reference and candidate frames.
#' @param alignment The result of [align_output_rows()] for those frames.
#' @return A list with one record per recorded key column -- `key`,
#'   `pair_without` (the pairs found without it that differ on it),
#'   `missing_reference` and `missing_generated` (the left-over rows where it
#'   is missing) -- or `NULL` when no column is recorded.
#' @noRd
unpaired_key_evidence <- function(ref_norm, cand_norm, alignment) {
  keys <- as.character(alignment$selected_keys %||% character())
  only_ref <- alignment$only_reference
  only_cand <- alignment$only_candidate
  # Matching that stopped at a size limit can leave rows of one key on both sides.
  if (!identical(alignment$resource_state, "complete") || length(keys) < 2L ||
      !length(only_ref) || !length(only_cand)) return(NULL)
  # A diagnostic beside the comparison: it must never stop one.
  tryCatch({
    ref <- ref_norm[only_ref, keys, drop = FALSE]
    cand <- cand_norm[only_cand, keys, drop = FALSE]
    records <- lapply(keys, function(key) {
      without <- validate_alignment_key(ref, cand, setdiff(keys, key), normalized = TRUE)
      if (!isTRUE(without$valid)) return(NULL)
      pairs <- sum(!vctrs::vec_equal(ref[[key]][without$pairs$reference_row],
        cand[[key]][without$pairs$candidate_row], na_equal = TRUE))
      if (pairs > 0L) list(key = key, pair_without = pairs,
        missing_reference = sum(is.na(ref[[key]])), missing_generated = sum(is.na(cand[[key]])))
    })
    records <- Filter(Negate(is.null), records)
    if (length(records)) records
  }, error = function(e) NULL)
}

#' Match exact normalized row multisets within groups or whole datasets
#'
#' Within each duplicate key group—or the entire frame when keyless—hashes normalized full
#' rows, pairs identical hash/value groups deterministically by original row number, and extracts
#' remaining residuals.
#'
#' @param ref_norm Normalized reference data frame or tibble.
#' @param cand_norm Normalized candidate data frame or tibble.
#' @param ref_rows Integer vector of reference row indices to consider.
#' @param cand_rows Integer vector of candidate row indices to consider.
#' @param cols Character vector of columns to compare (default NULL uses common columns).
#' @return A list containing `pairs` (tibble of reference_row, candidate_row),
#'   `ref_residuals` (integer vector), and `cand_residuals` (integer vector).
#' @noRd
match_row_multisets <- function(ref_norm, cand_norm,
                                ref_rows = seq_len(nrow(ref_norm)),
                                cand_rows = seq_len(nrow(cand_norm)),
                                cols = NULL) {
  ref_rows <- as.integer(ref_rows)
  cand_rows <- as.integer(cand_rows)

  cols <- intersect(cols %||% names(ref_norm), intersect(names(ref_norm), names(cand_norm)))

  if (length(ref_rows) == 0L || length(cand_rows) == 0L || length(cols) == 0L) {
    return(list(
      pairs = tibble::tibble(reference_row = integer(), candidate_row = integer()),
      ref_residuals = ref_rows,
      cand_residuals = cand_rows
    ))
  }

  sub_ref <- ref_norm[ref_rows, cols, drop = FALSE]
  sub_cand <- cand_norm[cand_rows, cols, drop = FALSE]

  sig_ref <- row_signatures(sub_ref)
  sig_cand <- row_signatures(sub_cand)

  occurrence <- function(signatures) {
    group <- match(signatures, unique(signatures))
    order <- order(group, method = "radix")
    counts <- integer(length(group))
    counts[order] <- sequence(tabulate(group))
    counts
  }
  reference <- data.frame(signature = sig_ref, occurrence = occurrence(sig_ref))
  candidate <- data.frame(signature = sig_cand, occurrence = occurrence(sig_cand))
  matched <- vctrs::vec_match(reference, candidate)
  have <- which(!is.na(matched))
  used <- matched[have]
  list(pairs = tibble::tibble(reference_row = ref_rows[have], candidate_row = cand_rows[used]),
       ref_residuals = ref_rows[is.na(matched)], cand_residuals = cand_rows[setdiff(seq_along(cand_rows), used)])
}

#' Bounded minimum-cost residual assignment via LSAP
#'
#' Computes optimal assignment between residual reference and candidate rows using
#' `clue::solve_LSAP`. Checks for ambiguity and enforces group size caps.
#'
#' @param ref_norm Normalized reference data frame or tibble.
#' @param cand_norm Normalized candidate data frame or tibble.
#' @param ref_residuals Integer vector of reference row indices.
#' @param cand_residuals Integer vector of candidate row indices.
#' @param cols Character vector of column names to compare.
#' @param profile Comparison profile.
#' @param cap Maximum residual group size allowed for LSAP assignment.
#' @return A list containing `pairs`, `only_reference`, `only_candidate`,
#'   `ambiguous`, `ambiguous_groups`, and `resource_state`.
#' @importFrom clue solve_LSAP
#' @noRd
minimum_cost_residual_pairs <- function(ref_norm, cand_norm,
                                        ref_residuals, cand_residuals,
                                        cols = NULL,
                                        profile = compare_profile(),
                                        cap = RESIDUAL_GROUP_LIMIT) {
  ref_residuals <- as.integer(ref_residuals)
  cand_residuals <- as.integer(cand_residuals)
  n_r <- length(ref_residuals)
  n_c <- length(cand_residuals)

  cols <- intersect(cols %||% names(ref_norm), intersect(names(ref_norm), names(cand_norm)))
  result <- function(pairs = tibble::tibble(reference_row = integer(), candidate_row = integer()),
                     only_reference = ref_residuals, only_candidate = cand_residuals,
                     ambiguous_groups = tibble::tibble(), resource_state = "complete") {
    list(pairs = pairs, only_reference = only_reference, only_candidate = only_candidate,
         ambiguous = nrow(ambiguous_groups) > 0L, ambiguous_groups = ambiguous_groups,
         resource_state = resource_state)
  }

  if (n_r == 0L || n_c == 0L) return(result())

  # Large groups that agree once both sides are sorted need no assignment.
  if (n_r == n_c && n_r > cap && length(cols)) {
    order_rows <- function(df, rows) rows[do.call(order, c(unname(as.list(df[rows, cols, drop = FALSE])), list(na.last = TRUE, method = "radix")))]
    pairs <- tibble::tibble(reference_row = order_rows(ref_norm, ref_residuals), candidate_row = order_rows(cand_norm, cand_residuals))
    differences <- diff_aligned_cells(ref_norm[cols], cand_norm[cols], pairs, profile = profile)
    if (sum(differences$vars$n_mismatch) == 0L) return(result(pairs, integer(), integer()))
  }

  if (max(n_r, n_c) > cap) return(result(resource_state = "residual_group_limit"))

  C <- matrix(0.0, nrow = n_r, ncol = n_c)
  for (v in cols) {
    col_ref <- ref_norm[[v]][ref_residuals]
    col_cand <- cand_norm[[v]][cand_residuals]
    k <- col_kind(col_ref)
    tol <- effective_tol(profile, v)
    rel_tol <- if (k == "numeric" || !is.null(profile$overrides[[tolower(v)]]$rel)) tol$rel else 0.0
    number <- function(x) if (k == "time") as.numeric(x, units = "secs") else as.numeric(unclass(x))
    cost <- if (k %in% c("numeric", "date", "datetime", "time")) function(vr, vc) {
      if (is.na(vr) && is.na(vc)) {
        if (na_tags_match(vr, vc)) 0 else 0.5
      } else if (is.na(vr) || is.na(vc)) {
        1
      } else if (num_equal(number(vr), number(vc), tol$abs, rel_tol)) 0 else 1
    } else if (k == "character") function(vr, vc) {
      switch(chr_classify(vr, vc, sas_null_equals_na = isTRUE(profile$sas_null_equals_na)),
             equal = 0, padding = 0.1, case = 0.2, 1)
    } else function(vr, vc) if (na_equal(vr, vc)) 0 else 1
    for (i in seq_len(n_r)) for (j in seq_len(n_c)) {
      C[i, j] <- C[i, j] + cost(col_ref[i], col_cand[j])
    }
  }

  # Assign the smaller side. Forbidding each chosen pair in turn shows whether
  # another assignment costs the same, which makes the pairing ambiguous.
  flip <- n_r > n_c
  M <- if (flip) t(C) else C
  rows <- seq_len(nrow(M))
  sol <- as.vector(clue::solve_LSAP(M))
  cost <- sum(M[cbind(rows, sol)])
  penalty <- sum(abs(M)) + 1e5
  ambiguous <- FALSE
  for (i in rows) {
    M_mod <- M
    M_mod[i, sol[i]] <- penalty
    sol_alt <- as.vector(clue::solve_LSAP(M_mod))
    if (isTRUE(all.equal(sum(M[cbind(rows, sol_alt)]), cost)) && !identical(sol_alt, sol)) {
      ambiguous <- TRUE
      break
    }
  }

  matched_ref <- if (flip) ref_residuals[sol] else ref_residuals
  matched_cand <- if (flip) cand_residuals else cand_residuals[sol]
  o <- order(matched_ref, matched_cand)
  result(
    tibble::tibble(reference_row = as.integer(matched_ref[o]),
                   candidate_row = as.integer(matched_cand[o])),
    as.integer(sort(setdiff(ref_residuals, matched_ref))),
    as.integer(sort(setdiff(cand_residuals, matched_cand))),
    if (ambiguous) tibble::tibble(group_id = 1L, n_reference = n_r, n_candidate = n_c,
      cost = cost, reason = "ambiguous_alignment") else tibble::tibble()
  )
}

#' Produce integer row order permutation following SAS sort and missing semantics
#'
#' @param x A vector, list, data frame, or tibble to sort.
#' @param descending Logical vector indicating sort direction per column.
#' @param collation Character collation sequence (default NULL or "standard"; if "unknown", returns "unknown_collation").
#' @return An integer vector representing row ordering permutation, or "unknown_collation".
#' @noRd
sas_order_key <- function(x, descending = FALSE, collation = NULL) {
  if (identical(collation, "unknown")) {
    return("unknown_collation")
  }

  listed <- is.data.frame(x) || (is.list(x) && !inherits(x, "POSIXlt") && !inherits(x, "Date"))
  cols <- if (listed) as.data.frame(x) else list(x)
  if (!length(cols)) return(integer(0))
  if (length(descending) < length(cols)) descending <- rep_len(descending, length(cols))
  order_args <- list()
  for (i in seq_along(cols)) {
    order_args <- c(order_args, make_sas_order_keys(cols[[i]], isTRUE(descending[i])))
  }
  do.call(order, order_args)
}

#' Helper to generate multi-component sort keys for SAS ordering
#' @noRd
make_sas_order_keys <- function(col, descending = FALSE) {
  if (is.factor(col)) col <- as.character(col)

  if (is.numeric(col)) {
    if (is.double(col)) {
      is_tag <- haven::is_tagged_na(col)
      is_ord_na <- is.na(col) & !is_tag
      tag_val <- haven::na_tag(col)
    } else {
      is_tag <- rep(FALSE, length(col))
      is_ord_na <- is.na(col)
      tag_val <- rep(NA_character_, length(col))
    }

    is_under <- is_tag & (tolower(tag_val) == "_")
    is_letter <- is_tag & (tolower(tag_val) %in% letters)

    let_rank <- integer(length(col))
    if (any(is_letter)) {
      let_rank[is_letter] <- vapply(tolower(tag_val[is_letter]), function(t) utf8ToInt(t) - utf8ToInt("a") + 1L, integer(1))
    }

    # Ascending: ._ first, then ., then .A to .Z, then numbers.
    ranks <- if (descending) 4:1 else 1:4
    cat_group <- integer(length(col))
    cat_group[is_under] <- ranks[[1L]]
    cat_group[is_ord_na] <- ranks[[2L]]
    cat_group[is_letter] <- ranks[[3L]]
    cat_group[!is.na(col)] <- ranks[[4L]]

    sub_rank <- integer(length(col))
    sub_rank[is_letter] <- if (descending) 27L - let_rank[is_letter] else let_rank[is_letter]

    val <- col
    val[is.na(col)] <- 0
    return(list(cat_group, sub_rank, if (descending) -val else val))
  }
  if (is.character(col)) {
    key <- sub(" +$", "", col)
    missing <- is.na(col) | !nzchar(key)
    key[missing] <- ""
  } else {
    key <- xtfrm(col)
    missing <- is.na(col)
  }
  list(ifelse(missing != descending, 1L, 2L), if (descending) -xtfrm(key) else key)
}

#' Analyze dataset row order independently of content equivalence
#'
#' @param reference Reference data frame or tibble.
#' @param candidate Candidate data frame or tibble.
#' @param pairs Matched pairs tibble (reference_row, candidate_row).
#' @param context Optional alignment context list.
#' @return A list containing order analysis metadata.
#' @examples
#' ref <- data.frame(id = 1:3, v = c("a", "b", "c"))
#' cand <- data.frame(id = c(3, 1, 2), v = c("c", "a", "b"))
#' pairs <- tibble::tibble(reference_row = 1:3, candidate_row = c(2L, 3L, 1L))
#'
#' # Content is equivalent; only the row order differs.
#' res <- analyze_output_order(ref, cand, pairs,
#'   context = list(order_contract = list(vars = "id", descending = FALSE)))
#' res$order_equivalent
#' res$reason
#' @export
analyze_output_order <- function(reference, candidate, pairs, context = NULL) {
  # A stated order contract always matters; a SORT or BY only when it names
  # variables. A BY carries no directions of its own.
  contract <- context$order_contract
  source <- contract %||% context$sort %||% context$by
  vars <- if (is.list(source)) source$vars else source
  meaningful <- !is.null(contract) || length(vars) > 0L
  stated <- if (meaningful && is.list(source) && !(is.null(contract) && is.null(context$sort))) {
    source$descending
  }
  vars <- tolower(as.character(vars))
  descending <- stated %||% rep(FALSE, length(vars))
  if (length(descending) < length(vars)) descending <- rep_len(descending, length(vars))

  n_ref <- nrow(reference)
  n_cand <- nrow(candidate)
  n_pairs <- if (is.data.frame(pairs)) nrow(pairs) else 0L

  content_equivalent <- (n_ref == n_cand) && (n_pairs == n_ref)
  verdict <- function(reason, content = content_equivalent, order = FALSE) {
    list(meaningful = meaningful, content_equivalent = content, order_equivalent = order,
         variables = vars, descending = descending, missing_policy = "sas_missing_first",
         reason = reason)
  }

  if (n_ref == 0L || n_cand == 0L) {
    both_empty <- n_ref == 0L && n_cand == 0L
    return(verdict("insufficient_evidence", both_empty, both_empty))
  }
  if (content_equivalent && all(pairs$reference_row == pairs$candidate_row) &&
      all(pairs$reference_row == seq_len(n_ref))) {
    return(verdict("same_order", order = TRUE))
  }
  if (identical(context$collation, "unknown")) return(verdict("unknown_collation"))

  names(reference) <- tolower(names(reference)); names(candidate) <- tolower(names(candidate))
  if (length(vars) == 0L || !all(vars %in% names(reference)) || !all(vars %in% names(candidate))) {
    return(verdict(if (meaningful) "insufficient_evidence" else "incidental_reorder"))
  }

  ref_k <- reference[vars]
  cand_k <- candidate[vars]
  sorted_as <- function(frame, order) is_same_rows(frame, frame[order, , drop = FALSE])

  r_order <- function(frame) do.call(order, c(lapply(seq_along(vars), function(i) {
    key <- frame[[vars[i]]]
    if (!is.numeric(key)) key <- xtfrm(key)
    if (descending[i]) -key else key
  }), na.last = TRUE))
  has_na_in_keys <- any(vapply(ref_k, anyNA, logical(1))) || any(vapply(cand_k, anyNA, logical(1)))

  if (has_na_in_keys && sorted_as(ref_k, sas_order_key(ref_k, descending = descending)) &&
      sorted_as(cand_k, r_order(cand_k)) &&
      !sorted_as(cand_k, sas_order_key(cand_k, descending = descending))) {
    return(verdict("sas_missing_placement"))
  }
  if (is_same_rows(ref_k, cand_k)) return(verdict("unstable_ties"))
  verdict(if (meaningful) "genuine_order_difference" else "incidental_reorder")
}

#' Construct a row alignment object
#'
#' @param method Character string describing alignment method.
#' @param candidate_keys List of candidate key descriptors.
#' @param selected_keys Character vector of chosen key variables.
#' @param pairs Data frame of matched pairs (reference_row, candidate_row).
#' @param only_reference Integer vector of unmatched reference rows.
#' @param only_candidate Integer vector of unmatched candidate rows.
#' @param duplicate_groups Summary of duplicate groups if any.
#' @param ambiguous_groups Summary of ambiguous groups if any.
#' @param order List of order metadata.
#' @param resource_state Resource status string.
#' @return An object of class `sas2r_row_alignment`.
#' @noRd
new_row_alignment <- function(method, candidate_keys, selected_keys, pairs,
                              only_reference, only_candidate,
                              duplicate_groups, ambiguous_groups, order,
                              resource_state = "complete") {
  structure(list(
    method = method,
    candidate_keys = candidate_keys,
    selected_keys = selected_keys,
    key_unique_reference = identical(method, "unique_key"),
    key_unique_candidate = identical(method, "unique_key"),
    pairs = pairs,
    only_reference = as.integer(only_reference),
    only_candidate = as.integer(only_candidate),
    duplicate_groups = duplicate_groups,
    ambiguous_groups = ambiguous_groups,
    order = order,
    resource_state = resource_state
  ), class = "sas2r_row_alignment")
}

#' @export
print.sas2r_row_alignment <- function(x, ...) {
  cli::cli_h1("sas2r row alignment")
  cli::cli_text("{.field method}: {x$method}")
  if (length(x$selected_keys) > 0L) {
    cli::cli_text("{.field selected_keys}: {paste(x$selected_keys, collapse = ', ')}")
  } else {
    cli::cli_text("{.field selected_keys}: <none>")
  }
  cli::cli_text("{.field matched_pairs}: {nrow(x$pairs)}")
  cli::cli_text("{.field only_reference}: {length(x$only_reference)}")
  cli::cli_text("{.field only_candidate}: {length(x$only_candidate)}")
  if (is.data.frame(x$duplicate_groups) && nrow(x$duplicate_groups) > 0L) {
    cli::cli_text("{.field duplicate_groups}: {nrow(x$duplicate_groups)}")
  }
  if (is.data.frame(x$ambiguous_groups) && nrow(x$ambiguous_groups) > 0L) {
    cli::cli_text("{.field ambiguous_groups}: {nrow(x$ambiguous_groups)}")
  }
  cli::cli_text("{.field resource_state}: {x$resource_state}")
  invisible(x)
}

#' Align reference and candidate output rows by source-derived keys
#'
#' Automatically infers credible candidate keys from source contracts (BY, SORT,
#' merge, lineage) and schema identifiers without requiring manual key configuration.
#' Keys configured for the comparison (`context$configured_keys`) come first and,
#' when usable, are not replaced by an inferred key. When they repeat, the first
#' other candidate that makes them unique on both sides refines them: rows pair
#' on the configured keys plus that candidate, so never across different
#' configured key values. A configured key group in which both sides hold rows
#' the refined key cannot pair is matched by content instead, as every group is
#' when no candidate refines the configured keys.
#' Handles unique keys, duplicate keys, and keyless datasets with multiset and residual
#' assignment.
#'
#' @param reference Reference data frame or tibble.
#' @param candidate Candidate data frame or tibble.
#' @param context Optional alignment context list.
#' @param profile Comparison profile (default `compare_profile()`).
#' @param normalized `TRUE` when `reference` and `candidate` are already the
#'   output of [normalize_output_frame()] under `profile`. The normalized pair
#'   is then threaded down into [validate_alignment_key()] instead of being
#'   re-derived once per candidate key.
#' @return An object of class `sas2r_row_alignment`.
#' @noRd
align_output_rows <- function(reference, candidate, context = NULL,
                              profile = compare_profile(),
                              normalized = FALSE) {
  ref_norm <- if (normalized) reference else normalize_output_frame(reference, profile = profile)
  cand_norm <- if (normalized) candidate else normalize_output_frame(candidate, profile = profile)

  candidate_descriptors <- infer_alignment_keys(ref_norm, cand_norm, context = context)

  unusable <- c("empty_keys", "missing_columns", "type_mismatch")
  evaluated_candidates <- list()
  evaluate <- function(keys, provenance, keep = function(v) TRUE) {
    v <- validate_alignment_key(ref_norm, cand_norm, keys, profile = profile, normalized = TRUE)
    if (keep(v)) evaluated_candidates[[length(evaluated_candidates) + 1L]] <<- list(
      keys = keys, provenance = provenance, unique_reference = v$unique_reference,
      unique_candidate = v$unique_candidate, valid = v$valid, reason = v$reason)
    v
  }
  aligned <- function(method, keys, pairs, only_reference, only_candidate,
                      duplicate_groups = tibble::tibble(), ambiguous_groups = tibble::tibble(),
                      resource_state = "complete") {
    new_row_alignment(method, evaluated_candidates, keys, pairs, only_reference, only_candidate,
      duplicate_groups, ambiguous_groups,
      analyze_output_order(ref_norm, cand_norm, pairs, context = context), resource_state)
  }
  aligned_by_key <- function(keys, v) {
    aligned("unique_key", keys, v$pairs, v$only_reference, v$only_candidate)
  }

  # `selected` pairs rows by itself. `grouping` is the usable key that splits
  # the rows into the most groups, for when no key does.
  selected <- grouping <- NULL
  best_groups <- -1L
  for (cand in candidate_descriptors) {
    v <- evaluate(cand$keys, cand$provenance)
    if (is.null(selected) && isTRUE(v$valid)) selected <- list(keys = cand$keys, validation = v)
    if (!v$reason %in% unusable) {
      groups <- min(length(unique(row_signatures(ref_norm[cand$keys]))), length(unique(row_signatures(cand_norm[cand$keys]))))
      if (groups > best_groups) {
        grouping <- cand$keys
        best_groups <- groups
      }
    }
  }

  # Configured keys are the user's statement of row identity. When they can
  # pair rows at all (present on both sides with one type), they are the keys:
  # unique, they were selected above as the first candidate; repeated, rows are
  # matched inside each configured key group, and no inferred key that happens
  # to be unique may pair rows across different configured key values.
  configured <- Filter(function(e) identical(e$provenance, "configured"), evaluated_candidates)
  refined <- NULL
  if (length(configured) && !isTRUE(configured[[1L]]$valid) &&
      !configured[[1L]]$reason %in% unusable) {
    selected <- NULL
    grouping <- configured[[1L]]$keys
    # A repeating configured key does not say which rows of a group belong
    # together. The first other candidate that makes the configured keys unique
    # on both sides does. It can only pair rows that agree on the configured
    # keys, because the refined key contains them.
    for (cand in candidate_descriptors) {
      if (identical(cand$provenance, "configured")) next
      keys <- union(grouping, cand$keys)
      v <- evaluate(keys, "configured_refined", keep = function(v) isTRUE(v$valid))
      if (!isTRUE(v$valid)) next
      refined <- list(keys = keys, validation = v)
      break
    }
  }

  # 1. A key that is unique on both sides
  if (!is.null(selected)) return(aligned_by_key(selected$keys, selected$validation))

  # 2. Rows matched by content, inside each group of a repeating key or, with no
  # usable key, across the whole frames
  key_pairs <- NULL
  common <- intersect(names(ref_norm), names(cand_norm))
  content_ref <- seq_len(nrow(ref_norm))
  content_cand <- seq_len(nrow(cand_norm))

  if (is.null(grouping)) {
    ref_groups <- list(content_ref)
    cand_groups <- list(content_cand)
    keys <- "<all>"
  } else {
    ref_key_sig <- row_signatures(ref_norm[grouping])
    cand_key_sig <- row_signatures(cand_norm[grouping])

    if (!is.null(refined)) {
      # The refining key decides a configured key group when it leaves rows
      # unpaired on at most one side: those rows are missing or extra. A group
      # with unpaired rows on both sides is one where the two sides disagree on
      # the refining key's values, so the whole group is matched by content.
      v <- refined$validation
      disputed <- intersect(ref_key_sig[v$only_reference], cand_key_sig[v$only_candidate])
      if (!length(disputed)) return(aligned_by_key(refined$keys, v))
      content_ref <- which(ref_key_sig %in% disputed)
      content_cand <- which(cand_key_sig %in% disputed)
      settled <- !(v$pairs$reference_row %in% content_ref | v$pairs$candidate_row %in% content_cand)
      key_pairs <- v$pairs[settled, , drop = FALSE]
    }

    # Keep split order, but match only keys present on both sides. Index the
    # groups once instead of repeatedly searching two lists by name.
    ref_by_k <- split(content_ref, ref_key_sig[content_ref])
    cand_by_k <- split(content_cand, cand_key_sig[content_cand])
    keys <- intersect(names(ref_by_k), names(cand_by_k))
    ref_groups <- ref_by_k[match(keys, names(ref_by_k))]
    cand_groups <- cand_by_k[match(keys, names(cand_by_k))]
  }

  cols <- setdiff(common, grouping)
  pair_parts <- list()
  if (!is.null(key_pairs) && nrow(key_pairs)) pair_parts[[1L]] <- key_pairs
  ambiguous <- limited <- list()
  for (i in seq_along(keys)) {
    r_rows <- ref_groups[[i]]
    c_rows <- cand_groups[[i]]
    if (!length(r_rows) || !length(c_rows)) next
    exact <- match_row_multisets(ref_norm, cand_norm, r_rows, c_rows, cols = cols)
    if (nrow(exact$pairs)) pair_parts[[length(pair_parts) + 1L]] <- exact$pairs
    if (!length(exact$ref_residuals) || !length(exact$cand_residuals)) next

    rest <- minimum_cost_residual_pairs(ref_norm, cand_norm, exact$ref_residuals,
                                        exact$cand_residuals, cols = cols, profile = profile)
    if (nrow(rest$pairs)) pair_parts[[length(pair_parts) + 1L]] <- rest$pairs
    if (nrow(rest$ambiguous_groups)) ambiguous[[length(ambiguous) + 1L]] <- rest$ambiguous_groups
    if (identical(rest$resource_state, "residual_group_limit")) {
      limited[[length(limited) + 1L]] <- tibble::tibble(
        key = keys[i],
        n_reference = length(if (is.null(grouping)) exact$ref_residuals else r_rows),
        n_candidate = length(if (is.null(grouping)) exact$cand_residuals else c_rows),
        resource_state = "residual_group_limit")
    }
  }

  # Unpaired rows include one-sided groups, leftovers and groups over the cap.
  # Compute them once instead of growing two vectors inside the group loop.
  bound <- function(frames) if (length(frames)) vctrs::vec_rbind(!!!frames) else tibble::tibble()
  pairs <- bound(pair_parts)
  pairs <- if (nrow(pairs)) pairs[order(pairs$reference_row, pairs$candidate_row), , drop = FALSE] else
    tibble::tibble(reference_row = integer(), candidate_row = integer())
  aligned(if (is.null(grouping)) "keyless_multiset" else "duplicate_key_multiset",
    grouping %||% character(), pairs,
    setdiff(seq_len(nrow(ref_norm)), pairs$reference_row),
    setdiff(seq_len(nrow(cand_norm)), pairs$candidate_row),
    duplicate_groups = bound(limited), ambiguous_groups = bound(ambiguous),
    resource_state = if (length(limited)) "residual_group_limit" else "complete")
}
