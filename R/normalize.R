#' Detect column kind for comparison
#'
#' @param x A vector.
#' @return A character scalar identifying the column kind.
#' @noRd
col_kind <- function(x) {
  if (inherits(x, "haven_labelled")) x <- haven::zap_labels(x)
  if (inherits(x, "Date")) return("date")
  if (inherits(x, "POSIXct")) return("datetime")
  if (inherits(x, "difftime") || inherits(x, "hms")) return("time")
  if (is.factor(x)) return("character")
  if (is.numeric(x)) return("numeric")
  if (is.character(x)) return("character")
  if (is.logical(x)) return("logical")
  if (is.list(x)) return("list")
  class(x)[1]
}

#' Give a dataset read by haven the column attributes every haven version gave
#'
#' haven 2.6.0 and later keep a column's SAS format in a `haven_meta`
#' attribute and say it with its period (`DATE9.`). Earlier versions kept it
#' in `format.sas`, without the period. Every SAS file sas2r reads goes
#' through here, so the code after it sees one form: `format.sas`, and no
#' `haven_meta`. A dataset read by an earlier haven, and one that was never a
#' SAS file, come back unchanged. lib_read() does the same for a generated
#' program, in its own copy because the runtime is a standalone file.
#'
#' @param data A data frame as haven or `readRDS()` returned it.
#' @return `data`, with `haven_meta` removed from it and from its columns.
#' @noRd
haven_legacy_attributes <- function(data) {
  if (!is.data.frame(data)) return(data)
  for (at in seq_along(data)) {
    meta <- attr(data[[at]], "haven_meta", exact = TRUE)
    if (is.null(meta)) next
    x <- data[[at]]
    format <- attr(meta, "format", exact = TRUE)
    attr(x, "haven_meta") <- NULL
    if (is.character(format) && length(format) == 1L && !is.na(format) && nzchar(format)) {
      attr(x, "format.sas") <- sub("[.]$", "", format)
    }
    data[[at]] <- x
  }
  attr(data, "haven_meta") <- NULL
  data
}

#' Normalize column values and record changes
#'
#' @param x A vector.
#' @return A list with `x` (the normalized vector) and `notes` (character vector of operations performed).
#' @noRd
normalize_col <- function(x) {
  notes <- character()
  if (inherits(x, "haven_labelled")) {
    x <- haven::zap_labels(x)
    notes <- c(notes, "zap_labels")
  }
  if (is.factor(x)) {
    x <- as.character(x)
    notes <- c(notes, "factor_to_character")
  }
  if (is.character(x)) {
    enc <- Encoding(x)
    conv <- enc != "bytes"
    if (any(conv)) {
      x[conv] <- enc2utf8(x[conv])
    }
    if (any(enc != "UTF-8" & enc != "unknown" & enc != "bytes")) {
      notes <- c(notes, "enc2utf8")
    }
  }
  list(x = x, notes = notes)
}



#' Align columns between base and comparison datasets
#'
#' @param base Base data.frame or tibble.
#' @param comp Comparison data.frame or tibble.
#' @return A list with `base`, `comp`, `common`, `only_base`, `only_comp`, and `kind_mismatch`.
#' @noRd
align_columns <- function(base, comp) {
  # A frame the caller read with haven 2.6.0 or later says its SAS formats in
  # another attribute. Every comparison starts here, on the form all haven
  # versions share.
  base <- haven_legacy_attributes(base)
  comp <- haven_legacy_attributes(comp)
  original_base_names <- names(base); original_comp_names <- names(comp)
  bn <- tolower(names(base))
  cn <- tolower(names(comp))

  if (anyDuplicated(bn)) {
    dup_b <- unique(bn[duplicated(bn)])
    cli::cli_abort("Base dataset contains duplicated column names after case-folding: {.val {dup_b}}.")
  }
  if (anyDuplicated(cn)) {
    dup_c <- unique(cn[duplicated(cn)])
    cli::cli_abort("Comparison dataset contains duplicated column names after case-folding: {.val {dup_c}}.")
  }

  names(base) <- bn
  names(comp) <- cn
  common <- intersect(bn, cn)

  kinds <- lapply(common, function(v) {
    c(base = col_kind(base[[v]]), comp = col_kind(comp[[v]]))
  })
  bad <- vapply(kinds, function(k) k["base"] != k["comp"], logical(1))

  list(
    base = base,
    comp = comp,
    name_case = bn[bn %in% cn & original_base_names != original_comp_names[match(bn, cn)]],
    common = common,
    only_base = setdiff(bn, cn),
    only_comp = setdiff(cn, bn),
    kind_mismatch = tibble::tibble(
      var = common[bad],
      base_kind = vapply(kinds[bad], `[[`, character(1), "base"),
      comp_kind = vapply(kinds[bad], `[[`, character(1), "comp")
    )
  )
}

