# Runtime helpers: PROC SORT and MERGE. Part of the runtime every translated
# program carries; see ?sas2r_runtime.

#' Sort a dataset the way PROC SORT does
#'
#' Stable, with missing values lowest under SAS collation; `by` is matched to
#' column names case-insensitively, and variables named in `descending` are
#' sorted in reverse. Special missing values sort as SAS orders them: `._`,
#' `.`, then `.A` to `.Z`, all below any number. A factor BY column is ordered
#' by its values as character, and a BY name that matches more than one column
#' is refused. A BY name that matches no column is an error even when there are
#' no rows to sort.
#'
#' @param df A data frame.
#' @param by Character vector of BY variables.
#' @param descending Character vector of those BY variables to sort descending.
#' @param nodupkey `TRUE` for `PROC SORT NODUPKEY`: after sorting, keep the
#'   first row of each BY value. BY values are equal as SAS compares them:
#'   trailing blanks are ignored, a blank character value equals a missing
#'   one, and special missing values are distinct.
#' @param ... Ignored.
#' @return `df` reordered, without the later rows of a repeated BY value when
#'   `nodupkey` is `TRUE`.
#' @family runtime helpers
#' @examples
#' sas_sort(data.frame(id = c(2, NA, 1)), by = "id")
#' sas_sort(data.frame(id = c(2, NA, 1)), by = "id", descending = "id")
#' sas_sort(data.frame(id = c("B", "A ", "A"), row = 1:3), by = "id", nodupkey = TRUE)
#' @export
sas_sort <- function(df, by, descending = character(), nodupkey = FALSE, ...) {
  # Rank of each SAS missing value, used to order BY values: NA where x is not
  # missing, 0 for ._, 1 for . (an untagged NA or NaN), 2-27 for .A-.Z. Special
  # missing values are haven tagged NAs; haven reads them with lower-case tags
  # while R code may write upper-case ones, so tags compare case-insensitively.
  # A tag outside ._ and .A-.Z ranks as an ordinary missing value.
  sas2r_missing_rank <- function(x) {
    out <- rep(NA_integer_, length(x))
    miss <- is.na(x)
    out[miss] <- 1L
    if (is.double(x) && any(miss)) {
      tag <- tolower(haven::na_tag(x[miss]))
      tag[is.na(tag)] <- "."
      rank <- match(tag, c("_", ".", letters)) - 1L
      rank[is.na(rank)] <- 1L
      out[miss] <- rank
    }
    out
  }
  # Every BY variable is resolved before the empty-data return: PROC SORT
  # refuses a missing BY variable whether or not there are rows to sort.
  idx <- vapply(by, function(v) {
    hit <- which(tolower(names(df)) == tolower(v))
    if (!length(hit)) {
      stop("sas_sort: by variable not found in dataset: ", v, call. = FALSE)
    }
    # SAS names are case-insensitive, so two columns that differ only by case
    # leave the BY variable undefined: refuse, as sas_merge() does.
    if (length(hit) > 1L) {
      stop("sas_sort: by variable ", v, " matches more than one column in the dataset: ",
           paste(names(df)[hit], collapse = ", "), call. = FALSE)
    }
    hit
  }, integer(1))
  if (nrow(df) == 0L) return(df)
  cols <- lapply(seq_along(by), function(i) {
    v <- by[[i]]
    x <- df[[idx[[i]]]]
    # SAS has no factors: order a factor by its values, not its level codes,
    # so the order agrees with how sas_merge() matches the same key.
    if (is.factor(x)) x <- as.character(x)
    desc <- tolower(v) %in% tolower(descending)
    if (is.double(x)) {
      # SAS orders ._ < . < .A < ... < .Z < every number: missing values take
      # their rank 0-27 and numbers rank above them.
      key <- as.double(sas2r_missing_rank(x))
      present <- is.na(key)
      key[present] <- 28 + rank(xtfrm(x[present]), ties.method = "min")
      return(if (desc) -key else key)
    }
    if (is.character(x)) {
      x <- sub(" +$", "", x)
      x[x == "" & !is.na(x)] <- NA_character_
      x <- match(x, sort(unique(x), method = "radix", na.last = NA))
    }
    # Every missing value is the same BY value and the smallest one. rank()
    # would give each missing value a position of its own, and a later BY
    # variable could then not order the rows that share it.
    key <- rank(xtfrm(x), na.last = "keep", ties.method = "min")
    key[is.na(key)] <- 0
    if (desc) -key else key
  })
  ord <- do.call(order, c(cols, list(method = "radix")))
  if (isTRUE(nodupkey) && length(ord) > 1L) {
    # NODUPKEY keeps the first row of each BY value. Two rows hold the same
    # BY values exactly when they have the same sort key in every BY variable:
    # the key ignores trailing blanks, gives a blank and a missing character
    # value one position, and keeps special missing values apart. The rows
    # are ordered by these keys, so equal ones are next to each other.
    n <- length(ord)
    repeated <- rep(TRUE, n - 1L)
    for (key in cols) repeated <- repeated & key[ord[-1L]] == key[ord[-n]]
    ord <- ord[c(TRUE, !repeated)]
  }
  out <- df[ord, , drop = FALSE]
  # PROC SORT moves observations and leaves the variables as they are. Taking
  # rows from a plain vector drops its label and format; put back what the
  # column had.
  for (i in seq_along(out)) {
    had <- attributes(df[[i]])
    lost <- setdiff(names(had), c(names(attributes(out[[i]])), "names", "dim", "dimnames"))
    for (name in lost) attr(out[[i]], name) <- had[[name]]
  }
  out
}

#' Merge two datasets the way MERGE ... BY does
#'
#' `MERGE a b; BY by;` with `IN=` semantics selected by `keep`: `"both"`
#' (`in_a and in_b`), `"left"` (`in_a`), `"right"` (`in_b`), `"left_only"`,
#' `"right_only"`, `"full"`. Where both datasets carry a non-key column the
#' later dataset's value wins, columns follow statement order, and rows follow
#' SAS BY ordering. BY values match as SAS compares them: trailing blanks are
#' ignored, a blank character value equals a missing one, special missing
#' values are distinct, and variable names match without regard to case.
#' Each variable keeps its label and format, taken from the first dataset
#' that has one.
#'
#' A BY group is read as SAS reads it, observation by observation: row `k` of
#' the group holds row `k` of each dataset, and a dataset with no more rows
#' keeps the values of its last one, so the group has as many rows as its
#' longer side. A variable both datasets carry holds the value read last: with
#' many rows in `a` and one in `b`, the value from `b` is on the first row of
#' the group only. Where both datasets repeat a BY value, the rows are paired
#' in order, and the SAS note "MERGE statement has more than one data set with
#' repeats of BY values" is signalled as a message and listed in a run's
#' report. A statement that changes a variable read from the dataset that has
#' run out changes the retained value for the rest of the group in SAS;
#' translate such a step with that in mind.
#' A BY variable that is numeric in one input and character in the other is
#' refused, as SAS refuses it, and so are column names whose case makes the
#' match ambiguous (a BY variable matching two columns of one input, or two
#' columns of `b` that differ only by case matching one column of `a`).
#' Where both inputs supply a column, a factor is combined as character unless
#' both carry it as a factor with the same levels.
#' Do not pre-create missing columns on one input when the other input supplies
#' them: that invents an overlap. Preserve genuine overlapping source columns;
#' never drop one to make the merge look like a join.
#' Values from an input can be retained within a BY group, but reset to missing
#' at the next BY group. If an input has no row for a key, its unique columns
#' are missing for that key; never fill them from a preceding key.
#'
#' @param a,b Data frames, in statement order.
#' @param by Character vector of BY variables.
#' @param keep Which rows to keep; see Description.
#' @param ... Ignored.
#' @return The merged data frame.
#' @family runtime helpers
#' @examples
#' a <- data.frame(id = c(1, 2), x = c("a", "b"))
#' b <- data.frame(id = c(2, 3), y = c("B", "C"))
#' sas_merge(a, b, by = "id", keep = "full")
#' sas_merge(a, b, by = "id", keep = "both")
#' events <- data.frame(id = c(1, 1, 2), event = c("a", "b", "c"))
#' subjects <- data.frame(id = c(1, 2), base = c(10, 20))
#' sas_merge(events, subjects, by = "id", keep = "left") # three events remain
#' # A shared column beside a repeated key: the single row is read once.
#' visits <- data.frame(id = c(1, 1), site = c("A", "B"))
#' sas_merge(visits, data.frame(id = 1, site = "Z"), by = "id")
#' @export
sas_merge <- function(a, b, by,
                      keep = c("full", "both", "left", "right", "left_only",
                               "right_only"), ...) {
  # The BY columns of df rewritten for matching only, the way SAS compares BY
  # values. Character (and factor) values: trailing blanks never distinguish
  # values, and a blank value is the missing one, so trailing spaces are dropped
  # and NA becomes "". Leading blanks still count. Double values: every missing
  # value becomes one NA and a companion column carries its lower-case special
  # missing tag, because .A and . are distinct BY values that vctrs would
  # otherwise treat as equal. Other columns are unchanged.
  sas2r_by_key <- function(df, cols) {
    key <- as.data.frame(df[cols])
    for (i in seq_along(cols)) {
      x <- key[[i]]
      if (is.character(x) || is.factor(x)) {
        x <- sub(" +$", "", as.character(x))
        x[is.na(x)] <- ""
        key[[i]] <- x
      } else if (is.double(x)) {
        key[[paste0(".sas2r_tag_", i)]] <- tolower(haven::na_tag(x))
        x[is.na(x)] <- NA_real_
        key[[i]] <- x
      }
    }
    key
  }
  keep <- match.arg(keep)
  # SAS variable names are case-insensitive: find each BY variable in both
  # inputs, then spell every column of b the way a spells it.
  idx_a <- match(tolower(by), tolower(names(a)))
  idx_b <- match(tolower(by), tolower(names(b)))
  absent <- by[is.na(idx_a) | is.na(idx_b)]
  if (length(absent)) {
    stop("sas_merge: by variable not found in dataset: ", absent[1], call. = FALSE)
  }
  # Refuse what case-insensitive matching cannot decide: a BY variable that
  # matches two columns of one input, or two columns of b that a's spelling
  # would merge into one. Case-only pairs nothing renames are left alone.
  for (v in by) for (nm in list(names(a), names(b))) {
    hits <- nm[tolower(nm) == tolower(v)]
    if (length(hits) > 1L) {
      stop("sas_merge: by variable ", v, " matches more than one column in a dataset: ",
           paste(hits, collapse = ", "), call. = FALSE)
    }
  }
  a_pos <- match(tolower(names(b)), tolower(names(a)))
  renamed <- names(b)
  renamed[!is.na(a_pos)] <- names(a)[a_pos[!is.na(a_pos)]]
  for (v in unique(renamed[duplicated(renamed)])) {
    from <- unique(names(b)[renamed == v])
    if (length(from) > 1L) {
      stop("sas_merge: columns ", paste(from, collapse = ", "),
           " of the second dataset both match column ", v, " of the first",
           call. = FALSE)
    }
  }
  names(b) <- renamed
  # SAS refuses a BY variable that is character in one input and numeric in
  # the other. Dates count as numeric; factors count as character.
  is_chr <- function(x) is.character(x) || is.factor(x)
  is_num <- function(x) is.numeric(x) || is.double(x)
  for (i in seq_along(by)) {
    xa <- a[[idx_a[i]]]; xb <- b[[idx_b[i]]]
    if ((is_chr(xa) && is_num(xb)) || (is_num(xa) && is_chr(xb))) {
      stop("sas_merge: by variable ", by[i],
           " is numeric in one dataset and character in the other", call. = FALSE)
    }
  }
  by <- names(a)[idx_a]
  # SAS has no factors. Where both inputs supply a column, a factor on either
  # side is combined as character: assigning between a factor and a character
  # vector, or between factors with different levels, writes level codes or NA.
  # Factors that share their levels combine correctly and are left alone.
  for (v in intersect(names(a), names(b))) {
    fa <- is.factor(a[[v]]); fb <- is.factor(b[[v]])
    if ((fa || fb) && !(fa && fb && setequal(levels(a[[v]]), levels(b[[v]])))) {
      if (fa) a[[v]] <- as.character(a[[v]])
      if (fb) b[[v]] <- as.character(b[[v]])
    }
  }
  # Keys are compared through sas2r_by_key(); the returned values stay as given.
  # One group id per row serves the pairing of both inputs.
  ids <- vctrs::vec_group_id(sas2r_by_key(rbind(a[by], b[by]), by))
  ids_a <- ids[seq_len(nrow(a))]
  ids_b <- ids[nrow(a) + seq_len(nrow(b))]
  # SAS reads a BY group observation by observation: on each pass the next
  # row of a, then the next row of b, while that dataset still has rows in the
  # group. A dataset with no more rows keeps the values of its last one. So
  # the group has as many rows as its longer side, row k holds row k of each
  # side (the last row once a side has run out), and a variable both supply
  # holds the value read last: b's while b still has a row, then a's.
  n_groups <- if (length(ids)) max(ids) else 0L
  n_a <- tabulate(ids_a, n_groups)
  n_b <- tabulate(ids_b, n_groups)
  rows_a <- split(seq_along(ids_a), factor(ids_a, levels = seq_len(n_groups)))
  rows_b <- split(seq_along(ids_b), factor(ids_b, levels = seq_len(n_groups)))
  n_out <- pmax(n_a, n_b)
  group <- rep.int(seq_len(n_groups), n_out)
  pass <- sequence(n_out)
  row_of <- function(rows, n) {
    at <- rep(NA_integer_, length(group))
    has <- n[group] > 0L
    if (!any(has)) return(at)
    first <- cumsum(c(0L, n))[group[has]]
    at[has] <- unlist(rows, use.names = FALSE)[first + pmin(pass[has], n[group[has]])]
    at
  }
  from_a <- row_of(rows_a, n_a)
  from_b <- row_of(rows_b, n_b)
  read_b <- pass <= n_b[group]
  repeats <- sum(n_a > 1L & n_b > 1L)
  if (repeats > 0L) {
    # SAS writes this note to its log and goes on. A run reads the notes of
    # each program from the registry environment; see sas_uninitialized().
    env <- tryCatch(sas2r_registry_env(), error = function(e) NULL)
    if (!is.null(env)) {
      notes <- get0(".sas2r_log_notes", envir = env, inherits = FALSE)
      if (!is.list(notes)) notes <- list()
      notes[[length(notes) + 1L]] <- list(note = "merge_repeats",
        by = paste(by, collapse = " "), groups = repeats)
      assign(".sas2r_log_notes", notes, envir = env)
    }
    message(structure(class = c("sas2r_merge_repeats", "message", "condition"),
      list(message = "NOTE: MERGE statement has more than one data set with repeats of BY values.\n",
           call = NULL, by = by, groups = repeats)))
  }
  # Each attribute of a variable comes from the first dataset that has it.
  # Taking rows from a plain vector drops them, so they are put back last.
  with_attributes <- function(value, ...) {
    for (from in list(...)) {
      had <- attributes(from)
      lost <- setdiff(names(had), c(names(attributes(value)), "names", "dim", "dimnames"))
      for (name in lost) attr(value, name) <- had[[name]]
    }
    value
  }
  a_cols <- names(a); b_cols <- names(b)
  # SAS output shape: columns follow the contributing datasets in statement
  # order.
  out_cols <- c(a_cols, setdiff(b_cols, a_cols))
  m <- lapply(out_cols, function(v) {
    if (!v %in% b_cols) return(a[[v]][from_a])
    if (!v %in% a_cols) return(b[[v]][from_b])
    value <- b[[v]][from_b]
    value[!read_b] <- a[[v]][from_a][!read_b]
    value
  })
  ina <- n_a[group] > 0L; inb <- n_b[group] > 0L
  rows <- switch(keep, both = ina & inb, left = ina, right = inb,
                 left_only = ina & !inb, right_only = inb & !ina, full = ina | inb)
  m <- structure(m, names = out_cols, row.names = .set_row_names(length(group)),
                 class = "data.frame")
  m <- m[rows, , drop = FALSE]
  for (v in out_cols) m[[v]] <- with_attributes(m[[v]], a[[v]], b[[v]])
  # Rows follow the BY ordering under SAS collation (missing lowest, stable),
  # which sas_sort already implements; the rows of a group stay in the order
  # they were read.
  sas_sort(m, by = by)
}

#' Read several datasets one after the other, as `SET` with several datasets
#'
#' `sas_set(a, b, c)` is `SET a b c;`: every row of the first dataset, then
#' every row of the second, and so on. The variables stand in the order SAS
#' meets them, each under the name the first dataset gives it (names match in
#' any letter case). A dataset that lacks a variable gives missing values for
#' it, and a dataset with no rows still supplies its variables. Each variable
#' keeps its label and SAS format from the first dataset that has one;
#' `dplyr::bind_rows()` drops them. A variable that is character in one
#' dataset and numeric in another stops the step, as it does in SAS.
#'
#' R character columns have no length, so no value is cut here: where the SAS
#' source fixes a shorter length, apply [sas_attrib()] to the result. For
#' `SET a b; BY id;` sort the result: `sas_sort(sas_set(a, b), by = "id")`
#' keeps the rows of `a` before those of `b` within each BY value.
#'
#' @param ... Data frames, in statement order.
#' @param id `NULL`, or the name of a column to add that holds, for each row,
#'   the position of the dataset it came from (1 for the first), for `IN=` and
#'   `INDSNAME=` logic.
#' @return One data frame holding the rows of every dataset.
#' @seealso [sas_attrib()], [sas_merge()], [sas2r_runtime]
#' @examples
#' screen <- data.frame(USUBJID = c("01", "02"), aval = c(1, 2))
#' week2 <- data.frame(usubjid = "01", visit = "WEEK 2", aval = 3)
#' sas_set(screen, week2, id = "source")
#' @export
sas_set <- function(..., id = NULL) {
  inputs <- list(...)
  if (!length(inputs) || !all(vapply(inputs, is.data.frame, logical(1)))) {
    stop("sas_set(): give one data frame for each dataset of the SET statement, in statement order",
         call. = FALSE)
  }
  spelled <- unlist(lapply(inputs, names), use.names = FALSE)
  vars <- spelled[!duplicated(tolower(spelled))]
  if (!is.null(id) && (!is.character(id) || length(id) != 1L || is.na(id) ||
      !grepl("^[A-Za-z_][A-Za-z0-9_]*$", id) || tolower(id) %in% tolower(vars))) {
    stop("sas_set(): id is one variable name that no dataset carries", call. = FALSE)
  }
  rows <- vapply(inputs, nrow, integer(1))
  # A column that is missing in every row carries no SAS type in R.
  untyped <- function(x) is.logical(x) && all(is.na(x))
  columns <- lapply(vars, function(var) {
    pieces <- lapply(inputs, function(df) {
      at <- match(tolower(var), tolower(names(df)))
      if (is.na(at)) NULL else df[[at]]
    })
    present <- Filter(Negate(is.null), pieces)
    typed <- Filter(Negate(untyped), present)
    is_text <- vapply(typed, function(x) is.character(x) || is.factor(x), logical(1))
    if (any(is_text) && !all(is_text)) {
      stop("sas_set(): variable ", var, " is character in one dataset and numeric in another, ",
           "which SAS rejects", call. = FALSE)
    }
    like <- if (length(typed)) typed[[1L]] else present[[1L]]
    for (i in seq_along(pieces)) {
      if (is.null(pieces[[i]]) || (untyped(pieces[[i]]) && length(typed))) {
        pieces[[i]] <- vctrs::vec_init(like, rows[[i]])
      }
    }
    value <- tryCatch(do.call(vctrs::vec_c, unname(pieces)), error = function(e)
      stop("sas_set(): variable ", var, " cannot be read from every dataset: ",
           conditionMessage(e), call. = FALSE))
    # Each attribute from the first dataset that has it. What makes a vector a
    # factor, a date or a labelled value is left to the combination above.
    for (piece in present) {
      had <- attributes(piece)
      for (name in setdiff(names(had), c(names(attributes(value)), "names", "dim", "dimnames",
          "class", "levels", "labels", "tzone", "units", "na_values", "na_range"))) {
        attr(value, name) <- had[[name]]
      }
    }
    value
  })
  if (!is.null(id)) {
    columns[[length(columns) + 1L]] <- rep.int(seq_along(inputs), rows)
    vars <- c(vars, id)
  }
  structure(columns, names = vars, row.names = .set_row_names(sum(rows)),
    class = intersect(class(inputs[[1L]]), c("sas2r_dataset", "tbl_df", "tbl", "data.frame")))
}

#' Give variables the length, type and label a DATA step declares
#'
#' `sas_attrib()` applies what `LENGTH`, `ATTRIB` and `LABEL` declare. A
#' character length (`"$20"`) cuts longer values to that many characters, as
#' SAS cuts a value on assignment; nothing is padded. A numeric length (`"8"`)
#' leaves the numbers as they are. A declared variable the data frame lacks is
#' created missing, of the declared type, after the existing columns. A label
#' becomes the column's `label` attribute, which [lib_write()] saves; a blank
#' label removes it. A variable that is numeric in the data and declared
#' character, or the reverse, stops the step, as it does in SAS. SAS formats
#' are declared in [lib_write()], not here.
#'
#' Call it when the step's values are final. Declare a length only where the
#' SAS source fixes it: a `LENGTH` or `ATTRIB` that stands before the variable
#' is first read or assigned, or the length SAS takes from the first
#' assignment to a new character variable (for a quoted literal, the
#' literal's length). A `LENGTH` for a variable that `SET` or `MERGE` has
#' already read changes nothing in SAS: write none. Where the step reads the
#' variable again after assigning it, cut the value at that assignment too.
#'
#' @param df A data frame.
#' @param lengths `NULL`, or a named character vector giving each variable its
#'   SAS length: `"$20"` for a character variable, `"8"` for a numeric one.
#' @param labels `NULL`, or a named character vector giving each variable its
#'   label. Each name is a column of `df` or a variable `lengths` declares.
#' @return `df` with the declared lengths and labels applied. Names match
#'   columns in any letter case.
#' @seealso [sas_set()], [sas_uninitialized()], [sas2r_runtime]
#' @examples
#' adsl <- data.frame(usubjid = c("01", "02"), arm = c("Placebo", "Active drug"))
#' out <- sas_attrib(adsl, lengths = c(arm = "$6", agegr1 = "$5"),
#'   labels = c(arm = "Planned Arm"))
#' out
#' attr(out$arm, "label")
#' @export
sas_attrib <- function(df, lengths = NULL, labels = NULL) {
  if (!is.data.frame(df)) stop("sas_attrib(): df must be a data frame", call. = FALSE)
  named <- function(x) is.character(x) && !anyNA(x) && !is.null(names(x)) &&
    all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", names(x)))
  if (!is.null(lengths) && !(named(lengths) && all(grepl("^(\\$[1-9][0-9]*|[2-8])\\.?$", lengths)))) {
    stop('sas_attrib(): lengths is a named character vector such as c(usubjid = "$20", aval = "8")',
         call. = FALSE)
  }
  if (!is.null(labels) && !named(labels)) {
    stop('sas_attrib(): labels is a named character vector such as c(aval = "Analysis Value")',
         call. = FALSE)
  }
  for (given in list(lengths, labels)) {
    twice <- names(given)[duplicated(tolower(names(given)))]
    if (length(twice)) stop("sas_attrib(): name each variable once; ", twice[[1L]],
                            " is named twice", call. = FALSE)
  }
  column <- function(name) match(tolower(name), tolower(names(df)))
  absent <- names(labels)[is.na(column(names(labels))) &
    !tolower(names(labels)) %in% tolower(names(lengths))]
  if (length(absent)) {
    stop("sas_attrib(): a label needs its variable; the data frame has no ",
         paste(absent, collapse = ", "), " and lengths does not declare it", call. = FALSE)
  }
  for (name in names(lengths)) {
    spec <- sub("\\.$", "", lengths[[name]])
    declared_text <- startsWith(spec, "$")
    at <- column(name)
    if (is.na(at)) {
      df[[name]] <- rep(if (declared_text) NA_character_ else NA_real_, nrow(df))
      next
    }
    value <- df[[at]]
    is_text <- is.character(value) || is.factor(value)
    if (is_text != declared_text && !(is.logical(value) && all(is.na(value)))) {
      stop("sas_attrib(): variable ", name, " is ",
           if (is_text) "character" else "numeric", " in the data and declared ",
           if (declared_text) "character" else "numeric", " (", lengths[[name]], "), which SAS rejects",
           call. = FALSE)
    }
    if (!declared_text) {
      if (is.logical(value)) df[[at]] <- rep(NA_real_, nrow(df))
      next
    }
    had <- attributes(value)
    shortened <- substr(as.character(value), 1L, as.integer(sub("^\\$", "", spec)))
    for (attribute in setdiff(names(had), c("names", "dim", "dimnames", "class", "levels"))) {
      attr(shortened, attribute) <- had[[attribute]]
    }
    df[[at]] <- shortened
  }
  for (name in names(labels)) {
    at <- column(name)
    attr(df[[at]], "label") <- if (grepl("^ *$", labels[[name]])) NULL else labels[[name]]
  }
  df
}
