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
#' A variable of both inputs that is numeric in one and character in the other
#' is refused, as SAS refuses it, and so are column names whose case makes the
#' match ambiguous (a BY variable matching two columns of one input, or two
#' columns of `b` that differ only by case matching one column of `a`).
#' Where both inputs supply a column, a factor is combined as character unless
#' both carry it as a factor with the same levels, and a column R cannot give
#' one type, a date beside a plain number for one, stops the step: give it the
#' same type in both first. A character variable takes the length its first
#' dataset declares through [sas_attrib()]; see [sas_set()].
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
  # What describes a variable (its label, its format) comes from the first
  # dataset that has it; what makes a vector a date, a factor or a labelled
  # value is left to the values themselves.
  variables <- union(names(a), names(b))
  described <- structure(names = variables, lapply(variables, function(v) {
    of <- function(x) {
      had <- attributes(x)
      had[setdiff(names(had), c("names", "dim", "dimnames", "class", "levels", "labels", "tzone",
                                "units", "na_values", "na_range", "sas2r_length"))]
    }
    first <- of(a[[v]]); second <- of(b[[v]])
    c(first, second[setdiff(names(second), names(first))])
  }))
  # The length sas_attrib() declared for a column, or NA; see sas_set(). The
  # first dataset that has a variable fixes its length.
  declared_length <- function(x, name) {
    width <- attr(x, "sas2r_length", exact = TRUE)
    if (!is.character(x) || !is.integer(width) || length(width) != 1L || is.na(width) ||
        !identical(names(width), tolower(name))) return(NA_integer_)
    held <- enc2utf8(x[!is.na(x)])
    if (length(held) && max(nchar(held, type = "bytes")) > width) return(NA_integer_)
    width
  }
  widths <- structure(names = variables, lapply(variables, function(v) {
    declared_length(if (v %in% names(a)) a[[v]] else b[[v]], v)
  }))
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
  # A variable both datasets supply is one variable with one type. SAS stops
  # on character beside numeric; R would turn the numbers into text. Two R
  # types of one SAS type (whole and fractional numbers, a column with no
  # value yet) are brought to a common one. Where R has no common type, a date
  # beside a plain number for one, combining them would relabel the values of
  # one side, so the step stops.
  untyped <- function(x) is.logical(x) && all(is.na(x))
  for (v in intersect(names(a), names(b))) {
    xa <- a[[v]]; xb <- b[[v]]
    if (untyped(xa) && !untyped(xb)) xa <- vctrs::vec_init(xb, length(xa))
    if (untyped(xb) && !untyped(xa)) xb <- vctrs::vec_init(xa, length(xb))
    if (is_chr(xa) != is_chr(xb)) {
      stop("sas_merge: variable ", v, " is character in one dataset and numeric in the other, ",
           "which SAS rejects", call. = FALSE)
    }
    if (!identical(class(xa), class(xb)) || typeof(xa) != typeof(xb)) {
      common <- tryCatch(vctrs::vec_ptype2(xa, xb), error = function(e) NULL)
      if (is.null(common)) {
        stop("sas_merge: variable ", v, " cannot hold the values of both datasets: it is ",
             class(xa)[[1L]], " in the first and ", class(xb)[[1L]], " in the second. ",
             "Give it one type in both before the merge", call. = FALSE)
      }
      xa <- vctrs::vec_cast(xa, common); xb <- vctrs::vec_cast(xb, common)
    }
    if (!is.na(widths[[v]]) && is.character(xb)) {
      # The cut, and its record, are sas_attrib()'s; the frame says who reads.
      one <- structure(list(xb), names = v, row.names = .set_row_names(length(xb)),
                       class = "data.frame", sas2r_operation = "MERGE")
      xb <- as.vector(sas_attrib(one, lengths = structure(paste0("$", widths[[v]]), names = v))[[1L]])
    }
    a[[v]] <- xa; b[[v]] <- xb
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
  # Taking rows from a plain vector drops its attributes, and the value of a
  # shared variable starts from the second dataset: put back what describes
  # each variable, the first dataset first.
  for (v in out_cols) {
    for (name in names(described[[v]])) attr(m[[v]], name) <- described[[v]][[name]]
    attr(m[[v]], "sas2r_length") <- if (!is.na(widths[[v]])) structure(widths[[v]], names = tolower(v))
  }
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
#' SAS takes a variable's length from the first dataset that has it. Where
#' that dataset declares a character length through [sas_attrib()], as an
#' empty template dataset does, the values of the later datasets are cut to
#' it as they are read; without a declaration R knows no length and nothing
#' is cut. Two columns of one dataset that differ only by letter case stop the
#' step. For `SET a b; BY id;` sort the result:
#' `sas_sort(sas_set(a, b), by = "id")` keeps the rows of `a` before those of
#' `b` within each BY value.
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
  # SAS names ignore letter case: two columns of one dataset that differ only
  # by case are one variable there, and R cannot say which is meant.
  for (i in seq_along(inputs)) {
    lower <- tolower(names(inputs[[i]]))
    twice <- names(inputs[[i]])[lower %in% lower[duplicated(lower)]]
    if (length(twice)) {
      stop("sas_set(): dataset ", i, " has columns that SAS reads as one variable: ",
           paste(twice, collapse = ", "), call. = FALSE)
    }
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
  # The length sas_attrib() declared for a column, or NA. SAS takes a
  # variable's length from the first dataset that has it, and R knows a length
  # only where the source declared one. The record counts only while R has
  # left the column as declared: under the declared name, with every value
  # within the length. Longer values mean later R code rewrote the column, and
  # another name that a function copied the attribute to a new variable.
  declared_length <- function(x, name) {
    width <- attr(x, "sas2r_length", exact = TRUE)
    if (!is.character(x) || !is.integer(width) || length(width) != 1L || is.na(width) ||
        !identical(names(width), tolower(name))) return(NA_integer_)
    held <- enc2utf8(x[!is.na(x)])
    if (length(held) && max(nchar(held, type = "bytes")) > width) return(NA_integer_)
    width
  }
  # The cut, and its record, are sas_attrib()'s; the frame says who reads and
  # the longest length a later dataset declares. One statement is one record:
  # the values of every dataset read after the first are cut together.
  shorten <- function(x, width, var, declared) {
    one <- structure(list(x), names = var, row.names = .set_row_names(length(x)), class = "data.frame",
                     sas2r_operation = "SET", sas2r_declared = declared)
    as.vector(sas_attrib(one, lengths = structure(paste0("$", width), names = var))[[1L]])
  }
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
    # The first dataset that has the variable fixes its length: where that
    # dataset declares one, the values of the datasets read after it are cut
    # to it as they are read.
    width <- declared_length(present[[1L]], var)
    first <- which(!vapply(pieces, is.null, logical(1)))[[1L]]
    later <- which(seq_along(pieces) > first & vapply(pieces, function(x)
      is.character(x) || is.factor(x), logical(1)))
    if (!is.na(width) && length(later)) {
      declared <- vapply(pieces[later], function(x) declared_length(x, var), integer(1))
      cut <- shorten(unlist(lapply(pieces[later], as.character), use.names = FALSE), width, var,
                     if (all(is.na(declared))) NA_integer_ else max(declared, na.rm = TRUE))
      from <- rep.int(seq_along(later), lengths(pieces[later]))
      for (k in seq_along(later)) pieces[[later[[k]]]] <- cut[from == k]
    }
    for (i in seq_along(pieces)) {
      if (is.null(pieces[[i]]) || (untyped(pieces[[i]]) && length(typed))) {
        pieces[[i]] <- vctrs::vec_init(like, rows[[i]])
      }
    }
    value <- tryCatch(do.call(vctrs::vec_c, unname(pieces)), error = function(e)
      stop("sas_set(): variable ", var, " cannot be read from every dataset: ",
           conditionMessage(e), call. = FALSE))
    # What describes the variable (its label, its format) comes from the first
    # dataset that has it, whatever the combination above carried along. What
    # makes a vector a factor, a date or a labelled value is left to it.
    described <- list()
    for (piece in present) {
      had <- attributes(piece)
      for (name in setdiff(names(had), c(names(described), "names", "dim", "dimnames", "class", "levels",
          "labels", "tzone", "units", "na_values", "na_range", "sas2r_length"))) {
        described[[name]] <- had[[name]]
      }
    }
    for (name in names(described)) attr(value, name) <- described[[name]]
    attr(value, "sas2r_length") <- if (!is.na(width)) structure(width, names = tolower(var))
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
#' character length (`"$20"`) cuts longer values to that many bytes of UTF-8
#' text, as SAS cuts a value on assignment and counts a length in bytes; a
#' character that does not fit whole is left out, and nothing is padded. A
#' numeric length (`"8"`) leaves numbers as they are and makes a logical flag
#' 1 and 0. A declared variable the data frame lacks is
#' created missing, of the declared type, after the existing columns. A label
#' becomes the column's `label` attribute, which [lib_write()] saves; a blank
#' label removes it. A variable that is numeric in the data and declared
#' character, or the reverse, stops the step, as it does in SAS. SAS formats
#' are declared in [lib_write()], not here.
#'
#' Call it when the step's values are final. Declare a length where the SAS
#' source fixes it: a `LENGTH` or `ATTRIB` that stands before the variable
#' is first read or assigned, or the length SAS takes from the first
#' assignment to a new character variable (for a quoted literal, the
#' literal's length). A `LENGTH` for a variable that `SET` or `MERGE` has
#' already read changes nothing in SAS: write none.
#'
#' A declared character length stays with the column, also through
#' [lib_write()] and [lib_read()] of a library stored as rds, as WORK is:
#' [sas_set()] and [sas_merge()] cut what the later datasets supply to the
#' length the first dataset declares. So declare a length also where it cuts
#' no value of this dataset, and a template dataset declares its lengths
#' once, where the SAS source does.
#'
#' SAS keeps a variable's length and label when a step assigns to it; R makes
#' a new column, which has neither or carries the label of the column it was
#' computed from. Pass the dataset the step read as `like`, after an
#' assignment and before a statement tests the assigned variable: each column
#' that `like` also has takes its label from there, and a character value is
#' cut to the length `like` declares for it. With `like`, a character length
#' in `lengths` counts only for a variable that dataset lacks, as a `LENGTH`
#' that follows `SET` changes nothing; a `LENGTH` that stands before `SET` is
#' declared on the dataset before the step reads it. A length does not pass
#' to a column of another name: after a `RENAME`, give the pair in `renamed`,
#' and for a variable the step makes from another, as in `key = code;`, in
#' `copied`. A variable the step makes has no label in SAS, while R hands a
#' computed column the label of the column it came from: name the variables
#' just assigned in `assigned`.
#'
#' A cut that loses characters is what SAS stores, so the length is never
#' widened to keep a value whole. It is signalled as a message, and a run
#' counts it in its report without showing a value.
#'
#' @param df A data frame.
#' @param lengths `NULL`, or a named character vector giving each variable its
#'   SAS length: `"$20"` for a character variable, `"8"` for a numeric one.
#' @param labels `NULL`, or a named character vector giving each variable its
#'   label. Each name is a column of `df` or a variable `lengths` declares.
#' @param like `NULL`, or the data frame the step read: the columns of `df`
#'   it also has keep the label and the declared character length they have
#'   there. A label in `labels` comes first.
#' @param renamed `NULL`, or a named character vector, new name = old name,
#'   for the variables a `RENAME` renamed, such as `c(key = "code")`: the
#'   declared length follows the variable, and `like` describes it by its old
#'   name.
#' @param copied `NULL`, or a named character vector, new variable = the
#'   variable first assigned to it, as `c(key = "code")` for `key = code;`:
#'   a variable the dataset in `like` lacks takes that variable's declared
#'   length. Give it after each assignment to the new variable.
#' @param assigned `NULL`, or the names of the variables the step has just
#'   assigned, with `like`: only they are compared with it, and one it lacks
#'   has no label but the one `labels` gives.
#' @return `df` with the declared lengths and labels applied. Names match
#'   columns in any letter case.
#' @seealso [sas_set()], [sas_uninitialized()], [sas2r_runtime]
#' @examples
#' adsl <- data.frame(usubjid = c("01", "02"), arm = c("Placebo", "Active drug"))
#' out <- sas_attrib(adsl, lengths = c(arm = "$6", agegr1 = "$5"),
#'   labels = c(arm = "Planned Arm"))
#' out
#' attr(out$arm, "label")
#' # SAS: data next; set out; if usubjid = "02" then arm = "Placebo"; run;
#' step <- out
#' step$arm <- sas_if_else(step$usubjid == "02", "Placebo", step$arm)
#' sas_attrib(step, like = out)$arm
#' @export
sas_attrib <- function(df, lengths = NULL, labels = NULL, like = NULL, renamed = NULL, copied = NULL,
                       assigned = NULL) {
  if (!is.data.frame(df)) stop("sas_attrib(): df must be a data frame", call. = FALSE)
  if (!is.null(like) && !is.data.frame(like)) {
    stop("sas_attrib(): like is the data frame the step read, whose variables keep their length and label",
         call. = FALSE)
  }
  # sas_set() and sas_merge() cut through this function and say so on the
  # frame they pass, so the record names the statement that read the value.
  # sas_set() also passes the longest length a later dataset declares.
  operation <- attr(df, "sas2r_operation", exact = TRUE)
  later_length <- attr(df, "sas2r_declared", exact = TRUE)
  attr(df, "sas2r_operation") <- NULL
  attr(df, "sas2r_declared") <- NULL
  if (!is.character(operation) || length(operation) != 1L) operation <- "assignment"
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
  if (!is.null(renamed) && !(named(renamed) && all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", renamed)))) {
    stop('sas_attrib(): renamed is a named character vector, new name = old name, such as c(key = "code")',
         call. = FALSE)
  }
  if (!is.null(copied) && !(named(copied) && all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", copied)))) {
    stop('sas_attrib(): copied is a named character vector, new variable = the variable first assigned ',
         'to it, such as c(key = "code")', call. = FALSE)
  }
  if (!is.null(assigned) && !(is.character(assigned) && !anyNA(assigned) &&
                              all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", assigned)))) {
    stop('sas_attrib(): assigned names the variables the step has just assigned, such as c("aval", "chg")',
         call. = FALSE)
  }
  if (!is.null(assigned) && is.null(like)) {
    stop("sas_attrib(): assigned needs like, the data frame the step read, to tell a variable the step ",
         "makes from one it read", call. = FALSE)
  }
  for (given in list(lengths, labels, renamed, copied, if (!is.null(assigned)) structure(assigned, names = assigned))) {
    twice <- names(given)[duplicated(tolower(names(given)))]
    if (length(twice)) stop("sas_attrib(): name each variable once; ", twice[[1L]],
                            " is named twice", call. = FALSE)
  }
  # SAS names ignore letter case, so a name two columns answer to is no one
  # variable: refuse it.
  column <- function(name) {
    at <- which(tolower(names(df)) == tolower(name))
    if (length(at) > 1L) {
      stop("sas_attrib(): variable ", name, " matches more than one column of the data frame: ",
           paste(names(df)[at], collapse = ", "), call. = FALSE)
    }
    if (length(at)) at else NA_integer_
  }
  # SAS counts a character length in bytes. Text is measured as UTF-8 whatever
  # the locale of the session, and a character that does not fit whole is
  # left out: R cannot hold part of one.
  shorten <- function(x, width) {
    x <- enc2utf8(x)
    long <- which(!is.na(x) & nchar(x, type = "bytes") > width)
    if (!length(long)) return(x)
    values <- unique(x[long])
    cut <- vapply(values, function(value) {
      if (!grepl("[^\\x01-\\x7f]", value, perl = TRUE, useBytes = TRUE)) return(substr(value, 1L, width))
      points <- tryCatch(utf8ToInt(value), error = function(e) NA_integer_)
      if (anyNA(points)) return(rawToChar(charToRaw(value)[seq_len(width)]))
      bytes <- 1L + (points > 127L) + (points > 2047L) + (points > 65535L)
      intToUtf8(points[cumsum(bytes) <= width])
    }, character(1), USE.NAMES = FALSE)
    x[long] <- cut[match(x[long], values)]
    x
  }
  # The length a column was declared with, or NA; see sas_set() for why it
  # counts only under the declared name and while every value fits.
  declared_length <- function(x, name) {
    width <- attr(x, "sas2r_length", exact = TRUE)
    if (!is.character(x) || !is.integer(width) || length(width) != 1L || is.na(width) ||
        !identical(names(width), tolower(name))) return(NA_integer_)
    held <- enc2utf8(x[!is.na(x)])
    if (length(held) && max(nchar(held, type = "bytes")) > width) return(NA_integer_)
    width
  }
  # Cut to the length and keep a record of what was lost: how many values,
  # out of how many, and the longest. No value is kept. Trailing blanks hold
  # nothing, so losing them is no loss. SAS cuts without a word on an
  # assignment and warns of "multiple lengths" when a dataset read later
  # declares a longer one; `declared` is that length. A run lists the records
  # in its report; see sas_uninitialized() for how they reach it.
  fit <- function(x, width, variable, declared = NA_integer_) {
    width <- as.integer(width)
    declared <- as.integer(declared)
    held <- sub(" +$", "", enc2utf8(x[!is.na(x)]))
    bytes <- nchar(held, type = "bytes")
    lost <- bytes > width
    if (operation == "assignment" || is.na(declared) || declared <= width) declared <- NA_integer_
    if (!any(lost) && is.na(declared)) return(shorten(x, width))
    env <- tryCatch(sas2r_registry_env(), error = function(e) NULL)
    if (!is.null(env)) {
      notes <- get0(".sas2r_log_notes", envir = env, inherits = FALSE)
      if (!is.list(notes)) notes <- list()
      at <- which(vapply(notes, function(note) identical(note$note, "character_truncation") &&
        identical(note$operation, operation) && identical(note$variable, variable) &&
        identical(note$width, width), logical(1)))
      at <- if (length(at)) at[[1L]] else length(notes) + 1L
      entry <- if (at <= length(notes)) notes[[at]] else list(note = "character_truncation",
        operation = operation, variable = variable, width = width, longest = 0L, cut = 0L, values = 0L,
        multibyte = 0L, declared = NA_integer_, times = 0L)
      entry$times <- entry$times + 1L
      entry$longest <- max(entry$longest, bytes)
      entry$cut <- entry$cut + sum(lost)
      entry$values <- entry$values + length(held)
      entry$multibyte <- entry$multibyte +
        sum(grepl("[^\\x01-\\x7f]", held[lost], perl = TRUE, useBytes = TRUE))
      if (!is.na(declared)) entry$declared <- max(entry$declared, declared, na.rm = TRUE)
      notes[[at]] <- entry
      assign(".sas2r_log_notes", notes, envir = env)
    }
    if (any(lost)) {
      message(structure(class = c("sas2r_character_truncation", "message", "condition"), list(
        message = sprintf("sas2r: %s cut %d of %d value%s of %s to its length of %d byte%s; the longest held %d.\n",
          operation, sum(lost), length(held), if (length(held) == 1L) "" else "s", variable, width,
          if (width == 1L) "" else "s", max(bytes)),
        call = NULL, operation = operation, variable = variable, width = width, cut = sum(lost),
        values = length(held), longest = max(bytes))))
    }
    shorten(x, width)
  }
  # A RENAME gives a variable a new name and leaves what describes it. The
  # column keeps its label through the rename in R; the declared length is
  # recorded under the variable's name, so it is moved to the new one here.
  # The pair is the caller's word that the column is that variable: a copy
  # under another name still carries no length.
  old_name <- function(name) {
    at <- match(tolower(name), tolower(names(renamed)))
    if (is.na(at)) name else renamed[[at]]
  }
  for (new in names(renamed)) {
    at <- column(new)
    if (is.na(at)) next
    width <- attr(df[[at]], "sas2r_length", exact = TRUE)
    if (is.integer(width) && length(width) == 1L && identical(names(width), tolower(renamed[[new]]))) {
      attr(df[[at]], "sas2r_length") <- structure(as.integer(width), names = tolower(names(df)[[at]]))
    }
  }
  # A step that assigns to a variable its dataset already has keeps that
  # variable's length and label, as SAS fixes both when it reads the dataset.
  # R makes a new column on assignment, which has neither, or carries over
  # the label of the column it was computed from. So both are taken from the
  # dataset the step read: its label, or none where it has none, and its
  # declared length. A label given in this call still wins, as a LABEL
  # statement does. A character length given in this call does not: the
  # dataset was read first, and a LENGTH that follows changes nothing in SAS.
  described <- function(name) {
    if (is.null(like)) return(NA_integer_)
    from <- which(tolower(names(like)) == tolower(old_name(name)))
    if (length(from) == 1L) from else NA_integer_
  }
  # A length recorded under another variable's name came with a column R
  # copied. It describes nothing here, and would be taken for this variable's
  # own after a RENAME to that name.
  not_its_own <- function(at) {
    width <- attr(df[[at]], "sas2r_length", exact = TRUE)
    !is.null(width) && !identical(names(width), tolower(names(df)[[at]]))
  }
  # `assigned` names the variables a statement has just assigned. Only they
  # are compared with the dataset read, and one that dataset lacks is a
  # variable the step makes. SAS gives such a variable no label; R gave it
  # the label of the column its value was computed from, as in `m = n + 1`.
  # A LABEL for it is `labels` in this call, which is applied last.
  for (name in assigned) {
    at <- column(name)
    if (is.na(at) || !is.na(described(names(df)[[at]]))) next
    if (!is.null(attr(df[[at]], "label", exact = TRUE))) attr(df[[at]], "label") <- NULL
    if (not_its_own(at)) attr(df[[at]], "sas2r_length") <- NULL
  }
  for (at in seq_along(df)) {
    name <- names(df)[[at]]
    if (!is.null(assigned) && !tolower(name) %in% tolower(assigned)) next
    from <- described(name)
    if (is.na(from) || identical(df[[at]], like[[from]])) next
    label <- attr(like[[from]], "label", exact = TRUE)
    if (!tolower(name) %in% tolower(names(labels)) &&
        !identical(attr(df[[at]], "label", exact = TRUE), label)) attr(df[[at]], "label") <- label
    width <- declared_length(like[[from]], names(like)[[from]])
    if (is.na(width) && not_its_own(at)) attr(df[[at]], "sas2r_length") <- NULL
    value <- df[[at]]
    if (is.na(width) || !(is.character(value) || is.factor(value))) next
    had <- attributes(value)
    value <- fit(as.character(value), width, name)
    for (attribute in setdiff(names(had), c("names", "dim", "dimnames", "class", "levels"))) {
      attr(value, attribute) <- had[[attribute]]
    }
    attr(value, "sas2r_length") <- structure(as.integer(width), names = tolower(name))
    df[[at]] <- value
  }
  # A variable the step makes takes the length of the value first assigned
  # to it: for `key = code;` the length of `code`. R copies the column whole,
  # so the length arrives recorded under the other name, where it does not
  # count, and an assignment that follows builds a column with no record at
  # all. The pair is the caller's word that the SAS statement is that first
  # assignment: nothing is read from the values. A variable the dataset read
  # already has keeps its own length, and so does one `lengths` declares or
  # one that still carries a length under its own name.
  for (new in names(copied)) {
    at <- column(new)
    from <- column(copied[[new]])
    if (is.na(at) || is.na(from) || at == from) next
    name <- names(df)[[at]]
    value <- df[[at]]
    if (!is.na(described(name)) || tolower(name) %in% tolower(names(lengths)) ||
        !(is.character(value) || is.factor(value))) next
    width <- declared_length(value, name)
    if (is.na(width)) width <- declared_length(df[[from]], names(df)[[from]])
    if (is.na(width)) next
    had <- attributes(value)
    value <- fit(as.character(value), width, name)
    for (attribute in setdiff(names(had), c("names", "dim", "dimnames", "class", "levels"))) {
      attr(value, attribute) <- had[[attribute]]
    }
    attr(value, "sas2r_length") <- structure(as.integer(width), names = tolower(name))
    df[[at]] <- value
  }
  absent <- names(labels)[is.na(vapply(names(labels), column, integer(1))) &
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
      at <- length(df)
    } else {
      value <- df[[at]]
      is_text <- is.character(value) || is.factor(value)
      if (is_text != declared_text && !(is.logical(value) && all(is.na(value)))) {
        stop("sas_attrib(): variable ", name, " is ",
             if (is_text) "character" else "numeric", " in the data and declared ",
             if (declared_text) "character" else "numeric", " (", lengths[[name]], "), which SAS rejects",
             call. = FALSE)
      }
      # The dataset the step read had the variable first and fixed its length.
      if (declared_text && !is.na(described(names(df)[[at]]))) next
      # A numeric length changes no number. SAS has no logical type: a flag a
      # comparison left as TRUE and FALSE is the numbers 1 and 0.
      if (!declared_text && !is.logical(value)) next
      had <- attributes(value)
      value <- if (declared_text) {
        fit(as.character(value), as.integer(sub("^\\$", "", spec)), names(df)[[at]],
            if (is.integer(later_length) && length(later_length) == 1L) later_length else
              declared_length(value, names(df)[[at]]))
      } else as.numeric(value)
      for (attribute in setdiff(names(had), c("names", "dim", "dimnames", "class", "levels"))) {
        attr(value, attribute) <- had[[attribute]]
      }
      df[[at]] <- value
    }
    # The declared length stays with the column, under the variable's name, for
    # the SET or MERGE that reads this dataset first; see sas_set().
    if (declared_text) {
      attr(df[[at]], "sas2r_length") <- structure(as.integer(sub("^\\$", "", spec)),
                                                  names = tolower(names(df)[[at]]))
    }
  }
  for (name in names(labels)) {
    at <- column(name)
    attr(df[[at]], "label") <- if (grepl("^ *$", labels[[name]])) NULL else labels[[name]]
  }
  df
}
