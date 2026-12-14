#' Emit R pipeline code for a PROC SQL CREATE TABLE statement
#'
#' Translates a supported single-table PROC SQL CREATE TABLE statement into a dplyr
#' pipeline with library I/O, filtering, grouping, aggregation, column selection,
#' and ordering.
#'
#' @param stmt_text A string containing the SQL statement text.
#' @param stmt_id Integer statement identifier.
#' @return A list with elements `code` (character), `stmt_map` (integer), and `flags` (character).
#' @noRd
emit_sql_create <- function(stmt_text, stmt_id) {
  reject <- list(code = NA_character_, stmt_map = stmt_id, flags = "sql_not_t1")
  stmt_text <- trimws(sub(";\\s*$", "", stmt_text))
  stmt_text <- rewrite_outside_strings(stmt_text, function(x) gsub("\\s+", " ", x))   # SQL statements span lines
  low <- tolower(mask_strings(stmt_text, keep_double = FALSE))
  if (grepl("\\bjoin\\b|\\bcalculated\\b|\\binto\\s*:|from\\s*\\(|\\bhaving\\b|\\bdistinct\\b|\\bdesc\\b|\\basc\\b", low))
    return(reject)
  m <- regmatches(stmt_text, regexec(
    "^create\\s+table\\s+([\\w.]+)\\s+as\\s+select\\s+(.*?)\\s+from\\s+([\\w.]+)(?:\\s+where\\s+(.*?))?(?:\\s+group\\s+by\\s+(.*?))?(?:\\s+order\\s+by\\s+(.*?))?$",
    stmt_text, ignore.case = TRUE, perl = TRUE))[[1]]
  if (length(m) < 4L || m[1] == "") return(reject)
  target <- split_ds(norm_ds(m[2]))
  sel <- tolower(trimws(m[3]))
  src <- split_ds(norm_ds(m[4]))
  where <- trimws(m[5])
  grp <- tolower(trimws(m[6]))
  ord <- tolower(trimws(m[7]))

  if (!deterministic_names(c(target[["member"]],
      if (nzchar(grp)) trimws(strsplit(grp, ",", fixed = TRUE)[[1L]]),
      if (nzchar(ord)) trimws(strsplit(ord, ",", fixed = TRUE)[[1L]])))) return(reject)
  agg_pat <- "(count\\(\\s*\\*\\s*\\)|sum\\(\\s*\\w+\\s*\\)|avg\\(\\s*\\w+\\s*\\)|min\\(\\s*\\w+\\s*\\)|max\\(\\s*\\w+\\s*\\))\\s+as\\s+(\\w+)"
  has_agg <- grepl(agg_pat, sel, ignore.case = TRUE)
  lines <- c(sprintf('%s <- lib_read("%s", "%s")', target[["member"]], src[["lib"]], src[["member"]]),
             "  sas2r_fold_names()")

  if (nzchar(where))
    lines <- c(lines, sprintf("  dplyr::filter(%s)", sas_cond_to_r(where)))
  order_by <- if (nzchar(ord)) trimws(strsplit(ord, ",", fixed = TRUE)[[1L]]) else character()
  # A column selection that has to follow the ORDER BY: the sort may use a
  # column the table does not keep.
  projection <- NULL
  if (has_agg) {
    # Check if there are non-aggregate columns not accounted for by group by
    non_agg_str <- trimws(gsub("(?:^|,)\\s*(?:count\\(\\s*\\*\\s*\\)|sum\\(\\s*\\w+\\s*\\)|avg\\(\\s*\\w+\\s*\\)|min\\(\\s*\\w+\\s*\\)|max\\(\\s*\\w+\\s*\\))\\s+as\\s+\\w+\\s*", "", sel, ignore.case = TRUE))
    non_agg_str <- trimws(gsub("(^\\s*,+|\\s*,+\\s*$)", "", non_agg_str))
    if (nzchar(non_agg_str)) {
      sel_cols <- tolower(trimws(strsplit(non_agg_str, "\\s*,+\\s*")[[1]]))
      sel_cols <- sel_cols[nzchar(sel_cols)]
      grp_cols <- if (nzchar(grp)) tolower(trimws(strsplit(grp, "\\s*,+\\s*")[[1]])) else character()
      if (length(sel_cols) > 0L && !all(sel_cols %in% grp_cols)) {
        return(reject)
      }
    }
    if (nzchar(grp))
      lines <- c(lines, sprintf("  dplyr::group_by(%s)",
                                paste(trimws(strsplit(grp, "\\s*,\\s*")[[1]]), collapse = ", ")))
    aggs <- regmatches(sel, gregexpr(agg_pat, sel, ignore.case = TRUE))[[1]]
    agg_parts <- lapply(aggs, function(a) {
      g <- regmatches(a, regexec(agg_pat, a, ignore.case = TRUE))[[1]]
      fn <- tolower(g[2]); alias <- g[3]
      v <- if (grepl("^count", fn)) character() else sub("^\\w+\\(\\s*(\\w+)\\s*\\)$", "\\1", fn)
      body <- if (grepl("^count", fn)) "dplyr::n()"
        else {
          # SQL aggregates ignore NULLs and return NULL over an all-NULL group;
          # the all-NA guard also keeps min/max from warning Inf/-Inf.
          switch(sub("\\(.*$", "", fn),
                 sum = sprintf("if (all(is.na(%s))) NA_real_ else sum(%s, na.rm = TRUE)", v, v),
                 avg = sprintf("if (all(is.na(%s))) NA_real_ else mean(%s, na.rm = TRUE)", v, v),
                 min = sprintf("if (all(is.na(%s))) NA_real_ else min(%s, na.rm = TRUE)", v, v),
                 max = sprintf("if (all(is.na(%s))) NA_real_ else max(%s, na.rm = TRUE)", v, v))
        }
      list(alias = alias, body = body, reads = v)
    })
    aliases <- vapply(agg_parts, `[[`, "", "alias")
    # summarise() returns the grouping columns and then the aggregates. The
    # table holds what the SELECT list names, in the order it names them.
    selected <- vapply(trimws(strsplit(sel, ",", fixed = TRUE)[[1L]]), function(item) {
      g <- regmatches(item, regexec(paste0("^", agg_pat, "$"), item, ignore.case = TRUE))[[1L]]
      if (length(g)) g[3L] else item
    }, character(1), USE.NAMES = FALSE)
    grouped <- if (nzchar(grp)) trimws(strsplit(grp, "\\s*,\\s*")[[1L]]) else character()
    # An aggregate may take the name of a grouping column. The query is left
    # to the translator when that name then stands for two things: the table
    # would hold two columns of that name, or ORDER BY names it.
    replaced <- grouped[tolower(grouped) %in% tolower(aliases)]
    if (anyDuplicated(tolower(selected)) || any(tolower(order_by) %in% tolower(replaced)))
      return(reject)
    aggregates <- summarise_from_input(aliases, vapply(agg_parts, `[[`, "", "body"),
      reads = lapply(agg_parts, `[[`, "reads"), keys = grouped)
    lines <- c(lines, sprintf("  dplyr::summarise(%s, .groups = \"drop\")",
                              paste(aggregates$parts, collapse = ", ")),
               aggregates$rename)
    if (!identical(selected, c(setdiff(grouped, aggregates$dropped), aliases)))
      projection <- sprintf("  dplyr::select(%s)", paste(selected, collapse = ", "))
  } else if (sel != "*") {
    sel_items <- trimws(strsplit(sel, "\\s*,\\s*")[[1]])
    if (!all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", sel_items))) return(reject)
    plain <- sprintf("  dplyr::select(%s)", paste(sel_items, collapse = ", "))
    if (all(order_by %in% sel_items)) lines <- c(lines, plain) else projection <- plain
  }
  if (nzchar(ord))
    lines <- c(lines, sprintf("  sas_sort(by = c(%s))",
      paste(vapply(order_by, deparse, ""), collapse = ", ")))
  lines <- c(lines, projection)
  code <- paste(lines, collapse = " |>\n")
  writes <- emit_lib_writes(target[["member"]],
                            paste0(target[["lib"]], ".", target[["member"]]))
  code <- paste0(code, "\n", paste(writes, collapse = "\n"))
  list(code = code, stmt_map = stmt_id,
       flags = character())
}

#' Emit R code for a PROC SQL unit
#'
#' Wraps `emit_sql_create` by locating the single `create` statement in a `proc sql` unit.
#'
#' @param us A tibble of statements corresponding to a single `proc_step` unit.
#' @return A list with elements `code` (character), `stmt_map` (integer), and `flags` (character).
#' @noRd
emit_proc_sql <- function(us) {
  code <- us[us$type == "code", ]
  if (!all(code$first_token %in% c("proc", "create", "run", "quit"))) {
    return(list(code = NA_character_, stmt_map = us$stmt_id, flags = "sql_not_t1"))
  }
  cr <- code[code$first_token == "create", ]
  if (nrow(cr) != 1L)
    return(list(code = NA_character_, stmt_map = us$stmt_id, flags = "sql_not_t1"))
  emit_sql_create(cr$text[1], cr$stmt_id[1])
}
