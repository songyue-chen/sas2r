#' Translate SAS condition to R with SAS missing-value truth table
#'
#' @param cond A string SAS condition.
#' @return A string R condition expression.
#' @noRd
sas_cond_to_r <- function(cond) {
  tx <- tidy_expr(translate_expr(cond))
  vars <- expr_vars(cond, r_expr = tx)
  value <- wrap_missing(tx, vars)
  tidy_expr(paste(deparse(sas_truth_call(parse(text = value)[[1L]])), collapse = " "))
}

#' Emit R pipeline code for a DATA step
#'
#' @param ir A `sas2r_ir` object with route `"datastep"` and 0 blockers.
#' @param src_file Optional source file path for metadata/traceability.
#' @return A list with elements `code` (character), `stmt_map` (integer), `flags` (character).
#' @noRd
emit_data_step <- function(ir, src_file = "") {
  stopifnot(ir$route == "datastep", nrow(ir$blockers) == 0L)
  if (length(ir$inputs) == 0L || is.na(ir$inputs[1])) {
    return(list(code = NA_character_, stmt_map = integer(), flags = "no_input_dataset"))
  }
  if (length(ir$outputs) == 0L || is.na(ir$outputs[1])) {
    return(list(code = NA_character_, stmt_map = integer(), flags = "null_step_deferred"))
  }
  outp <- split_ds(ir$outputs[1])
  inp <- split_ds(ir$inputs[1])
  read <- sprintf('%s <- lib_read("%s", "%s") |>\n  sas2r_fold_names()',
                  outp[["member"]], inp[["lib"]], inp[["member"]])
  # SAS fixes a variable's length and label before the step runs, from the
  # dataset the step reads; an assignment changes neither. R makes a new
  # column on assignment, so a step that assigns runs its statements as a
  # second pipeline over the dataset read, and sas_attrib(like = ) gives the
  # assigned variables what that dataset declares. It stands before the first
  # statement that reads an assigned variable, and after the last assignment.
  assigns <- any(vapply(ir$steps, function(s) s$kind %in% c("assign", "if_assign"), logical(1)))
  pieces <- if (assigns) sprintf("%s <- %s", outp[["member"]], outp[["member"]]) else read
  cmts <- ""
  assigned <- character()
  conform <- function() {
    if (!length(assigned)) return()
    pieces <<- c(pieces, sprintf("  sas_attrib(like = %s)", outp[["member"]]))
    cmts <<- c(cmts, "")
    assigned <<- character()
  }
  reads <- function(s) {
    text <- c(s$cond, s$expr)
    if (!length(text)) return(character())
    tolower(unlist(lapply(text, function(x) tryCatch(expr_vars(x), error = function(e) NA_character_))))
  }
  stmt_map <- integer(); tail_steps <- list()
  add_piece <- function(piece, line) {
    pieces <<- c(pieces, paste0("  ", piece))
    cmts <<- c(cmts, sprintf("  # sas L%d", line))
  }
  # WHERE selects input observations before any executable DATA-step logic.
  # Multiple WHERE statements have replacement/augmentation rules not modeled.
  where_steps <- Filter(function(s) s$kind == "where", ir$steps)
  if (length(where_steps) > 1L) {
    return(list(code = NA_character_, stmt_map = integer(), flags = "multiple_where_deferred"))
  }
  steps <- c(where_steps, Filter(function(s) s$kind != "where", ir$steps))
  for (s in steps) {
    stmt_map <- c(stmt_map, s$stmt_id)
    if (length(assigned)) {
      read_here <- reads(s)
      if (anyNA(read_here) || any(tolower(assigned) %in% read_here)) conform()
    }
    piece <- switch(s$kind,
      where = sprintf("dplyr::filter(%s)", sas_cond_to_r(s$cond)),
      if_delete = sprintf("dplyr::filter(!(%s))", sas_cond_to_r(s$cond)),
      assign = sprintf("dplyr::mutate(%s = %s)", s$var,
                       sas_value_to_r(s$expr)),
      if_assign = {
        cond_r <- sas_cond_to_r(s$cond)
        expr_r <- sas_value_to_r(s$expr)
        prior_assigned <- any(vapply(ir$steps, function(x)
          x$kind %in% c("assign", "if_assign") && identical(x$var, s$var) &&
          x$stmt_id < s$stmt_id, logical(1)))
        if (prior_assigned) {
          sprintf("dplyr::mutate(%s = sas_if_else(%s, %s, %s))", s$var, cond_r, expr_r, s$var)
        } else {
          sprintf("dplyr::mutate(%s = if (\"%s\" %%in%% names(dplyr::pick(dplyr::everything()))) sas_if_else(%s, %s, %s) else sas_if_else(%s, %s, NA))",
                  s$var, s$var, cond_r, expr_r, s$var, cond_r, expr_r)
        }
      },
      keep = , drop = , rename = { tail_steps[[length(tail_steps) + 1L]] <- s; NULL }
    )
    if (!is.null(piece)) add_piece(piece, s$line)
    if (s$kind %in% c("assign", "if_assign")) assigned <- c(assigned, s$var)
  }
  conform()
  tail_steps <- c(Filter(function(s) s$kind != "rename", tail_steps),
                  Filter(function(s) s$kind == "rename", tail_steps))
  for (s in tail_steps) {
    piece <- switch(s$kind,
      # KEEP names variables and does not move them: the result keeps the
      # order the data set has, not the order the statement lists.
      keep = sprintf("dplyr::select(dplyr::everything() & c(%s))", paste(s$vars, collapse = ", ")),
      drop = sprintf("dplyr::select(-c(%s))", paste(s$vars, collapse = ", ")),
      rename = sprintf("dplyr::rename(%s)",
        paste(sprintf("%s = %s", s$pairs[, "new"], s$pairs[, "old"]),
              collapse = ", ")))
    add_piece(piece, s$line)
  }
  n <- length(pieces)
  # the pipe must precede the trailing comment, or the comment swallows it
  lines <- vapply(seq_len(n), function(i) {
    paste0(pieces[i], if (i < n) " |>" else "", cmts[i])
  }, character(1))
  code <- paste(c(if (assigns) read, lines), collapse = "\n")
  writes <- emit_lib_writes(outp[["member"]], ir$outputs)
  code <- paste0(code, "\n", paste(writes, collapse = "\n"))
  list(code = code, stmt_map = as.integer(stmt_map), flags = character())
}

