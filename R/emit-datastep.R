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
  # SAS fixes a variable's length and label when the step is compiled: for a
  # variable of the dataset read, what that dataset has; for a new character
  # variable, the length of the value in the first statement that assigns to
  # it. An assignment changes neither. R makes a new column on assignment, so
  # a step that assigns runs its statements as a second pipeline over the
  # dataset read, and each assignment is followed at once by sas_attrib():
  # `assigned` names the variable and `like` is the dataset read, which
  # describes it where it has it. A variable the dataset lacks is one the
  # step makes: it has no label, `lengths` holds the length a first quoted
  # literal gives it, and `copied` names the variable first assigned to it,
  # whose length it takes. The value is cut, and the cut counted, before the
  # next statement can read, overwrite or delete it.
  assigning <- Filter(function(s) s$kind %in% c("assign", "if_assign"), ir$steps)
  assigns <- length(assigning) > 0L
  # The length in bytes of a statement's value where it is one quoted
  # character literal, else NA. Only plain ASCII text is measured: for other
  # text the count depends on the encoding of the SAS session.
  literal_length <- function(expr) {
    text <- trimws(expr)
    quote <- substr(text, 1L, 1L)
    if (!quote %in% c("'", '"') || nchar(text) < 2L || substr(text, nchar(text), nchar(text)) != quote) return(NA_integer_)
    inner <- substr(text, 2L, nchar(text) - 1L)
    doubled <- paste0(quote, quote)
    if (grepl(quote, gsub(doubled, "", inner, fixed = TRUE), fixed = TRUE) ||
        grepl("[^\\x20-\\x7e]", inner, perl = TRUE)) return(NA_integer_)
    max(1L, nchar(gsub(doubled, quote, inner, fixed = TRUE), type = "bytes"))
  }
  # The variable a statement's value is, where it is one variable and no
  # more, else NA. Only this form is read: the length of any other expression
  # is not worked out here.
  copied_variable <- function(expr, var) {
    text <- tolower(trimws(expr))
    if (grepl("^[a-z_][a-z0-9_]*$", text) && !identical(text, var)) text else NA_character_
  }
  first <- list()
  for (s in assigning) {
    if (is.null(first[[s$var]])) {
      first[[s$var]] <- list(length = literal_length(s$expr), copied = copied_variable(s$expr, s$var))
    }
  }
  conform <- function(var) {
    width <- first[[var]]$length
    source <- first[[var]]$copied
    sprintf("    sas_attrib(assigned = \"%s\", %slike = %s)", var,
      if (!is.na(width)) sprintf("lengths = c(%s = \"$%d\"), ", var, width)
      else if (!is.na(source)) sprintf("copied = c(%s = \"%s\"), ", var, source) else "",
      outp[["member"]])
  }
  pieces <- if (assigns) sprintf("%s <- %s", outp[["member"]], outp[["member"]]) else read
  cmts <- ""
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
    if (s$kind %in% c("assign", "if_assign")) {
      pieces <- c(pieces, conform(s$var))
      cmts <- c(cmts, "")
    }
  }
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
    # A renamed variable keeps its declared length, which R records under
    # the variable's name: the pairs move it to the new one.
    if (s$kind == "rename" && nrow(s$pairs)) {
      pieces <- c(pieces, sprintf("    sas_attrib(renamed = c(%s))",
        paste(sprintf("%s = \"%s\"", s$pairs[, "new"], s$pairs[, "old"]), collapse = ", ")))
      cmts <- c(cmts, "")
    }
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

