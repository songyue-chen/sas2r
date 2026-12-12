# SAS bare conditions need a missing/zero check; predicates already return truth values.
sas_truth_call <- function(node) {
  if (is.call(node)) {
    fn <- as.character(node[[1L]])[1L]
    if (fn == "(") { node[[2L]] <- sas_truth_call(node[[2L]]); return(node) }
    if (fn %in% c("<", "<=", ">", ">=", "==", "!=", "&", "|", "!", "%in%", "%notin%", "is.na", "sas_missing", "chr_cmp", "sas_true")) return(node)
  }
  substitute(sas_true(X), list(X = node))
}

tokenize_expr <- function(txt) {
  pat <- paste0(
    "('([^']|'')*')|(\"([^\"]|\"\")*\")",
    "|(\\d+(?:\\.\\d+)?(?:[eE][+-]?\\d+)?)|(\\.\\d+(?:[eE][+-]?\\d+)?)",
    # A special missing value: a dot and one letter or underscore that stand
    # alone. A dot after a name or a number (first.x, 8.) is not one.
    "|((?<![\\w.])\\.[A-Za-z_](?![\\w.]))",
    "|([A-Za-z_]\\w*)",
    "|(\\^=|~=|<=|>=|=|<|>|\\|\\||&|\\||!|\\(|\\)|,|\\+|\\-|\\*\\*|\\*|/|\\.)"
  )
  # Check for unsupported characters/tokens (Fix F9)
  stripped <- trimws(gsub(pat, "", txt, perl = TRUE))
  if (nzchar(stripped)) {
    cli::cli_abort("unsupported syntax or characters in expression: {.code {txt}}",
                    class = "sas2r_expr_parse_error")
  }
  m <- gregexpr(pat, txt, perl = TRUE)[[1]]
  if (m[1] == -1) return(character())
  regmatches(txt, list(m))[[1]]
}

translate_expr <- function(txt) {
  rb <- load_rulebook()
  toks <- tokenize_expr(txt)
  out <- character(length(toks))
  for (i in seq_along(toks)) {
    t <- toks[i]; tl <- tolower(t)
    nxt <- if (i < length(toks)) toks[i + 1] else ""
    if (grepl("^['\"]", t)) {
      quote <- substr(t, 1L, 1L)
      value <- gsub(paste0(quote, quote), quote, substr(t, 2L, nchar(t) - 1L), fixed = TRUE)
      out[i] <- deparse(value)
    }
    # .A to .Z and ._ are the SAS special missing values. haven reads them
    # from a SAS file as tagged missing values with a lower-case tag, so the
    # literal is written the same way and chr_cmp() tells them apart.
    else if (grepl("^\\.[A-Za-z_]$", t)) out[i] <- sprintf('haven::tagged_na("%s")', substr(tl, 2L, 2L))
    # A bare . is the SAS numeric missing literal; NA_real_ keeps the column
    # numeric, and wrap_missing routes comparisons against it through chr_cmp.
    else if (t == ".") out[i] <- "NA_real_"
    else if (grepl("^[0-9.]", t)) out[i] <- t
    else if (tl %in% names(rb$operators)) out[i] <- rb$operators[[tl]]
    else if (tl %in% names(rb$functions) && nxt == "(") out[i] <- rb$functions[[tl]]
    else if (grepl("^[A-Za-z_]", t) && nxt == "(") {
      # In a SAS expression a name before ( is a SAS function (or array)
      # reference. Passing it through verbatim can bind to an unrelated base R
      # function -- SCAN(str, 2) would become base::scan() -- so an unmapped
      # name refuses instead.
      cli::cli_abort(
        "unmapped SAS function in expression: {.code {t}}",
        class = c("sas2r_expr_unmapped_function", "sas2r_expr_parse_error"),
        fname = tl
      )
    }
    # Bare names are SAS variables, and SAS resolves them case-insensitively.
    # Deterministic pipelines fold frames to lowercase names at entry, so
    # every emitted reference folds to match.
    else if (grepl("^[A-Za-z_]", t)) out[i] <- tl
    else out[i] <- t
  }
  i <- 1L; merged <- character()
  while (i <= length(out)) {
    if (i < length(out) && out[i] == "!" && out[i + 1L] == "%in%") {
      merged <- c(merged, "%notin%"); i <- i + 2L
    } else { merged <- c(merged, out[i]); i <- i + 1L }
  }
  paste(expand_comparison_chains(merged), collapse = " ")
}

# SAS's implied AND is an exception to ordinary operator evaluation:
# https://support.sas.com/documentation/cdl/en/lrcon/65287/HTML/default/p00iah2thp63bmn1lt20esag14lh.htm
# Work on tokens, keeping explicit parentheses and logical/list boundaries.
# Longer chains remain unsupported rather than guessing their evaluation.
expand_comparison_chains <- function(tokens, on_chain = function() NULL) {
  comparisons <- c("<", "<=", ">", ">=", "==", "!=")
  grouped <- character()
  i <- 1L
  while (i <= length(tokens)) {
    if (tokens[i] != "(") {
      grouped <- c(grouped, tokens[i]); i <- i + 1L
      next
    }
    end <- i + 1L; depth <- 1L
    while (end <= length(tokens) && depth > 0L) {
      if (tokens[end] == "(") depth <- depth + 1L
      if (tokens[end] == ")") depth <- depth - 1L
      if (depth > 0L) end <- end + 1L
    }
    if (depth != 0L) return(tokens) # ordinary parse diagnostics own this
    body <- if (end > i + 1L) tokens[seq.int(i + 1L, end - 1L)] else character()
    # Keep the entire parenthesized body atomic for comparisons at this level.
    grouped <- c(grouped, paste(c("(", expand_comparison_chains(body, on_chain), ")"), collapse = " "))
    i <- end + 1L
  }
  split_at <- which(grouped %in% c("&", "|", ","))
  boundaries <- c(0L, split_at, length(grouped) + 1L)
  result <- character()
  for (j in seq_len(length(boundaries) - 1L)) {
    start <- boundaries[j] + 1L; end <- boundaries[j + 1L] - 1L
    part <- if (end >= start) grouped[seq.int(start, end)] else character()
    all_ops <- which(part %in% c(comparisons, "%in%", "%notin%"))
    if (length(all_ops) >= 2L) on_chain()
    if (length(all_ops) >= 2L && any(part[all_ops] %in% c("%in%", "%notin%")))
      cli::cli_abort("comparison chains with membership operators are unsupported",
        class = "sas2r_expr_parse_error")
    ops <- which(part %in% comparisons)
    if (length(ops) > 2L) cli::cli_abort("comparison chains longer than two comparisons are unsupported",
      class = "sas2r_expr_parse_error")
    if (length(ops) == 2L && ops[1L] > 1L && diff(ops) > 1L && ops[2L] < length(part)) {
      # DATA-step NOT has unary precedence, unlike R's !. Defer this
      # unparenthesized form rather than negate the whole implied conjunction.
      if ("!" %in% part) cli::cli_abort("unparenthesized NOT in a comparison chain is unsupported",
        class = "sas2r_expr_parse_error")
      lhs <- part[seq_len(ops[2L] - 1L)]
      rhs <- part[seq.int(ops[1L] + 1L, length(part))]
      part <- c("(", "(", lhs, ")", "&", "(", rhs, ")", ")")
    }
    result <- c(result, part)
    if (j <= length(split_at)) result <- c(result, grouped[split_at[j]])
  }
  result
}

#' Comma-separate the elements of a translated `%in%` / `%notin%` list
#'
#' SAS accepts a space-delimited membership list -- `x in (815 817)` -- which
#' has no R equivalent, so the elements have to be joined explicitly. Splitting
#' is quote-aware: `in ('A B' 'C')` is two elements, not three. Elements that
#' are already comma-separated pass through, so a mixed list normalizes.
#'
#' @param body Text between the parentheses of a membership list.
#' @return The same elements, comma-separated.
#' @noRd
comma_separate_in_list <- function(body) {
  chars <- strsplit(body, "", fixed = TRUE)[[1]]
  if (!length(chars)) return(body)
  out <- character(0)
  cur <- character(0)
  quote_ch <- ""
  depth <- 0L
  flush <- function() {
    tok <- trimws(paste(cur, collapse = ""))
    if (nzchar(tok)) out <<- c(out, tok)
    cur <<- character(0)
  }
  for (ch in chars) {
    if (nzchar(quote_ch)) {
      cur <- c(cur, ch)
      if (ch == quote_ch) quote_ch <- ""
    } else if (ch %in% c("'", "\"")) {
      quote_ch <- ch
      cur <- c(cur, ch)
    } else if (ch == "(") {
      depth <- depth + 1L; cur <- c(cur, ch)
    } else if (ch == ")") {
      depth <- depth - 1L; cur <- c(cur, ch)
    } else if (depth == 0L && (ch == "," || grepl("\\s", ch))) {
      flush()
    } else {
      cur <- c(cur, ch)
    }
  }
  flush()
  paste(out, collapse = ", ")
}

#' Rewrite every membership list in a translated expression
#' @noRd
fix_in_lists <- function(x) {
  repeat {
    m <- regexpr("%(not)?in% \\(", x)
    if (m[[1]] == -1L) break
    open <- m[[1]] + attr(m, "match.length") - 1L
    depth <- 0L; close <- NA_integer_; quote_ch <- ""
    chars <- strsplit(x, "", fixed = TRUE)[[1]]
    for (i in seq(open, length(chars))) {
      ch <- chars[i]
      if (nzchar(quote_ch)) { if (ch == quote_ch) quote_ch <- "" ; next }
      if (ch %in% c("'", "\"")) { quote_ch <- ch; next }
      if (ch == "(") depth <- depth + 1L
      else if (ch == ")") { depth <- depth - 1L; if (depth == 0L) { close <- i; break } }
    }
    if (is.na(close)) break
    body <- substr(x, open + 1L, close - 1L)
    op <- substr(x, m[[1]], open - 2L)
    x <- paste0(substr(x, 1L, m[[1]] - 1L), op, " c(",
                comma_separate_in_list(body), ")",
                substr(x, close + 1L, nchar(x)))
  }
  x
}

# Rewrite syntax without modifying quoted values. The temporary names cannot
# collide with names in the expression and survive membership-list formatting.
rewrite_outside_strings <- function(text, rewrite) {
  pattern <- "'([^'\\\\]|\\\\.)*'|\"([^\"\\\\]|\\\\.)*\""
  matches <- gregexpr(pattern, text, perl = TRUE)
  literals <- regmatches(text, matches)[[1L]]
  if (!length(literals)) return(rewrite(text))
  prefix <- ".sas2r_literal_"
  while (grepl(prefix, text, fixed = TRUE)) prefix <- paste0(prefix, "_")
  tokens <- paste0(prefix, seq_along(literals), "__")
  regmatches(text, matches) <- list(tokens)
  out <- rewrite(text)
  for (i in seq_along(tokens)) {
    regmatches(out, regexpr(tokens[i], out, fixed = TRUE)) <- literals[i]
  }
  out
}

# SAS sets the result of a division by zero to missing and writes a note. R
# gives Inf, -Inf or NaN, and a later comparison or statistic then treats the
# first two as numbers. A divisor that can be zero is therefore written as
# dplyr::na_if(divisor, 0), which makes the quotient NA. A divisor made of
# constants only, with a value other than zero, is left alone. The text is edited at the divisor's own
# position, one divisor per pass, so the rest of the expression stays as
# written; quoted values are already masked by the caller.
guard_division <- function(x) {
  can_be_zero <- function(text) {
    e <- parse(text = text)[[1L]]
    # Arithmetic on constants alone, such as (60 * 60 * 24), has one value.
    if (!length(all.vars(e)) && all(all.names(e) %in% c("(", "+", "-", "*", "/", "^"))) {
      value <- tryCatch(eval(e, baseenv()), error = function(err) NA_real_)
      return(!(is.numeric(value) && length(value) == 1L && is.finite(value) && value != 0))
    }
    while (is.call(e) && identical(e[[1L]], quote(`(`))) e <- e[[2L]]
    !(is.call(e) && identical(e[[1L]], quote(dplyr::na_if)))
  }
  repeat {
    parsed <- tryCatch(parse(text = x, keep.source = TRUE), error = function(e) NULL)
    tokens <- if (is.null(parsed)) NULL else utils::getParseData(parsed)
    if (is.null(tokens) || any(tokens$line1 != 1L | tokens$line2 != 1L)) return(x)
    divisor <- NULL
    for (k in which(tokens$token == "'/'")) {
      rhs <- tokens[tokens$parent == tokens$parent[k] & tokens$col1 > tokens$col1[k], , drop = FALSE]
      rhs <- rhs[which.min(rhs$col1), , drop = FALSE]
      text <- substr(x, rhs$col1, rhs$col2)
      # A position that does not hold the parser's own text would edit the
      # wrong place: refuse, so the unit is deferred and not mistranslated.
      if (!identical(text, utils::getParseText(tokens, rhs$id)))
        cli::cli_abort("cannot locate a divisor in {.code {x}}", class = "sas2r_expr_parse_error")
      if (can_be_zero(text)) { divisor <- rhs; break }
    }
    if (is.null(divisor)) return(x)
    x <- paste0(substr(x, 1L, divisor$col1 - 1L), "dplyr::na_if(",
                substr(x, divisor$col1, divisor$col2), ", 0)",
                substr(x, divisor$col2 + 1L, nchar(x)))
  }
}

# SAS evaluates * / + - before a comparison, and IN is a comparison. R's %in%
# binds tighter than those four operators, so `a / b %in% c(1, 2)` would test
# b alone and divide by the answer. The arithmetic to the left of the
# membership test is therefore put in parentheses. The text is edited at the
# operand's own position, one place per pass, so the rest of the expression
# stays as written; quoted values are already masked by the caller.
group_in_operand <- function(x) {
  repeat {
    parsed <- tryCatch(parse(text = x, keep.source = TRUE), error = function(e) NULL)
    tokens <- if (is.null(parsed)) NULL else utils::getParseData(parsed)
    if (is.null(tokens) || any(tokens$line1 != 1L | tokens$line2 != 1L)) return(x)
    span <- NULL
    for (k in which(tokens$token == "SPECIAL" & tokens$text %in% c("%in%", "%notin%"))) {
      test <- tokens$parent[k]
      around <- tokens[tokens$parent == tokens$parent[tokens$id == test], , drop = FALSE]
      around <- around[order(around$col1), , drop = FALSE]
      # Only `left <op> (operand %in% list)`, where R made the membership
      # test the right-hand side of the arithmetic.
      if (nrow(around) != 3L || around$id[3L] != test ||
          !around$token[2L] %in% c("'*'", "'/'", "'+'", "'-'")) next
      operand <- tokens[tokens$parent == test & tokens$col2 < tokens$col1[k], , drop = FALSE]
      # A position that does not hold the parser's own text would edit the
      # wrong place: refuse, so the unit is deferred and not mistranslated.
      if (nrow(operand) != 1L ||
          !identical(substr(x, operand$col1, operand$col2), utils::getParseText(tokens, operand$id)) ||
          !identical(substr(x, around$col1[1L], around$col2[1L]),
                     utils::getParseText(tokens, around$id[1L])))
        cli::cli_abort("cannot locate the operand of IN in {.code {x}}",
                       class = "sas2r_expr_parse_error")
      span <- c(around$col1[1L], operand$col2)
      break
    }
    if (is.null(span)) return(x)
    x <- paste0(substr(x, 1L, span[1L] - 1L), "(", substr(x, span[1L], span[2L]), ")",
                substr(x, span[2L] + 1L, nchar(x)))
  }
}

tidy_expr <- function(r_expr) {
  x <- rewrite_outside_strings(r_expr, function(x) {
    x <- fix_in_lists(x)
    x <- gsub("\\(\\s+", "(", x); x <- gsub("\\s+\\)", ")", x)
    x <- gsub("([A-Za-z_0-9.])\\s+\\(", "\\1(", x)   # fn ( -> fn(
    x <- gsub("\\s+,", ",", x); x <- gsub(",\\s*", ", ", x)
    x <- gsub("!\\s+", "!", x)
    x <- trimws(gsub("\\s+", " ", x))
    guard_division(group_in_operand(x))
  })
  ok <- tryCatch({ parse(text = x); TRUE }, error = function(e) FALSE)
  if (!ok) cli::cli_abort("translated expression does not parse: {.code {x}}",
                          class = "sas2r_expr_parse_error")
  x
}

wrap_missing <- function(r_expr, vars) {
  e <- tryCatch(parse(text = r_expr)[[1]], error = function(err) {
    cli::cli_abort("expression does not parse in wrap_missing: {.code {r_expr}}",
                   class = "sas2r_expr_parse_error")
  })

  transform_node <- function(node) {
    if (!is.call(node)) return(node)
    fn <- as.character(node[[1]])[1]
    if (fn %in% c("!", "&", "|")) {
      for (i in seq_along(node)[-1L]) node[[i]] <- sas_truth_call(transform_node(node[[i]]))
      return(node)
    }
    if (fn %in% c("%in%", "%notin%")) {
      lhs <- transform_node(node[[2]])
      rhs <- transform_node(node[[3]])
      is_char_rhs <- FALSE
      if (is.call(rhs) && as.character(rhs[[1]])[1] == "c") {
        for (j in seq_along(rhs)[-1]) {
          if (is.character(rhs[[j]])) {
            is_char_rhs <- TRUE
            rhs[[j]] <- sub("\\s+$", "", rhs[[j]])
          }
        }
      } else if (is.character(rhs)) {
        is_char_rhs <- TRUE
        rhs <- sub("\\s+$", "", rhs)
      }
      if (is_char_rhs && is.name(lhs) && tolower(as.character(lhs)) %in% vars) {
        lhs <- substitute(sub("\\s+$", "", X), list(X = lhs))
      }
      # R's %in% takes every missing value for the same one. SAS does not: `.`,
      # `._` and `.A` to `.Z` are different values. Each missing value in the
      # list is therefore compared on its own, and only the other elements
      # stay in the list.
      elements <- if (is.call(rhs) && identical(rhs[[1L]], quote(c))) as.list(rhs)[-1L] else list(rhs)
      is_missing <- vapply(elements, function(x) {
        (is.numeric(x) && length(x) == 1L && is.na(x)) ||
          (is.call(x) && identical(x[[1L]], quote(haven::tagged_na)))
      }, logical(1))
      if (any(is_missing)) {
        terms <- lapply(elements[is_missing], function(value) {
          substitute(chr_cmp(LHS, VALUE, "=="), list(LHS = lhs, VALUE = value))
        })
        if (!all(is_missing)) {
          terms <- c(terms, list(call("%in%", lhs, as.call(c(list(quote(c)), elements[!is_missing])))))
        }
        listed <- Reduce(function(a, b) call("|", a, b), terms)
        if (length(terms) > 1L || fn == "%notin%") listed <- call("(", listed)
        return(if (fn == "%notin%") call("!", listed) else listed)
      }
      node[[2]] <- lhs
      node[[3]] <- rhs
      return(node)
    }
    if (fn %in% c("<", "<=", "!=", ">", ">=", "==")) {
      lhs <- transform_node(node[[2]])
      rhs <- transform_node(node[[3]])
      lhs_var <- if (is.name(lhs) && tolower(as.character(lhs)) %in% vars) as.character(lhs) else NULL
      rhs_var <- if (is.name(rhs) && tolower(as.character(rhs)) %in% vars) as.character(rhs) else NULL

      if (is.character(lhs) || is.character(rhs)) {
        if (is.character(lhs)) lhs <- sub("\\s+$", "", lhs) else lhs <- substitute(sub("\\s+$", "", X), list(X = lhs))
        if (is.character(rhs)) rhs <- sub("\\s+$", "", rhs) else rhs <- substitute(sub("\\s+$", "", X), list(X = rhs))
        return(substitute(chr_cmp(LHS, RHS, OP), list(LHS = lhs, RHS = rhs, OP = fn)))
      }

      is_nonmissing_number <- function(x) {
        is.numeric(x) && length(x) == 1L && !is.na(x)
      }

      if (!is.null(lhs_var) && !is.null(rhs_var)) {
        return(substitute(chr_cmp(LHS, RHS, OP), list(LHS = lhs, RHS = rhs, OP = fn)))
      } else if (!is.null(lhs_var)) {
        v <- lhs_var
        if (!is_nonmissing_number(rhs)) {
          return(substitute(chr_cmp(LHS, RHS, OP), list(LHS = lhs, RHS = rhs, OP = fn)))
        }
        cmp_clause <- switch(fn,
          "<"  = substitute(LHS < RHS, list(LHS = lhs, RHS = rhs)),
          "<=" = substitute(LHS <= RHS, list(LHS = lhs, RHS = rhs)),
          "!=" = substitute(LHS != RHS, list(LHS = lhs, RHS = rhs)),
          ">"  = substitute(LHS > RHS, list(LHS = lhs, RHS = rhs)),
          ">=" = substitute(LHS >= RHS, list(LHS = lhs, RHS = rhs)),
          "==" = substitute(LHS == RHS, list(LHS = lhs, RHS = rhs))
        )
        new_call <- switch(fn,
          "<"  = substitute((is.na(v) | CMP), list(v = as.name(v), CMP = cmp_clause)),
          "<=" = substitute((is.na(v) | CMP), list(v = as.name(v), CMP = cmp_clause)),
          "!=" = substitute((is.na(v) | CMP), list(v = as.name(v), CMP = cmp_clause)),
          ">"  = substitute((!is.na(v) & CMP), list(v = as.name(v), CMP = cmp_clause)),
          ">=" = substitute((!is.na(v) & CMP), list(v = as.name(v), CMP = cmp_clause)),
          "==" = substitute((!is.na(v) & CMP), list(v = as.name(v), CMP = cmp_clause))
        )
        return(new_call)
      } else if (!is.null(rhs_var)) {
        v <- rhs_var
        if (!is_nonmissing_number(lhs)) {
          return(substitute(chr_cmp(LHS, RHS, OP), list(LHS = lhs, RHS = rhs, OP = fn)))
        }
        cmp_clause <- switch(fn,
          "<"  = substitute(LHS < RHS, list(LHS = lhs, RHS = rhs)),
          "<=" = substitute(LHS <= RHS, list(LHS = lhs, RHS = rhs)),
          "!=" = substitute(LHS != RHS, list(LHS = lhs, RHS = rhs)),
          ">"  = substitute(LHS > RHS, list(LHS = lhs, RHS = rhs)),
          ">=" = substitute(LHS >= RHS, list(LHS = lhs, RHS = rhs)),
          "==" = substitute(LHS == RHS, list(LHS = lhs, RHS = rhs))
        )
        new_call <- switch(fn,
          "<"  = substitute((!is.na(v) & CMP), list(v = as.name(v), CMP = cmp_clause)),
          "<=" = substitute((!is.na(v) & CMP), list(v = as.name(v), CMP = cmp_clause)),
          "!=" = substitute((is.na(v) | CMP), list(v = as.name(v), CMP = cmp_clause)),
          ">"  = substitute((is.na(v) | CMP), list(v = as.name(v), CMP = cmp_clause)),
          ">=" = substitute((is.na(v) | CMP), list(v = as.name(v), CMP = cmp_clause)),
          "==" = substitute((!is.na(v) & CMP), list(v = as.name(v), CMP = cmp_clause))
        )
        return(new_call)
      } else {
        return(substitute(chr_cmp(LHS, RHS, OP), list(LHS = lhs, RHS = rhs, OP = fn)))
      }
    }
    for (i in seq_along(node)[-1]) {
      node[[i]] <- transform_node(node[[i]])
    }
    node
  }

  res <- transform_node(e)
  paste(deparse(res, width.cutoff = 500L), collapse = " ")
}

expr_vars <- function(txt, r_expr = NULL) {
  if (is.null(r_expr)) r_expr <- tidy_expr(translate_expr(txt))
  e <- tryCatch(parse(text = r_expr)[[1]], error = function(err) {
    cli::cli_abort("expression does not parse in expr_vars: {.code {r_expr}}",
                   class = "sas2r_expr_parse_error")
  })
  vars <- character()
  walk <- function(node) {
    if (is.name(node)) {
      v <- as.character(node)
      if (!v %in% c("c", "list", "is.na", "TRUE", "FALSE", "NA", "NULL", "%in%", "%notin%")) {
        vars <<- c(vars, v)
      }
      return()
    }
    if (!is.call(node)) return()
    for (i in seq_along(node)[-1]) walk(node[[i]])
  }
  walk(e)
  unique(tolower(vars))
}


# A SAS comparison used as a value is numeric, not a logical R column.
sas_value_to_r <- function(text) {
  tx <- tidy_expr(translate_expr(text))
  e <- parse(text = tx)[[1L]]
  predicates <- c("<", "<=", ">", ">=", "==", "!=", "&", "|", "!", "%in%", "%notin%", "is.na", "sas_missing")
  is_predicate <- function(node) {
    if (!is.call(node)) return(FALSE)
    fn <- as.character(node[[1L]])[1L]
    if (fn == "(") return(is_predicate(node[[2L]]))
    fn %in% predicates
  }
  if (!is.call(e) || !any(all.names(e) %in% predicates)) return(tx)
  value <- tidy_expr(wrap_missing(tx, expr_vars(text, tx)))
  if (is_predicate(e)) sprintf("as.numeric(%s)", value) else value
}
