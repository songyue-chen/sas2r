tr <- function(x) tidy_expr(translate_expr(x))

test_that("operators and word forms translate", {
  expect_identical(tr("sex = 'M' and age ge 65"), "sex == \"M\" & age >= 65")
  expect_identical(tr("trt ^= 'PLACEBO'"), "trt != \"PLACEBO\"")
  expect_identical(tr("not ( x lt 5 )"), "!(x < 5)")
  expect_identical(tr("a || b"), "a %+% b")
})

test_that("functions map through the rulebook; in-lists become c()", {
  expect_identical(tr("upcase(sex) = 'M'"), "toupper(sex) == \"M\"")
  expect_identical(tr("visit in (1, 2)"), "visit %in% c(1, 2)")
  expect_identical(tr("sum(a, b)"), "sas_sum(a, b)")
})

test_that("missing-value truth table wraps complex and repeated shapes", {
  expect_identical(wrap_missing("age < 65", "age"), "(is.na(age) | age < 65)")
  expect_identical(wrap_missing("age > 65", "age"), "(!is.na(age) & age > 65)")
  expect_identical(wrap_missing("age == 65", "age"), "(!is.na(age) & age == 65)")
  expect_identical(wrap_missing("age != 65", "age"), "(is.na(age) | age != 65)")
  expect_identical(
    wrap_missing("age < 65 & wt > 50", c("age", "wt")),
    "(is.na(age) | age < 65) & (!is.na(wt) & wt > 50)")

  # F5: Arithmetic RHS not mangled
  expect_identical(
    wrap_missing("age < b + 1", c("age", "b")),
    'chr_cmp(age, b + 1, "<")')

  # F5: Repeated comparison both wrapped
  expect_identical(
    wrap_missing("age < 65 | (age < 65 & sex == 'M')", c("age", "sex")),
    '(is.na(age) | age < 65) | ((is.na(age) | age < 65) & chr_cmp(sub("\\\\s+$", "", sex), "M", "=="))')

  # F5: Literal on left
  expect_identical(
    wrap_missing("65 > age", "age"),
    "(is.na(age) | 65 > age)")

  # F5: Var-var comparison
  expect_identical(
    wrap_missing("v1 == v2", c("v1", "v2")),
    'chr_cmp(v1, v2, "==")')

  # F5: Var-call comparison
  expect_identical(
    wrap_missing("code == substr(raw, 1, 3)", "code"),
    'chr_cmp(code, substr(raw, 1, 3), "==")')
})

test_that("unparseable output and unrecognized tokens error", {
  expect_error(tidy_expr("x ==== 1"), class = "sas2r_expr_parse_error")
  # F9: Unrecognized token e.g. prefix comparison =:
  expect_error(translate_expr("name =: 'AB'"), class = "sas2r_expr_parse_error")
})

test_that("expr_vars finds comparison operands", {
  expect_setequal(expr_vars("age ge 65 and sex = 'M'"), c("age", "sex"))
})

test_that("SAS space-delimited IN lists become comma-separated R vectors", {
  # SAS accepts `x in (1 2 3)` with no commas. Found in 4 of 8 real PhUSE WPCT
  # programs, e.g. `where (paramcd in ('DIABP') and atptn in (815 817))`.
  # Passing the list through verbatim produced `c(815 817)`, which does not
  # parse, and the abort took down the whole run.
  expect_identical(tidy_expr(translate_expr("x in (1 2 3)")), "x %in% c(1, 2, 3)")
  expect_identical(tidy_expr(translate_expr("x in (815 817)")), "x %in% c(815, 817)")
  expect_identical(tidy_expr(translate_expr("x not in (1 2)")), "x %notin% c(1, 2)")

  # Already-comma-separated lists are unchanged, and mixed forms normalize.
  expect_identical(tidy_expr(translate_expr("x in (1, 2)")), "x %in% c(1, 2)")
  expect_identical(tidy_expr(translate_expr("x in (1, 2 3)")), "x %in% c(1, 2, 3)")

  # A quoted element containing a space is one element, not two.
  expect_identical(tidy_expr(translate_expr("x in ('A B' 'C')")), "x %in% c(\"A B\", \"C\")")
  expect_identical(tidy_expr(translate_expr("x in ('DIABP')")), "x %in% c(\"DIABP\")")

  # The real WPCT clause parses end to end.
  real <- tidy_expr(translate_expr("(paramcd in ('DIABP') and atptn in (815 817))"))
  expect_false(inherits(tryCatch(parse(text = real), error = function(e) e), "error"))
})

test_that("SAS ** exponentiation translates to ^", {
  expect_identical(tr("a ** 2"), "a ^ 2")
  expect_identical(tr("a**2 + b"), "a ^ 2 + b")
})

test_that("the SAS missing literal . becomes numeric NA with SAS comparison semantics", {
  expect_identical(tr("x = ."), "x == NA_real_")
  expect_identical(tr("x in (1 2 .)"), "x %in% c(1, 2, NA_real_)")

  # Comparisons against the missing literal must route through chr_cmp, where
  # missing sorts lowest, never through the is.na()-wrap (x == NA is always NA).
  expect_identical(wrap_missing("x == NA_real_", "x"), 'chr_cmp(x, NA_real_, "==")')
  expect_identical(wrap_missing("x < NA_real_", "x"), 'chr_cmp(x, NA_real_, "<")')

  h <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), h)
  h$x <- c(1, NA)
  eval_wrapped <- function(sas) {
    eval(parse(text = wrap_missing(tr(sas), "x")), envir = h)
  }
  expect_identical(eval_wrapped("x = ."), c(FALSE, TRUE))    # only missing equals .
  expect_identical(eval_wrapped("x ^= ."), c(TRUE, FALSE))
  expect_identical(eval_wrapped("x < ."), c(FALSE, FALSE))   # missing sorts lowest
  expect_identical(eval_wrapped("x > ."), c(TRUE, FALSE))
})

test_that("unmapped SAS functions refuse instead of binding to base R", {
  # SCAN() and DATE() exist in base R with unrelated behavior; silent
  # passthrough would emit code that runs and returns wrong values.
  expect_error(translate_expr("scan(str, 2)"),
               class = "sas2r_expr_unmapped_function")
  expect_error(translate_expr("date() - 1"),
               class = "sas2r_expr_unmapped_function")
  # The refusal is still an expression-level parse refusal for callers.
  expect_error(translate_expr("scan(str, 2)"),
               class = "sas2r_expr_parse_error")
  # Mapped functions and operator word forms keep working.
  expect_identical(tr("upcase(sex)"), "toupper(sex)")
  expect_identical(tr("not (x in (1 2))"), "!(x %in% c(1, 2))")
})

test_that("variable tokens fold to lowercase like SAS name resolution", {
  expect_identical(tr("AVAL > 10 and Sex = 'M'"), "aval > 10 & sex == \"M\"")
  # Mapped functions keep their R target's spelling; only bare names fold.
  expect_identical(tr("UPCASE(Sex)"), "toupper(sex)")
})

test_that("SAS comparison chains expand to implied AND before missing handling", {
  h <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), h)
  h$x <- c(NA, -1, 0, 2, 5, 6)
  evaluate <- function(text) eval(parse(text = wrap_missing(tr(text), "x")), h)
  expect_identical(evaluate("0 < x <= 5"), c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE))
  expect_identical(evaluate(". < x < 5"), c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(evaluate("not (0 < x <= 5)"), c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE))
  expect_identical(evaluate("0 < x <= 5 and x ne 2"), c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(evaluate("2 = x = 2"), c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(evaluate("0 ne x ne 5"), c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE))
  # Explicit source parentheses intentionally compare a Boolean with a number.
  expect_true(all(evaluate("(0 < x) < 5")))
  expect_identical(tr('upcase("a < b < c") = "A < B < C"'), 'toupper("a < b < c") == "A < B < C"')
  expect_error(tr("0 < x < 5 < 10"), class = "sas2r_expr_parse_error")
  expect_error(tr("not 0 < x <= 5"), class = "sas2r_expr_parse_error")
  expect_error(tr("0 < x in (1, 2)"), class = "sas2r_expr_parse_error")
})

test_that("chained DATA-step conditions no longer require an LLM fallback", {
  statements <- sas_units(sas_statements("data out; set work.input; if 0 < x <= 5 then flag=1; run;"))
  ir <- parse_data_step(statements[statements$unit_type == "data_step", ])
  emitted <- emit_data_step(ir)
  expect_false(any(grepl("expr_parse|unsupported", emitted$flags)))
  expect_no_error(parse(text = emitted$code))
  h <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), h)
  h$lib_read <- function(...) data.frame(x = c(-1, 2, 6, NA))
  h$lib_write <- function(...) invisible(NULL)
  eval(parse(text = emitted$code), h)
  expect_equal(h$out$flag, c(NA, 1, NA, NA))
  # New flag is reset for each row, not carried forward from x=2.
  project <- list(statements = transform(statements, file = "main.sas"))
  expect_match(paste(source_comparison_context(project, "main"), collapse = "\n"), "implied AND", fixed = TRUE)
  lint <- lint_r_code("flag <- (0 < x) <= 5")
  expect_true(any(lint$kind == "nested_comparison" & lint$level == "warn"))
  expect_false(any(lint$kind == "nested_comparison" & lint$level == "error"))
})

eval_sas_value <- function(text, data) {
  eval(parse(text = sas_value_to_r(text))[[1L]], data, asNamespace("sas2r"))
}

test_that("division by zero gives a missing value, as in SAS", {
  skip_if_not_installed("dplyr")
  # SAS sets the result to missing and writes a note; R would give Inf or NaN.
  expect_identical(eval_sas_value("10/denom", list(denom = c(0, 1, NA))), c(NA, 10, NA))
  expect_identical(eval_sas_value("(aval - base) / base * 100",
    list(aval = c(5, 5, 0), base = c(4, 0, 0))), c(25, NA, NA))
  expect_identical(eval_sas_value("a / (b - c)", list(a = 1, b = c(2, 3), c = c(2, 1))), c(NA, 0.5))
  expect_identical(eval_sas_value("a / b / c", list(a = 8, b = c(2, 0, 2), c = c(2, 2, 0))), c(2, NA, NA))
  expect_identical(eval_sas_value("a / (b / c)", list(a = 8, b = c(4, 0, 4), c = c(2, 2, 0))), c(4, NA, NA))
  expect_identical(eval_sas_value("x / 0", list(x = c(1, 0))), c(NA_real_, NA_real_))
  expect_identical(eval_sas_value("n / d", list(n = 6L, d = c(0L, 3L))), c(NA, 2))
})

test_that("only a divisor that can be zero is guarded", {
  expect_identical(sas_value_to_r("10/denom"), "10 / dplyr::na_if(denom, 0)")
  expect_identical(sas_value_to_r("a / (b - c) * 100"), "a / dplyr::na_if((b - c), 0) * 100")
  # A nonzero constant cannot be zero, so the expression is left as written.
  expect_identical(sas_value_to_r("wt / 2"), "wt / 2")
  expect_identical(sas_value_to_r("x / 100.5 + y / -4"), "x / 100.5 + y / - 4")
  # Arithmetic on constants is a constant too; one that is zero is guarded.
  expect_identical(sas_value_to_r("secs / (60 * 60 * 24)"), "secs / (60 * 60 * 24)")
  expect_identical(sas_value_to_r("x / (2 - 2)"), "x / dplyr::na_if((2 - 2), 0)")
  # A slash inside a quoted value is text, not a division.
  quoted <- sas_cond_to_r("unit = 'mg/dL' and a / b > 1")
  expect_match(quoted, '"mg/dL"', fixed = TRUE)
  expect_match(quoted, "dplyr::na_if(b, 0)", fixed = TRUE)
  # Guarding an expression twice changes nothing.
  once <- sas_value_to_r("a / b / (c / d)")
  expect_identical(tidy_expr(once), once)
})

test_that("a condition on a quotient sees the missing value", {
  skip_if_not_installed("dplyr")
  keep <- eval(parse(text = sas_cond_to_r("num / den > 0"))[[1L]],
    list(num = c(10, 10, -1), den = c(0, 2, 2)), asNamespace("sas2r"))
  expect_identical(keep, c(FALSE, TRUE, FALSE))
})

eval_sas_cond <- function(text, data) {
  eval(parse(text = sas_cond_to_r(text))[[1L]], data, asNamespace("sas2r"))
}

special_keys <- function() {
  list(key = c(NA_real_, haven::tagged_na("a"), haven::tagged_na("b"), haven::tagged_na("_"), 1, 2))
}

test_that("a special missing literal is one value, not a dot followed by a name", {
  expect_identical(sas_value_to_r(".A"), 'haven::tagged_na("a")')
  expect_identical(sas_value_to_r(".z"), 'haven::tagged_na("z")')
  expect_identical(sas_value_to_r("._"), 'haven::tagged_na("_")')
  expect_identical(sas_cond_to_r("key = .A"), 'chr_cmp(key, haven::tagged_na("a"), "==")')
  # The literal names no variable.
  expect_identical(expr_vars("key = .A"), "key")
  expect_identical(expr_vars("key in (.A, .B)"), "key")
  # The ordinary missing value and decimal numbers are written as before.
  expect_identical(sas_cond_to_r("key = ."), 'chr_cmp(key, NA_real_, "==")')
  expect_identical(sas_value_to_r("x * .5"), "x * .5")
  # A dot that follows a name is not a missing literal; this stays refused.
  expect_error(sas_cond_to_r("first.a"), class = "sas2r_expr_parse_error")
})

test_that("a comparison with a special missing value follows SAS", {
  keys <- special_keys()
  # Equal only to itself.
  expect_identical(eval_sas_cond("key = .A", keys), c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(eval_sas_cond("key ne ._", keys), c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE))
  # SAS order: ._ < . < .A to .Z < numbers.
  expect_identical(eval_sas_cond("key > .A", keys), c(FALSE, FALSE, TRUE, FALSE, TRUE, TRUE))
  expect_identical(eval_sas_cond("key <= .", keys), c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))
  # Assigned, the value keeps its tag.
  expect_identical(haven::na_tag(eval_sas_value(".B", list())), "b")
})

test_that("an IN list holding a missing value matches that missing value only", {
  keys <- special_keys()
  # `.` is the ordinary missing value; .A, .B and ._ are other values.
  expect_identical(eval_sas_cond("key in (., 1)", keys), c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(eval_sas_cond("key in (. 1)", keys), c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(eval_sas_cond("key in (.)", keys), c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(eval_sas_cond("key not in (., 1)", keys), c(FALSE, TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_identical(eval_sas_cond("key in (.A, .B)", keys), c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(eval_sas_cond("key in (.a ._ 2)", keys), c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(eval_sas_cond("key not in (.A, ., 2)", keys), c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE))
  # Used as a value, the membership test is 1 or 0.
  expect_identical(eval_sas_value("key in (., .A)", keys), c(1, 1, 0, 0, 0, 0))
  # In a longer condition.
  expect_identical(eval_sas_cond("key in (., 1) and key ne 1", keys),
                   c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("an IN list without a missing value is written as before", {
  expect_identical(sas_cond_to_r("key in (1, 2)"), "key %in% c(1, 2)")
  expect_identical(sas_cond_to_r("key not in (1 2)"), "key %notin% c(1, 2)")
  expect_identical(sas_cond_to_r("grp in ('A', 'B ')"), 'sub("\\\\s+$", "", grp) %in% c("A", "B")')
  # No missing value in the list: a missing key is not in it, whatever its tag.
  keys <- special_keys()
  expect_identical(eval_sas_cond("key in (1, 2)", keys), c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
  expect_identical(eval_sas_cond("key not in (1, 2)", keys), c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
})

test_that("arithmetic before IN is done first, as in SAS", {
  skip_if_not_installed("dplyr")
  # SAS evaluates * / + - before the IN comparison. R's %in% binds tighter
  # than those operators, so the left operand has to be grouped.
  data <- data.frame(num = c(6, 10, 5, 2, NA), den = c(3, 1, 0, 2, 4), k = c(1, 2, 3, 4, 5))
  pairs <- list(
    c("num / den in (., 2)",        "(num / den) in (., 2)"),
    c("num / den in (1, 2)",        "(num / den) in (1, 2)"),
    c("num / den not in (., 2)",    "(num / den) not in (., 2)"),
    c("num * den in (10, 18)",      "(num * den) in (10, 18)"),
    c("num + den in (9, 11)",       "(num + den) in (9, 11)"),
    c("num - den in (0, 3)",        "(num - den) in (0, 3)"),
    c("k + num * den in (19, 12)",  "(k + num * den) in (19, 12)"),
    c("k in (1, 2) and num / den in (., 2)", "k in (1, 2) and (num / den) in (., 2)"),
    c("-den in (0, 5)",             "(-den) in (0, 5)"),
    c("num ** 2 in (4, 36)",        "(num ** 2) in (4, 36)"))
  for (pair in pairs) {
    grouped <- eval_sas_cond(pair[[2L]], data)
    expect_identical(eval_sas_cond(pair[[1L]], data), grouped, info = pair[[1L]])
    expect_type(grouped, "logical")
    expect_false(anyNA(grouped), info = pair[[2L]])
  }
  # The rows of the first pair: 6/3 = 2, 10/1, 5/0 is missing, 2/2, missing/4.
  expect_identical(eval_sas_cond("num / den in (., 2)", data), c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(eval_sas_cond("num / den not in (., 2)", data), c(FALSE, TRUE, FALSE, TRUE, FALSE))
  # The divisor is guarded, not the membership test.
  expect_identical(sas_cond_to_r("num / den in (1, 2)"),
                   "(num/dplyr::na_if(den, 0)) %in% c(1, 2)")
  expect_identical(sas_cond_to_r("x + 1 in (1, 2)"), "(x + 1) %in% c(1, 2)")
  # An operand that needs no grouping is written as before.
  expect_identical(sas_cond_to_r("x in (1, 2)"), "x %in% c(1, 2)")
  expect_identical(sas_cond_to_r("(a + b) in (1, 2)"), "(a + b) %in% c(1, 2)")
})
