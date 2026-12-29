helpers_env <- function() {
  e <- new.env(parent = globalenv())
  f <- system.file("templates", "sas2r-helpers.R", package = "sas2r")
  if (!nzchar(f) || !file.exists(f)) {
    stop("Template file 'inst/templates/sas2r-helpers.R' not found", call. = FALSE)
  }
  sys.source(f, e)
  e
}

test_that("match-merge retains values within a BY group and resets between groups", {
  # SAS MERGE events subjects; BY id; has no source RETAIN or fill-forward step.
  events <- data.frame(id = c("A", "A", "B", "B", "C"), event = 1:5)
  subjects <- data.frame(id = c("A", "C"), base = c(10, 20), label = c("first", "last"))
  for (merge_by in list(sas_merge, helpers_env()$sas_merge)) {
    result <- merge_by(events, subjects, by = "id", keep = "full")
    expect_identical(result$id, c("A", "A", "B", "B", "C"))
    expect_identical(result$base, c(10, 10, NA, NA, 20))
    expect_identical(result$label, c("first", "first", NA, NA, "last"))
    reverse <- merge_by(subjects, events, by = "id", keep = "full")
    expect_identical(reverse$base, result$base)
    expect_identical(reverse$label, result$label)
  }
})

test_that("comparison operators fail clearly instead of silently generating false flags", {
  for (compare in list(chr_cmp, helpers_env()$chr_cmp)) {
    for (op in list("=", "eq", "=>", "", NA_character_, character(), c("==", "!="), 1L)) {
      for (values in list(c(61, 61), c("A", "A"), c(NA_real_, NA_real_))) {
        expect_error(compare(values[1], values[2], op = op),
                     'Use op = "==" for equality', info = paste(op, collapse = ","))
      }
    }
    expect_identical(compare(c(61, 70, NA), c(61, 60, NA), op = "=="), c(TRUE, FALSE, TRUE))
    expect_identical(compare(c("A ", "B", NA), c("A", "A", ""), op = "=="), c(TRUE, FALSE, TRUE))
    expect_identical(compare(c(1, 2, 3), 2), c(-1L, 0L, 1L))
    expect_identical(compare(c(1, 2, 3), 2, op = NULL), c(-1L, 0L, 1L))
  }
})

test_that("numeric helpers reproduce SAS semantics", {
  h <- helpers_env()
  # SAS SUM()/MEAN() are row-wise across arguments; one argument passes through
  # elementwise (SAS sum(x) is x, missing stays missing). Column aggregation is
  # emitted inline by the PROC MEANS / PROC SQL emitters, never through these.
  expect_identical(h$sas_sum(c(1, NA, 2)), c(1, NA, 2))
  expect_identical(h$sas_sum(c(NA_real_, NA_real_)), c(NA_real_, NA_real_))
  expect_identical(h$sas_mean(c(1, NA, 3)), c(1, NA, 3))
  expect_identical(h$sas_mean(c(NA_real_, NA_real_)), c(NA_real_, NA_real_))
  expect_identical(h$sas_round(0.5), 1)                 # half away from zero
  expect_identical(h$sas_round(-0.5), -1)
  expect_identical(h$sas_round(2.5), 3)                 # not banker's 2
  expect_identical(h$sas_round(-2.5), -3)
  expect_identical(h$sas_compress(" a b c "), "abc")
  expect_identical(h$sas_compress("12-34", "-"), "1234")
})

test_that("sas_sort puts missings first and is stable", {
  h <- helpers_env()
  df <- data.frame(x = c(2, NA, 1), tag = c("a", "b", "c"))
  out <- h$sas_sort(df, by = "x")
  expect_identical(out$tag, c("b", "c", "a"))
  out2 <- h$sas_sort(df, by = "x", descending = "x")
  expect_identical(out2$x[1], 2)                        # SAS descending: missing last
  expect_true(is.na(out2$x[3]))

  # Character columns
  df_char <- data.frame(k = c("b", NA, "a"), v = 1:3)
  out_char <- h$sas_sort(df_char, by = "k")
  expect_identical(out_char$v, c(2L, 3L, 1L))
  out_char_desc <- h$sas_sort(df_char, by = "k", descending = "k")
  expect_identical(out_char_desc$v, c(1L, 3L, 2L))
})

test_that("sas_merge: match-merge, right overwrites overlap, loud on m:m", {
  h <- helpers_env()
  a <- data.frame(k = c(1, 2), v = c("a1", "a2"), only_a = TRUE)
  b <- data.frame(k = c(2, 3), v = c("b2", "b3"))
  out <- h$sas_merge(a, b, by = "k", keep = "left")
  expect_identical(out$v[out$k == 2], "b2")             # right wins on overlap
  expect_identical(nrow(out), 2L)

  inner <- h$sas_merge(a, b, by = "k", keep = "both")
  expect_identical(inner$k, 2)

  right <- h$sas_merge(a, b, by = "k", keep = "right")
  expect_identical(right$k, c(2, 3))

  left_only <- h$sas_merge(a, b, by = "k", keep = "left_only")
  expect_identical(left_only$k, 1)

  right_only <- h$sas_merge(a, b, by = "k", keep = "right_only")
  expect_identical(right_only$k, 3)

  full <- h$sas_merge(a, b, by = "k", keep = "full")
  expect_identical(nrow(full), 3L)

  # Both sides repeat the key: SAS pairs the rows in order and logs a note.
  mm_a <- data.frame(k = c(1, 1), x = 1:2)
  mm_b <- data.frame(k = c(1, 1), y = 3:4)
  expect_message(mm <- h$sas_merge(mm_a, mm_b, by = "k"), "repeats of BY values")
  expect_identical(mm$x, 1:2)
  expect_identical(mm$y, 3:4)
})

test_that("string and math helpers reproduce SAS semantics", {
  h <- helpers_env()
  # Substr
  expect_identical(h$sas_substr("abcdef", 4, 3), "def")
  expect_identical(h$sas_substr("abcdef", 4), "def")
  expect_identical(h$sas_substr("abc", 2, 10), "bc")

  # Length
  expect_identical(h$sas_length("abc  "), 3L)
  expect_identical(h$sas_length(""), 1L)
  expect_identical(h$sas_length(NA_character_), 1L)

  # Min and Max with NAs
  expect_identical(h$sas_min(1, NA, 3), 1)
  expect_identical(h$sas_min(c(1, 5), c(2, NA)), c(1, 5))
  expect_identical(h$sas_max(c(1, 5), c(2, NA)), c(2, 5))
  expect_identical(h$sas_min(NA_real_, NA_real_), NA_real_)
  # A single argument is elementwise like SAS MIN(x)/MAX(x), never a column
  # aggregate that would collapse a mutate() to one recycled scalar.
  expect_identical(h$sas_min(c(2, NA)), c(2, NA))
  expect_identical(h$sas_max(c(2, NA)), c(2, NA))
})

test_that("sas_sum and sas_mean are row-wise across arguments like SAS SUM()/MEAN()", {
  h <- helpers_env()
  expect_identical(h$sas_sum(c(1, NA), c(2, 3)), c(3, 3))
  expect_identical(h$sas_sum(c(NA_real_, 1), c(NA_real_, 2)), c(NA_real_, 3))
  expect_identical(h$sas_sum(c(1, 2), 10), c(11, 12))   # scalar arg recycles
  expect_identical(h$sas_mean(c(2, NA), c(4, 4)), c(3, 4))
  expect_identical(h$sas_mean(1, 2, 3), 2)
  # Regression: mutate(z = sas_sum(a, b)) must not collapse two columns into
  # one grand total recycled down every row.
  df <- data.frame(a = c(1, 2), b = c(3, 4))
  expect_identical(h$sas_sum(df$a, df$b), c(4, 6))
})

test_that("sas_sort handles case-insensitivity, missing by vars, and per-column NA descending", {
  h <- helpers_env()
  df <- data.frame(USUBJID = c("b", "a"), V = 1:2)
  # Case insensitivity of by variable
  out <- h$sas_sort(df, by = "usubjid")
  expect_identical(out$USUBJID, c("a", "b"))

  # Error on missing by variable
  expect_error(h$sas_sort(df, by = "nonexistent"), "not found in dataset")

  # Per-column descending NA placement (F16)
  df_mixed <- data.frame(grp = c("A", "A", "A"), val = c(5, NA, 9))
  out_mixed <- h$sas_sort(df_mixed, by = c("grp", "val"), descending = "val")
  expect_identical(out_mixed$val, c(9, 5, NA))   # NA comes last on descending
})

test_that("sas_merge preserves Date class during overlap resolution", {
  h <- helpers_env()
  a <- data.frame(k = 1:2, d = as.Date(c("2020-01-01", "2020-01-02")), v = "a")
  b <- data.frame(k = 2:3, d = as.Date(c("2020-02-02", "2020-02-03")), v = "b")
  res <- h$sas_merge(a, b, by = "k", keep = "full")
  expect_s3_class(res$d, "Date")
  expect_identical(res$d[res$k == 2], as.Date("2020-02-02"))
})

test_that("concat operator and apply_format work", {
  h <- helpers_env()
  expect_identical(h$`%+%`("a", "b"), "ab")
  expect_identical(h$`%+%`("a", NA), "a")
  expect_identical(h$`%+%`(NA, "_POP"), "_POP")

  fmt <- list(values = c("1" = "MALE", "2" = "FEMALE"), ranges = NULL, other = "UNK")
  expect_identical(h$apply_format(c(1, 2, 9), fmt), c("MALE", "FEMALE", "UNK"))
  expect_identical(h$sas_put(c(1, 2, 9), fmt), c("MALE", "FEMALE", "UNK"))

  # Raw value fallback when other is NULL and large numeric keys (F15)
  fmt_no_other <- list(values = c("1" = "MALE", "100000" = "LARGE"), ranges = NULL, other = NULL)
  expect_identical(h$apply_format(c(1, 3, 100000), fmt_no_other), c("MALE", "3", "LARGE"))

  # R2-5: Mixed-decimal vectors do not pad integer keys with .0
  fmt_mixed <- list(values = c("1" = "MALE", "2" = "FEMALE"), ranges = NULL, other = NULL)
  expect_identical(h$apply_format(c(1, 2.5), fmt_mixed), c("MALE", "2.5"))

  # Format with ranges
  fmt_range <- list(
    values = c("99" = "Missing"),
    ranges = list(
      list(lo = 0, hi = 17, label = "<18"),
      list(lo = 18, hi = 65, label = "18-65"),
      list(lo = 66, hi = 120, label = ">65")
    ),
    other = "Other"
  )
  expect_identical(h$apply_format(c(10, 25, 70, 99, 150), fmt_range),
                   c("<18", "18-65", ">65", "Missing", "Other"))
})

test_that("lib_read and lib_write work with registry", {
  h <- helpers_env()
  tmp <- withr::local_tempdir()
  h$.sas2r_registry <- list(
    testlib = list(read_path = tmp, write_path = tmp, engine = "rds", write = "rds")
  )
  df <- data.frame(A = 1:3, B = c("x", "y", "z"))
  h$lib_write(df, "testlib", "mydata")
  expect_true(file.exists(file.path(tmp, "mydata.rds")))
  expect_identical(h$lib_read("testlib", "mydata")$A, 1:3)

  # chr_cmp supports 2-argument comparison returning -1, 0, 1
  expect_identical(h$chr_cmp("ALT", "ALT"), 0L)
  expect_identical(h$chr_cmp("ALT", "AST"), -1L)
  expect_identical(h$chr_cmp("AST", "ALT"), 1L)
  expect_identical(h$chr_cmp(NA, "ALT"), -1L)
  expect_identical(h$chr_cmp("ALT", NA), 1L)
  expect_identical(h$chr_cmp(NA, NA), 0L)


  # sas_display helper formats strings and numbers
  expect_identical(h$sas_display(c("a", NA)), c("a", ""))
  expect_identical(h$sas_display(c(1, NA)), c("1", "."))
})

test_that("write_helpers copies template to output directory", {
  out <- withr::local_tempdir()
  dest <- write_helpers(out)
  expect_true(file.exists(dest))
  expect_identical(basename(dest), "sas2r-helpers.R")
})

test_that("the autoexec writer emits a sourceable registry with WORK", {
  p <- sas_project(test_path("fixtures", "scanner-project"))
  out <- withr::local_tempdir()
  write_helpers(out)
  write_autoexec(p, out)
  e <- new.env(); sys.source(file.path(out, "autoexec.R"), e, chdir = TRUE)
  expect_true("adam" %in% names(e$.sas2r_registry))
  expect_true(dir.exists(e$.sas2r_registry$work$write_path))
})


test_that("sas_merge output keeps SAS column order and BY row ordering", {
  h <- helpers_env()
  # Dataset a lists x before its key; SAS keeps contributing-dataset order.
  a <- data.frame(x = c(10, 30), k = c(1, 3))
  b <- data.frame(k = c(3, 1, NA), y = c("c", "a", "m"))
  m <- h$sas_merge(a, b, by = "k", keep = "full")
  expect_identical(names(m), c("x", "k", "y"))
  # Rows follow the BY ordering with missing first, like SAS collation.
  expect_identical(m$k, c(NA, 1, 3))
  expect_identical(m$y, c("m", "a", "c"))
})

test_that("sas_if_else keeps classes and treats a missing condition as false", {
  h <- helpers_env()
  d <- as.Date(c("2020-01-01", "2020-06-01", "2020-12-31"))
  cond <- c(TRUE, NA, FALSE)
  out <- h$sas_if_else(cond, d + 10, d)
  expect_s3_class(out, "Date")
  expect_identical(out, as.Date(c("2020-01-11", "2020-06-01", "2020-12-31")))
  # New-variable form: an NA false branch keeps the yes branch's class.
  out2 <- h$sas_if_else(cond, d, NA)
  expect_s3_class(out2, "Date")
  expect_identical(is.na(out2), c(FALSE, TRUE, TRUE))
})

test_that("lib_read and lib_write accept exactly one call form and teach the canonical one", {
  # Every rejected form must fail loudly with the canonical signature in the
  # message: that text is what the fixer sees, so a wrong call in an agent
  # translation self-corrects instead of being silently reinterpreted.
  h <- helpers_env()
  tmp <- withr::local_tempdir()
  h$.sas2r_registry <- list(
    testlib = list(read_path = tmp, write_path = tmp, engine = "rds", write = "rds"),
    work = list(read_path = tmp, write_path = tmp, engine = "rds", write = "rds")
  )
  df <- data.frame(A = 1:3)
  h$lib_write(df, "testlib", "canon")

  # argument swap
  expect_error(h$lib_write("testlib.swapped", df), "data frame first")
  expect_error(h$lib_write("testlib.swapped", df), 'lib_write(df, "lib", "member")', fixed = TRUE)
  # combined lib.member, both helpers
  expect_error(h$lib_write(df, "testlib.combined"), 'combined "lib.member"')
  expect_error(h$lib_read("testlib.canon"), 'combined "lib.member"')
  expect_error(h$lib_read("testlib.canon"), 'lib_read("lib", "member")', fixed = TRUE)
  # single-argument calls no longer default to work
  expect_error(h$lib_read("canon"), "needs both a libref and a member")
  expect_error(h$lib_write(df, "single"), "needs both a libref and a member")
  # named aliases
  expect_error(h$lib_write(df, "testlib", dataset = "alias"), "dataset=/table=")
  expect_error(h$lib_read("testlib", table = "canon"), "dataset=/table=")

  # Rejected calls write nothing.
  expect_identical(list.files(tmp, pattern = "\\.rds$"), "canon.rds")
})

test_that("a wrong lib_write call in a bundle fails its run with the teaching message on stderr", {
  # The smoke executor captures subprocess stderr as repair evidence, so the
  # canonical signature must reach stderr when a real bundle program runs.
  bundle <- withr::local_tempdir()
  write_helpers(bundle)
  write_formats(list(), bundle)
  write_autoexec(NULL, bundle, library_map = list(
    work = list(read_path = bundle, write_path = bundle, engine = "rds", write = "rds")))
  writeLines(c(
    module_bootstrap(),
    "adsl <- data.frame(x = 1)",
    'lib_write("work.adsl", adsl)'
  ), file.path(bundle, "prog.R"))

  r <- callr::rscript(file.path(bundle, "prog.R"), wd = bundle,
                      show = FALSE, fail_on_status = FALSE)
  expect_false(identical(r$status, 0L))
  expect_match(r$stderr, "data frame first", fixed = TRUE)
  expect_match(r$stderr, 'lib_write(df, "lib", "member")', fixed = TRUE)
  expect_false(file.exists(file.path(bundle, "adsl.rds")))
})

test_that("sas_sort orders special missing values as SAS does", {
  d <- data.frame(v = c(haven::tagged_na("z"), 5, NA, haven::tagged_na("a"), -1,
                        haven::tagged_na("_")), row = 1:6)
  expect_identical(sas_sort(d, by = "v")$row, c(6L, 3L, 4L, 1L, 5L, 2L))
  expect_identical(sas_sort(d, by = "v", descending = "v")$row, c(2L, 5L, 1L, 4L, 3L, 6L))
  d2 <- data.frame(v = c(haven::tagged_na("B"), haven::tagged_na("a")), row = 1:2)
  expect_identical(sas_sort(d2, by = "v")$row, c(2L, 1L))
})

test_that("sas_merge matches character BY values as SAS compares them", {
  out <- sas_merge(data.frame(k = c("A", "B"), x = 1:2),
                   data.frame(k = c("A  ", "B"), y = c(10, 20)), by = "k", keep = "full")
  expect_identical(nrow(out), 2L)
  expect_identical(out$x, 1:2); expect_identical(out$y, c(10, 20))
  out <- sas_merge(data.frame(k = c("", "B"), x = 1:2),
                   data.frame(k = c(NA, "B"), y = c(10, 20)), by = "k", keep = "full")
  expect_identical(nrow(out), 2L); expect_identical(out$y, c(10, 20))
  out <- sas_merge(data.frame(k = " A", x = 1L), data.frame(k = "A", y = 2), by = "k", keep = "full")
  expect_identical(nrow(out), 2L)
})

test_that("sas_merge matches names without regard to case", {
  out <- sas_merge(data.frame(ID = 1:2, Val = 1:2), data.frame(id = 1:2, VAL = c(9L, 8L), y = 3:4),
                   by = "Id")
  expect_identical(names(out), c("ID", "Val", "y"))
  expect_identical(out$Val, c(9L, 8L))
  expect_error(sas_merge(data.frame(a = 1), data.frame(a = 1), by = "zz"),
               "sas_merge: by variable not found in dataset: zz", fixed = TRUE)
})

test_that("sas_merge keeps special missing values apart", {
  a <- data.frame(v = c(haven::tagged_na("a"), 1), x = 1:2)
  out <- sas_merge(a, data.frame(v = c(NA, 1), y = c(10, 20)), by = "v", keep = "full")
  expect_identical(nrow(out), 3L)
  expect_identical(out$x, c(NA, 1L, 2L)); expect_identical(out$y, c(10, NA, 20))
  out <- sas_merge(a, data.frame(v = c(haven::tagged_na("A"), 1), y = c(10, 20)), by = "v", keep = "full")
  expect_identical(nrow(out), 2L)
})

test_that("sas_merge refuses what SAS refuses and handles empty inputs", {
  expect_error(sas_merge(data.frame(k = 1), data.frame(k = "1"), by = "k"),
               "sas_merge: by variable k is numeric in one dataset and character in the other", fixed = TRUE)
  # "A" and "A " are one BY value, so both sides repeat it.
  expect_message(out <- sas_merge(data.frame(k = c("A", "A "), x = 1:2), data.frame(k = c("A", "A"), y = 1:2), by = "k"),
                 "repeats of BY values")
  expect_identical(out$x, 1:2); expect_identical(out$y, 1:2)
  b <- data.frame(k = c("A", "B"), y = c(10, 20))
  out <- sas_merge(data.frame(k = character(), x = integer()), b, by = "k", keep = "full")
  expect_identical(nrow(out), 2L); expect_true(all(is.na(out$x)))
})

test_that("sas_merge refuses column names whose case is ambiguous", {
  expect_error(
    sas_merge(data.frame(id = 1:2, x = 1:2), data.frame(ID = 1:2, id = 3:4, y = 1:2), by = "id"),
    "sas_merge: by variable id matches more than one column in a dataset: ID, id", fixed = TRUE)
  expect_error(
    sas_merge(data.frame(Id = 1:2, ID = 1:2), data.frame(id = 1:2, y = 1:2), by = "id"),
    "sas_merge: by variable id matches more than one column in a dataset: Id, ID", fixed = TRUE)
  expect_error(
    sas_merge(data.frame(id = 1:2, val = 1:2), data.frame(id = 1:2, VAL = 1:2, Val = 3:4), by = "id"),
    "sas_merge: columns VAL, Val of the second dataset both match column val of the first",
    fixed = TRUE)
  # Columns that differ only by case are fine when nothing renames them.
  out <- sas_merge(data.frame(id = 1:2, x = 1:2),
                   data.frame(id = 1:2, VAL = 1:2, Val = 3:4), by = "id")
  expect_identical(names(out), c("id", "x", "VAL", "Val"))
  expect_identical(out$Val, 3:4)
})

test_that("sas_merge refusals and key matching hold in both directions", {
  expect_error(sas_merge(data.frame(k = "1"), data.frame(k = 1), by = "k"),
               "sas_merge: by variable k is numeric in one dataset and character in the other", fixed = TRUE)
  a <- data.frame(k = c("A", "B"), x = 1:2)
  out <- sas_merge(a, data.frame(k = character(), y = numeric()), by = "k", keep = "full")
  expect_identical(out$k, c("A", "B")); expect_identical(out$x, 1:2)
  expect_true(all(is.na(out$y)))
  expect_identical(nrow(sas_merge(a, data.frame(k = character(), y = numeric()), by = "k",
                                  keep = "both")), 0L)
  ints <- data.frame(k = c(1L, 2L, NA), x = 1:3)
  dbls <- data.frame(k = c(2, 1, haven::tagged_na("a"), NA), y = c(20, 10, 99, 0))
  out <- sas_merge(ints, dbls, by = "k", keep = "full")
  expect_identical(nrow(out), 4L)
  # The integer NA matches the plain double missing value, not .A, and rows
  # follow SAS order (. < .A < numbers).
  expect_identical(out$x, c(3L, NA, 1L, 2L))
  expect_identical(out$y, c(0, 99, 10, 20))
  expect_identical(haven::na_tag(out$k), c(NA, "a", NA, NA))
})

test_that("sas_sort compares factor BY values as character", {
  df <- data.frame(k = factor(c("b", "a", "", "c"), levels = c("c", "b", "a", "")), v = 1:4)
  out <- sas_sort(df, by = "k")
  expect_identical(out$v, c(3L, 2L, 1L, 4L))
  expect_identical(levels(out$k), levels(df$k))
  expect_identical(sas_sort(df, by = "k", descending = "k")$v, c(4L, 1L, 2L, 3L))
  # sas_merge matches factor keys as character, so its BY order must agree.
  a <- data.frame(k = factor(c("b", "a", "c")), x = 1:3)
  b <- data.frame(k = factor(c("a", "b", "c"), levels = c("c", "b", "a")), y = c(10, 20, 30))
  expect_identical(as.character(sas_merge(a, b, by = "k")$k), c("a", "b", "c"))
})

test_that("sas_sort refuses a BY name whose case is ambiguous", {
  amb <- data.frame(id = c(2, 1), ID = c(10, 20))
  expect_error(sas_sort(amb, by = "id"),
               "sas_sort: by variable id matches more than one column in the dataset: id, ID",
               fixed = TRUE)
  expect_error(sas_sort(amb, by = "ID"), "matches more than one column", fixed = TRUE)
  expect_identical(sas_sort(data.frame(k = 2:1, x = 1:2, X = 3:4), by = "k")$k, 1:2)
})

test_that("sas_sort checks its BY variables on an empty data frame", {
  # PROC SORT refuses a missing BY variable whether or not there are rows, and
  # sas_merge() already checks empty inputs.
  empty <- data.frame(id = numeric(), ID = numeric())
  expect_error(sas_sort(empty, by = "nope"),
               "sas_sort: by variable not found in dataset: nope", fixed = TRUE)
  expect_error(sas_sort(empty, by = "id"), "matches more than one column", fixed = TRUE)
  one <- empty[, "id", drop = FALSE]
  expect_identical(sas_sort(one, by = "ID"), one)
})

test_that("sas_merge combines a factor with a character column by value", {
  # Base assignment between a factor and a character vector writes level codes
  # or NA. SAS has no factors, so the values are combined as character.
  key_in_a <- sas_merge(data.frame(k = factor(c("b", "a")), va = 1:2),
                        data.frame(k = c("a ", "c"), vb = 10:11), by = "k")
  expect_identical(key_in_a$k, c("a ", "b", "c"))
  expect_identical(key_in_a$va, c(2L, 1L, NA))
  expect_identical(key_in_a$vb, c(10L, NA, 11L))

  key_in_b <- expect_no_warning(
    sas_merge(data.frame(k = c("c", "a"), va = 1:2),
              data.frame(k = factor(c("a", "b")), vb = 10:11), by = "k"))
  expect_identical(key_in_b$k, c("a", "b", "c"))
  expect_identical(key_in_b$va, c(2L, NA, 1L))

  shared <- sas_merge(data.frame(id = c(1, 2), label = factor(c("hi", "lo"))),
                      data.frame(id = c(2, 3), label = c("low", "mid")), by = "id")
  expect_identical(shared$label, c("hi", "low", "mid"))
})

test_that("sas_merge combines factors with different levels by value", {
  different <- expect_no_warning(
    sas_merge(data.frame(k = factor(c("b", "a"), levels = c("b", "a")), va = 1:2),
              data.frame(k = factor(c("a", "c"), levels = c("a", "c")), vb = 10:11), by = "k"))
  expect_identical(different$k, c("a", "b", "c"))
  expect_identical(different$va, c(2L, 1L, NA))

  # Factors that already share their levels were combined correctly and stay
  # factors, so a level order chosen for display survives the merge.
  lv <- c("c", "b", "a")
  same <- sas_merge(data.frame(k = factor(c("b", "a"), levels = lv), va = 1:2),
                    data.frame(k = factor(c("a", "c"), levels = lv), vb = 10:11), by = "k")
  expect_s3_class(same$k, "factor")
  expect_identical(levels(same$k), lv)
  expect_identical(as.character(same$k), c("a", "b", "c"))
})

test_that("chr_cmp tells SAS special missing values apart", {
  key <- c(NA_real_, haven::tagged_na("a"), haven::tagged_na("b"), 1)
  # `key = .` is true for the ordinary missing value only.
  expect_identical(chr_cmp(key, NA_real_, "=="), c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(chr_cmp(key, NA_real_, "!="), c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(chr_cmp(NA_real_, key, "=="), c(TRUE, FALSE, FALSE, FALSE))
  # A tag written in either case names the same special missing value.
  expect_identical(chr_cmp(key, haven::tagged_na("A"), "=="), c(FALSE, TRUE, FALSE, FALSE))
  # SAS orders ._ < . < .A < ... < .Z, all below every number.
  expect_identical(chr_cmp(key, NA_real_, ">"), c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(chr_cmp(key, haven::tagged_na("a"), "<="), c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(chr_cmp(key, haven::tagged_na("a"), ">="), c(FALSE, TRUE, TRUE, TRUE))
  expect_true(chr_cmp(haven::tagged_na("_"), NA_real_, "<"))
  expect_identical(chr_cmp(key, -1e300, "<"), c(TRUE, TRUE, TRUE, FALSE))
  expect_identical(chr_cmp(key, NA_real_), c(0L, 1L, 1L, 1L))
  expect_identical(chr_cmp(NA_real_, key), c(0L, -1L, -1L, -1L))
  # A missing value that carries no tag is the ordinary one.
  expect_identical(chr_cmp(c(NA_integer_, 1L), NA_real_, "=="), c(TRUE, FALSE))
  expect_true(chr_cmp(NaN, NA_real_, "=="))
  expect_true(chr_cmp(NA, NA_real_, "=="))
  # Numbers and ordinary missing values compare as before.
  expect_identical(chr_cmp(c(61, 70, NA), c(61, 60, NA), op = "=="), c(TRUE, FALSE, TRUE))
  expect_identical(chr_cmp(c(1, NA, 3), c(1, 2, 2), op = "<"), c(FALSE, TRUE, FALSE))
  expect_identical(chr_cmp(c(1, NA, 3), c(1, 2, 2)), c(0L, -1L, 1L))
  expect_identical(chr_cmp(numeric(), NA_real_, "=="), logical())
})

test_that("sas_sort orders a later BY variable within the missing values of an earlier one", {
  # Every missing value of a BY variable is one BY value, so the next BY
  # variable decides the order among those rows.
  rows <- data.frame(id = c(2, 1, 2), obs = 1:3)
  sites <- list(blank = "", padded = c("", "  ", NA), integer = NA_integer_,
                number = NA_real_, factor = factor(c("", NA, "")), logical = NA)
  for (kind in names(sites)) {
    d <- cbind(site = sites[[kind]], rows)
    expect_identical(sas_sort(d, by = c("site", "id"))$obs, c(2L, 1L, 3L), info = kind)
    expect_identical(sas_sort(d, by = c("site", "id"), descending = "site")$obs,
                     c(2L, 1L, 3L), info = kind)
    expect_identical(sas_sort(d, by = c("site", "id"), descending = "id")$obs,
                     c(1L, 3L, 2L), info = kind)
    # NODUPKEY: rows 1 and 3 hold the same BY values and are not neighbours
    # in the input.
    expect_identical(sas_sort(d, by = c("site", "id"), nodupkey = TRUE)$obs,
                     c(2L, 1L), info = kind)
    expect_identical(sas_sort(d, by = c("site", "id"), descending = "id", nodupkey = TRUE)$obs,
                     c(1L, 2L), info = kind)
  }
  # Missing and present values of the first BY variable together.
  mixed <- data.frame(site = c("B", "", "A", NA, "B", ""), id = c(1, 2, 1, 1, 1, 2), obs = 1:6)
  expect_identical(sas_sort(mixed, by = c("site", "id"))$obs, c(4L, 2L, 6L, 3L, 1L, 5L))
  expect_identical(sas_sort(mixed, by = c("site", "id"), nodupkey = TRUE)$obs, c(4L, 2L, 3L, 1L))
  expect_identical(sas_sort(mixed, by = c("site", "id"), descending = "site", nodupkey = TRUE)$obs,
                   c(1L, 3L, 4L, 2L))
})

test_that("sas_sort with nodupkey keeps the first row of each SAS BY value", {
  # Special missing values are different BY values.
  special <- data.frame(key = c(NA_real_, haven::tagged_na("a"), haven::tagged_na("b"), 1), obs = 1:4)
  expect_identical(sas_sort(special, by = "key", nodupkey = TRUE)$obs, 1:4)
  repeated <- data.frame(key = c(haven::tagged_na("a"), NA, haven::tagged_na("A"), NaN, 2, 2), obs = 1:6)
  expect_identical(sas_sort(repeated, by = "key", nodupkey = TRUE)$obs, c(2L, 1L, 5L))

  # Trailing blanks do not distinguish values, and a blank value is the missing one.
  text <- data.frame(key = c("A", "A ", "B", "", NA), obs = 1:5)
  expect_identical(sas_sort(text, by = "key", nodupkey = TRUE)$obs, c(4L, 1L, 3L))
  expect_identical(sas_sort(transform(text, key = factor(key)), by = "key", nodupkey = TRUE)$obs,
                   c(4L, 1L, 3L))

  # Every BY variable takes part, in either direction.
  two <- data.frame(g = c("x", "x", "y", "x", "x"), n = c(2L, NA, 1L, 2L, NA), obs = 1:5)
  expect_identical(sas_sort(two, by = c("g", "n"), descending = "n", nodupkey = TRUE)$obs,
                   c(1L, 2L, 3L))
  expect_identical(sas_sort(two, by = c("g", "n"), nodupkey = TRUE)$obs, c(2L, 1L, 3L))

  # Without the option every row is kept.
  expect_identical(sas_sort(text, by = "key")$obs, c(4L, 5L, 1L, 2L, 3L))
  expect_identical(nrow(sas_sort(text[0, ], by = "key", nodupkey = TRUE)), 0L)
  expect_identical(sas_sort(text[2, ], by = "key", nodupkey = TRUE)$obs, 2L)
})
