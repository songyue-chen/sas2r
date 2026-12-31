# The runtime as a package function and as the copy every bundle carries.
runtime_copies <- function(name) {
  bundle <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), bundle)
  list(package = get(name, envir = asNamespace("sas2r")), bundle = get(name, envir = bundle))
}

test_that("sas_if_else gives no values for a step with no rows", {
  for (if_else in runtime_copies("sas_if_else")) {
    expect_identical(if_else(logical(0), numeric(0), NA_real_), numeric(0))
    expect_identical(if_else(logical(0), "Y", "N"), character(0))
    expect_identical(if_else(logical(0), character(0), NA), character(0))
    # A constant condition over a column with no rows is still no rows.
    expect_identical(if_else(TRUE, numeric(0), 0), numeric(0))
    dates <- if_else(logical(0), as.Date(character(0)), NA)
    expect_s3_class(dates, "Date")
    expect_length(dates, 0L)
    empty <- data.frame(age = numeric(0))
    empty$flag <- if_else(empty$age >= 65, "Y", "N")
    expect_identical(as.vector(empty$flag), character(0))
    # Rows are unchanged where there are some.
    expect_identical(if_else(c(TRUE, NA, FALSE), "yes", "no"), c("yes", "no", "no"))
    expect_identical(if_else(TRUE, c(1, 2), 0), c(1, 2))
  }
})

test_that("sas_merge pairs the rows of a BY group in order where a key repeats and a column is shared", {
  for (merge_by in runtime_copies("sas_merge")) {
    # Many rows beside one: SAS reads the single row once, so its value of a
    # shared column is on the first row only (SAS note 48705).
    many <- data.frame(id = c(1, 1, 1, 2), name = c("a1", "a2", "a3", "a4"), score = c(100, 99, 98, 97))
    one <- data.frame(id = c(1, 2), name = c("b1", "b2"), site = c("S1", "S2"))
    out <- merge_by(many, one, by = "id")
    expect_identical(names(out), c("id", "name", "score", "site"))
    expect_identical(out$name, c("b1", "a2", "a3", "b2"))
    expect_identical(out$score, c(100, 99, 98, 97))
    expect_identical(out$site, c("S1", "S1", "S1", "S2"))
    # One row beside many: every row of the later dataset is read after it.
    out <- merge_by(one, many, by = "id")
    expect_identical(names(out), c("id", "name", "site", "score"))
    expect_identical(out$name, c("a1", "a2", "a3", "a4"))
    expect_identical(out$site, c("S1", "S1", "S1", "S2"))
    # A missing value read from the later dataset replaces the earlier value.
    out <- merge_by(data.frame(id = c(1, 1), x = c(5, 6)), data.frame(id = 1, x = NA_real_), by = "id")
    expect_identical(out$x, c(NA, 6))
  }
})

test_that("sas_merge walks a many-to-many BY group row by row and records the SAS note", {
  for (merge_by in runtime_copies("sas_merge")) {
    a <- data.frame(k = c(1, 1, 1, 2), u = c("u1", "u2", "u3", "u4"), x = c("a1", "a2", "a3", "a4"))
    b <- data.frame(k = c(1, 1, 3), v = c(10, 20, 30), x = c("b1", "b2", "b3"))
    .sas2r_registry <- list()
    expect_message(out <- merge_by(a, b, by = "k"),
      "NOTE: MERGE statement has more than one data set with repeats of BY values", fixed = TRUE)
    expect_identical(out$k, c(1, 1, 1, 2, 3))
    expect_identical(out$u, c("u1", "u2", "u3", "u4", NA))
    # The exhausted dataset keeps the values of its last row in the group.
    expect_identical(out$v, c(10, 20, 20, NA, 30))
    expect_identical(out$x, c("b1", "b2", "a3", "a4", "b3"))
    notes <- get0(".sas2r_log_notes", inherits = FALSE)
    expect_length(notes, 1L)
    expect_identical(notes[[1L]][c("note", "by", "groups")], list(note = "merge_repeats", by = "k", groups = 1L))
    rm(.sas2r_log_notes)
    # The longer side may be the later dataset.
    out <- suppressMessages(merge_by(b, a, by = "k"))
    expect_identical(out$k, c(1, 1, 1, 2, 3))
    expect_identical(out$v, c(10, 20, 20, NA, 30))
    expect_identical(out$x, c("a1", "a2", "a3", "a4", "b3"))
    # IN= holds for the whole BY group.
    both <- suppressMessages(merge_by(a, b, by = "k", keep = "both"))
    expect_identical(both$u, c("u1", "u2", "u3"))
    expect_identical(suppressMessages(merge_by(a, b, by = "k", keep = "right_only"))$v, 30)
    expect_length(get0(".sas2r_log_notes", inherits = FALSE), 3L)
    rm(.sas2r_log_notes)
    # Repeats in different BY groups are not many-to-many: no note.
    expect_no_message(apart <- merge_by(data.frame(k = c(1, 1, 2), x = 1:3), data.frame(k = c(1, 2, 2), y = 4:6), by = "k"))
    expect_identical(apart$x, c(1L, 2L, 3L, 3L))
    expect_identical(apart$y, c(4L, 4L, 5L, 6L))
    expect_null(get0(".sas2r_log_notes", inherits = FALSE))
  }
})

test_that("sas_sort and sas_merge keep the attributes of a variable", {
  labelled <- function(x, label, format = NULL) {
    attr(x, "label") <- label
    if (!is.null(format)) attr(x, "format.sas") <- format
    x
  }
  a <- data.frame(id = c(2, 1, 1))
  a$id <- labelled(a$id, "Identifier")
  a$when <- labelled(as.Date(c("2026-01-03", "2026-01-01", "2026-01-02")), "Date of visit", "DATE9")
  a$txt <- labelled(c("c", "a", "b"), "Text")
  for (sort_by in runtime_copies("sas_sort")) {
    out <- sort_by(a, by = c("id", "txt"))
    expect_identical(out$txt, labelled(c("a", "b", "c"), "Text"))
    expect_identical(attr(out$id, "label"), "Identifier")
    expect_s3_class(out$when, "Date")
    expect_identical(attr(out$when, "format.sas"), "DATE9")
    expect_identical(attr(sort_by(a, by = "id", nodupkey = TRUE)$txt, "label"), "Text")
    empty <- data.frame(id = numeric(0))
    empty$txt <- labelled(character(0), "Text")
    expect_identical(attr(sort_by(empty, by = "id")$txt, "label"), "Text")
  }
  b <- data.frame(id = c(1, 2), site = c("S1", "S2"), txt = c("x", "y"))
  b$site <- labelled(b$site, "Site")
  b$txt <- labelled(b$txt, "Later label", "$CHAR8")
  for (merge_by in runtime_copies("sas_merge")) {
    out <- merge_by(a, b, by = "id")
    expect_identical(attr(out$id, "label"), "Identifier")
    expect_identical(attr(out$site, "label"), "Site")
    expect_identical(attr(out$when, "label"), "Date of visit")
    expect_s3_class(out$when, "Date")
    # A shared variable takes each attribute from the first dataset that has it.
    expect_identical(attr(out$txt, "label"), "Text")
    expect_identical(attr(out$txt, "format.sas"), "$CHAR8")
    expect_identical(as.vector(out$txt), c("x", "b", "y"))
  }
})

test_that("sas_attrib gives the declared length, type and label of a DATA step variable", {
  for (attrib in runtime_copies("sas_attrib")) {
    adsl <- data.frame(usubjid = c("0001", "0002", NA), arm = c("Placebo", "Active drug", " "),
      age = c(70, 61, NA))
    out <- attrib(adsl,
      lengths = c(ARM = "$6", agegr1 = "$5.", aval = "8", age = "8"),
      labels = c(arm = "Planned Arm", agegr1 = "Age Group", AGE = "Age (years)"))
    # A character value longer than its declared length is cut, as SAS cuts it
    # on assignment; a missing value stays missing and a blank stays blank.
    expect_identical(as.vector(out$arm), c("Placeb", "Active", " "))
    # A declared variable the data lacks is created missing, in declared order.
    expect_identical(names(out), c("usubjid", "arm", "age", "agegr1", "aval"))
    expect_identical(as.vector(out$agegr1), rep(NA_character_, 3L))
    expect_identical(as.vector(out$aval), rep(NA_real_, 3L))
    # A numeric length does not change a number.
    expect_identical(as.vector(out$age), c(70, 61, NA))
    expect_identical(attr(out$arm, "label"), "Planned Arm")
    expect_identical(attr(out$agegr1, "label"), "Age Group")
    expect_identical(attr(out$age, "label"), "Age (years)")
    expect_null(attr(out$usubjid, "label"))
    # A blank label removes one, as LABEL x = ' ' does; other attributes stay.
    relabelled <- out
    attr(relabelled$arm, "format.sas") <- "$CHAR6"
    relabelled <- attrib(relabelled, lengths = c(arm = "$3"), labels = c(arm = " "))
    expect_null(attr(relabelled$arm, "label"))
    expect_identical(attr(relabelled$arm, "format.sas"), "$CHAR6")
    expect_identical(as.vector(relabelled$arm), c("Pla", "Act", " "))
    # Nothing declared is nothing changed, also for a step with no rows.
    expect_identical(attrib(adsl), adsl)
    empty <- attrib(adsl[0, , drop = FALSE], lengths = c(flag = "$1", n = "8"))
    expect_identical(nrow(empty), 0L)
    expect_identical(as.vector(empty$flag), character(0))
    expect_identical(empty$n, numeric(0))
    # The class a frame read by lib_read() carries is kept.
    read <- structure(adsl, class = c("sas2r_dataset", "data.frame"))
    expect_s3_class(attrib(read, lengths = c(arm = "$2")), "sas2r_dataset")
    tbl <- attrib(tibble::as_tibble(adsl), lengths = c(arm = "$2", new = "$1"))
    expect_s3_class(tbl, "tbl_df")
    expect_identical(as.vector(tbl$arm), c("Pl", "Ac", " "))

    # A factor is a character variable; its label stays.
    level <- data.frame(f = factor(c("high", "low")))
    attr(level$f, "label") <- "Level"
    cut <- attrib(level, lengths = c(f = "$2"))
    expect_identical(as.vector(cut$f), c("hi", "lo"))
    expect_identical(attr(cut$f, "label"), "Level")
    expect_null(attr(cut$f, "levels"))

    # SAS stops on a variable declared both character and numeric.
    expect_error(attrib(adsl, lengths = c(age = "$3")), "numeric in the data and declared character", fixed = TRUE)
    expect_error(attrib(adsl, lengths = c(arm = "8")), "character in the data and declared numeric", fixed = TRUE)
    # A label needs its variable: one the data lacks must be declared.
    expect_error(attrib(adsl, labels = c(nosuch = "No such")), "nosuch", fixed = TRUE)
    expect_error(attrib(adsl, lengths = c(arm = "twenty")), "lengths", fixed = TRUE)
    expect_error(attrib(adsl, lengths = c("$20")), "lengths", fixed = TRUE)
    expect_error(attrib(adsl, lengths = c(arm = "$0")), "lengths", fixed = TRUE)
    expect_error(attrib(adsl, lengths = c(arm = "$3", ARM = "$4")), "once", fixed = TRUE)
    expect_error(attrib(adsl, labels = list(arm = 1)), "labels", fixed = TRUE)
    expect_error(attrib(list(a = 1), lengths = c(a = "8")), "data frame", fixed = TRUE)
  }
})

test_that("sas_set reads its datasets one after the other, as SET with several datasets does", {
  for (set in runtime_copies("sas_set")) {
    first <- data.frame(USUBJID = c("01", "02"), aval = c(1, 2))
    attr(first$USUBJID, "label") <- "Subject"
    second <- data.frame(usubjid = "03", visit = "WEEK 2", aval = 3)
    attr(second$usubjid, "label") <- "Subject identifier"
    attr(second$aval, "format.sas") <- "8.2"
    attr(second$visit, "label") <- "Visit"
    out <- set(first, second)
    # Variables in order of first appearance, under the first spelling; a
    # dataset that lacks one gives missing values.
    expect_identical(names(out), c("USUBJID", "aval", "visit"))
    expect_identical(as.vector(out$USUBJID), c("01", "02", "03"))
    expect_identical(as.vector(out$aval), c(1, 2, 3))
    expect_identical(as.vector(out$visit), c(NA, NA, "WEEK 2"))
    # Each attribute comes from the first dataset that has it.
    expect_identical(attr(out$USUBJID, "label"), "Subject")
    expect_identical(attr(out$aval, "format.sas"), "8.2")
    expect_identical(attr(out$visit, "label"), "Visit")
    # The dataset a row came from, for IN= and INDSNAME= logic.
    marked <- set(first, second, first, id = "source")
    expect_identical(names(marked), c("USUBJID", "aval", "visit", "source"))
    expect_identical(marked$source, c(1L, 1L, 2L, 3L, 3L))
    # A dataset with no rows still supplies its variables and their attributes.
    shell <- data.frame(seq = numeric(0), USUBJID = character(0))
    attr(shell$seq, "label") <- "Sequence"
    templated <- set(shell, first)
    expect_identical(names(templated), c("seq", "USUBJID", "aval"))
    expect_identical(as.vector(templated$seq), c(NA_real_, NA_real_))
    expect_identical(attr(templated$seq, "label"), "Sequence")
    expect_identical(attr(templated$USUBJID, "label"), "Subject")
    expect_identical(nrow(set(shell, shell)), 0L)
    expect_identical(names(set(shell, shell)), c("seq", "USUBJID"))
    # One dataset is itself; a column that is missing everywhere has no type yet.
    expect_identical(as.vector(set(first)$aval), c(1, 2))
    untyped <- set(data.frame(id = 1, note = NA), data.frame(id = 2, note = "late"))
    expect_identical(untyped$note, c(NA, "late"))
    # The interleave of SET with BY is the stable sort of the result.
    a <- data.frame(id = c(1, 3), src = "a"); b <- data.frame(id = c(1, 2), src = "b")
    expect_identical(sas_sort(set(a, b), by = "id")$src, c("a", "b", "b", "a"))
    read <- structure(first, class = c("sas2r_dataset", "data.frame"))
    expect_s3_class(set(read, second), "sas2r_dataset")
    expect_s3_class(set(tibble::as_tibble(first), second), "tbl_df")
    grouped <- set(dplyr::group_by(tibble::as_tibble(first), USUBJID), second)
    expect_false(inherits(grouped, "grouped_df"))
    expect_identical(nrow(grouped), 3L)

    # R types SAS does not have: a factor is character, and a column keeps
    # what makes it a date, a special missing value or a labelled value.
    typed <- data.frame(id = 1:2, d = as.Date(c("2020-01-01", "2020-01-02")), f = factor(c("x", "y")),
      v = c(1, haven::tagged_na("a")))
    attr(typed$f, "label") <- "Flag"
    more <- data.frame(ID = 3, d = as.Date("2021-05-05"), f = "z", v = haven::tagged_na("b"))
    mixed <- set(typed, more)
    expect_identical(as.vector(mixed$f), c("x", "y", "z"))
    expect_identical(attr(mixed$f, "label"), "Flag")
    expect_identical(mixed$d, as.Date(c("2020-01-01", "2020-01-02", "2021-05-05")))
    expect_identical(mixed$id, c(1, 2, 3))
    expect_identical(haven::na_tag(mixed$v), c(NA, "a", "b"))
    expect_identical(levels(set(typed, typed)$f), c("x", "y"))
    scale <- data.frame(s = haven::labelled(c(1, 2), c(low = 1, high = 2), label = "Scale"))
    scaled <- set(scale, data.frame(s = 3))
    expect_identical(as.vector(unclass(scaled$s)), c(1, 2, 3))
    expect_identical(attr(scaled$s, "label"), "Scale")
    expect_identical(names(set(data.frame(), data.frame(q = 1))), "q")
    # A date beside a plain number is not combined silently.
    expect_error(set(typed["d"], data.frame(d = 22000)), "variable d cannot be read from every dataset", fixed = TRUE)

    # SAS stops on a variable that is character in one dataset and numeric in another.
    expect_error(set(first, data.frame(usubjid = 3)),
      "USUBJID is character in one dataset and numeric in another", fixed = TRUE)
    expect_error(set(), "data frame", fixed = TRUE)
    expect_error(set(first, "second"), "data frame", fixed = TRUE)
    expect_error(set(first, second, id = "AVAL"), "id", fixed = TRUE)
    expect_error(set(first, second, id = c("a", "b")), "id", fixed = TRUE)
  }
})

# Runs `body` once with the package's runtime and once with the copy a bundle
# carries. `body` is a function that names the helpers directly; it gets its
# own registry, so lib_write() and lib_read() work inside it.
in_each_runtime <- function(body) {
  bundle <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), bundle)
  for (runtime in list(asNamespace("sas2r"), bundle)) {
    run <- body
    environment(run) <- new.env(parent = runtime)
    run()
  }
}

test_that("sas_attrib keeps a logical flag declared numeric as 1 and 0", {
  for (attrib in runtime_copies("sas_attrib")) {
    flags <- data.frame(flag = c(TRUE, FALSE, NA))
    attr(flags$flag, "label") <- "Flag"
    out <- attrib(flags, lengths = c(flag = "8"))
    expect_identical(as.vector(out$flag), c(1, 0, NA))
    expect_identical(attr(out$flag, "label"), "Flag")
    # A column with no value yet carries no type: it becomes missing numbers.
    empty <- data.frame(flag = c(NA, NA))
    attr(empty$flag, "label") <- "Flag"
    out <- attrib(empty, lengths = c(flag = "8"))
    expect_identical(as.vector(out$flag), c(NA_real_, NA_real_))
    expect_identical(attr(out$flag, "label"), "Flag")
    expect_identical(attrib(data.frame(flag = logical(0)), lengths = c(flag = "8"))$flag, numeric(0))
    # A flag is a number in SAS, so a character declaration is the SAS error.
    expect_error(attrib(flags, lengths = c(flag = "$1")), "numeric in the data and declared character")
    # A name that two columns answer to is not one variable.
    expect_error(attrib(data.frame(A = "x", a = "y"), lengths = c(a = "$1")), "more than one column")
    expect_error(attrib(data.frame(A = "x", a = "y"), labels = c(A = "Letter")), "more than one column")
  }
})

test_that("sas_attrib counts a character length in bytes of UTF-8 text in any locale", {
  for (attrib in runtime_copies("sas_attrib")) {
    cut <- function(text, length) attrib(data.frame(s = text), lengths = c(s = length))$s
    for (locale in c("C", Sys.getlocale("LC_CTYPE"))) withr::with_locale(c(LC_CTYPE = locale), {
      # The two bytes of the accented letter fill $2; $3 has room for one more.
      expect_identical(as.vector(cut("\u00e9AB", "$2")), "\u00e9")
      expect_identical(as.vector(cut("\u00e9AB", "$3")), "\u00e9A")
      # A character that does not fit whole is left out, not split.
      expect_identical(as.vector(cut("A\u00e9B", "$2")), "A")
      expect_identical(as.vector(cut(c("ABCD", NA, "", "\u4e2d\u6587"), "$3")), c("ABC", NA, "", "\u4e2d"))
      expect_identical(Encoding(as.vector(cut("\u00e9AB", "$2"))), "UTF-8")
    })
  }
})

test_that("sas_merge gives a variable of both datasets one type, one label and one format", {
  for (merge in runtime_copies("sas_merge")) {
    # SAS refuses a variable that is character in one dataset and numeric in
    # the other, whether or not a BY value repeats.
    expect_error(merge(data.frame(id = c(1, 1), x = c(10, 20)), data.frame(id = 1, x = "a"), by = "id"),
                 "x is character in one dataset and numeric in the other")
    expect_error(merge(data.frame(id = c(1, 2), x = c(10, 20)), data.frame(id = 1, x = "a"), by = "id"),
                 "x is character in one dataset and numeric in the other")
    # A date and a plain number count days from different starts.
    dated <- data.frame(id = c(1, 1), x = as.Date(c("1960-01-01", "1960-01-02")))
    expect_error(merge(dated, data.frame(id = 1, x = 100), by = "id"), "x .*Date.*numeric")
    expect_error(merge(data.frame(id = 1, x = 100), dated, by = "id"), "x .*numeric.*Date")
    both <- merge(dated, data.frame(id = 1, x = as.Date("2020-01-01")), by = "id")
    expect_identical(both$x, as.Date(c("2020-01-01", "1960-01-02")))
    # Numbers of two R types are one SAS type; a column with no value has none.
    mixed <- merge(data.frame(id = c(1L, 1L), x = c(1L, 2L)), data.frame(id = 1, x = 0.5), by = "id")
    expect_identical(mixed$x, c(0.5, 2))
    blank <- merge(data.frame(id = c(1, 2), x = NA), data.frame(id = 2, x = "b"), by = "id")
    expect_identical(blank$x, c(NA, "b"))
    blank <- merge(data.frame(id = c(1, 2), x = c("a", "b")), data.frame(id = 2, x = NA), by = "id")
    expect_identical(blank$x, c("a", NA))
    # The label and the format come from the first dataset that has one.
    first <- data.frame(id = 1, x = 1); second <- data.frame(id = 1, x = 2, y = 3)
    attr(first$x, "label") <- "FIRST"
    attr(second$x, "label") <- "SECOND"; attr(second$x, "format.sas") <- "BEST8"
    attr(second$y, "label") <- "Only here"
    out <- merge(first, second, by = "id")
    expect_identical(attr(out$x, "label"), "FIRST")
    expect_identical(attr(out$x, "format.sas"), "BEST8")
    expect_identical(attr(out$y, "label"), "Only here")
    first$x <- haven::labelled(1, label = "FIRST"); second$x <- haven::labelled(2, label = "SECOND")
    out <- merge(first, second, by = "id")
    expect_identical(attr(out$x, "label"), "FIRST")
    expect_identical(as.vector(unclass(out$x)), 2)
  }
})

test_that("sas_set refuses two columns of one dataset that SAS reads as one variable", {
  for (set in runtime_copies("sas_set")) {
    expect_error(set(data.frame(A = 1, a = 2), data.frame(a = 3)), "dataset 1 .*A, a")
    expect_error(set(data.frame(a = 3), data.frame(Code = "x", CODE = "y")), "dataset 2 .*Code, CODE")
  }
})

test_that("a declared length travels from an empty template to the SET or MERGE that reads it first", {
  suppressMessages(in_each_runtime(function() {
    .sas2r_registry <- list()
    root <- tempfile("work"); dir.create(root)
    sas2r_libname_assign("work", root, engine = "rds", write = "rds")
    shell <- sas_attrib(data.frame(), lengths = c(usubjid = "$4", code = "$2", n = "8"),
                        labels = c(code = "Code"))
    expect_identical(attr(shell$code, "sas2r_length"), c(code = 2L))
    expect_null(attr(shell$n, "sas2r_length"))
    lib_write(shell, "work", "shell")
    data <- data.frame(USUBJID = c("S001", "S002"), CODE = c("ABCD", "XY"), n = c(1, 2))
    # SET: the first dataset fixes the length, so the value is cut as it is
    # read and a flag derived from it sees the cut value.
    read <- sas_set(lib_read("work", "shell"), data)
    expect_identical(as.vector(read$code), c("AB", "XY"))
    expect_identical(read$code == "AB", c(TRUE, FALSE))
    expect_identical(attr(read$code, "label"), "Code")
    expect_identical(attr(read$code, "sas2r_length"), c(code = 2L))
    # MERGE: the same, with the BY variable taken at its declared length too.
    merged <- sas_merge(lib_read("work", "shell"), data, by = "usubjid")
    expect_identical(as.vector(merged$code), c("AB", "XY"))
    expect_identical(merged$code == "AB", c(TRUE, FALSE))
    expect_identical(attr(merged$code, "sas2r_length"), c(code = 2L))
    expect_identical(as.vector(merged$usubjid), c("S001", "S002"))
    # The length goes on to the next reader, and a later declaration replaces it.
    again <- sas_set(read, data.frame(code = "LONGER"))
    expect_identical(as.vector(again$code), c("AB", "XY", "LO"))
    wider <- sas_attrib(read, lengths = c(code = "$8"))
    expect_identical(as.vector(sas_set(wider, data.frame(code = "LONGER"))$code), c("AB", "XY", "LONGER"))
  }))
})

test_that("a declared length is used only from the first dataset and only while the column is as declared", {
  suppressMessages(in_each_runtime(function() {
    declared <- sas_attrib(data.frame(code = "AB"), lengths = c(code = "$2"))
    plain <- data.frame(code = "ABCD")
    # R knows no length for the first dataset's column: nothing is cut, and
    # the result claims no length.
    out <- sas_set(plain, declared)
    expect_identical(as.vector(out$code), c("ABCD", "AB"))
    expect_null(attr(out$code, "sas2r_length"))
    out <- sas_merge(cbind(id = 1, plain), cbind(id = 2, declared), by = "id")
    expect_identical(as.vector(out$code), c("ABCD", "AB"))
    expect_null(attr(out$code, "sas2r_length"))
    # Values that no longer fit show that R code changed the column after the
    # declaration: the length is not applied to anything.
    grown <- declared
    grown$code[] <- "ABCDEF"
    attr(grown$code, "sas2r_length") <- c(code = 2L)
    out <- sas_set(grown, plain)
    expect_identical(as.vector(out$code), c("ABCDEF", "ABCD"))
    expect_null(attr(out$code, "sas2r_length"))
    # A length declared for another name came with a copied column.
    copied <- data.frame(other = declared$code)
    out <- sas_set(copied, data.frame(other = "ABCD"))
    expect_identical(as.vector(out$other), c("AB", "ABCD"))
    expect_null(attr(out$other, "sas2r_length"))
    out <- sas_merge(cbind(id = 1, copied), data.frame(id = 1, other = "ABCD"), by = "id")
    expect_identical(as.vector(out$other), "ABCD")
    expect_null(attr(out$other, "sas2r_length"))
    # A variable only the later dataset has keeps what that dataset declares.
    out <- sas_merge(data.frame(id = 1), cbind(id = 1, declared), by = "id")
    expect_identical(attr(out$code, "sas2r_length"), c(code = 2L))
  }))
})

test_that("sas_attrib gives an assigned variable the length and label the dataset read declares", {
  for (attrib in runtime_copies("sas_attrib")) {
    first <- attrib(data.frame(id = c(1, 2), code = c("A", "A"), n = c(1, 2)),
      lengths = c(code = "$2"), labels = c(code = "First", n = "Count"))
    # An assignment in R makes a new column, which has neither.
    step <- first
    step$code <- c("A", "BCD"); step$n <- c(5, 6); step$other <- "LONGER"
    expect_null(attributes(step$code))
    out <- suppressMessages(attrib(step, like = first))
    expect_identical(as.vector(out$code), c("A", "BC"))
    expect_identical(attr(out$code, "sas2r_length"), c(code = 2L))
    expect_identical(attr(out$code, "label"), "First")
    expect_identical(attr(out$n, "label"), "Count")
    expect_identical(as.vector(out$n), c(5, 6))
    # A variable the dataset read did not have is a new one: nothing applies.
    expect_identical(out$other, c("LONGER", "LONGER"))
    # A value that fits keeps the length, so a later SET or MERGE still has it.
    step$code <- c("A", "B")
    expect_identical(attr(attrib(step, like = first)$code, "sas2r_length"), c(code = 2L))
    # The label is the variable's own, whatever the assigned value brought:
    # in `code = other;` R carries over the label of `other`.
    attr(step$code, "label") <- "Other"
    expect_identical(attr(attrib(step, like = first)$code, "label"), "First")
    unlabelled <- first
    attr(unlabelled$code, "label") <- NULL
    expect_null(attr(attrib(step, like = unlabelled)$code, "label"))
    # A LABEL statement still changes or clears a label. A LENGTH for a variable
    # the dataset read has changes nothing, as in SAS; one for a new variable counts.
    step$code <- c("A", "BCD")
    both <- suppressMessages(attrib(step, lengths = c(code = "$3", other = "$3"),
      labels = c(n = "N", code = " "), like = first))
    expect_identical(as.vector(both$code), c("A", "BC"))
    expect_identical(attr(both$code, "sas2r_length"), c(code = 2L))
    expect_identical(as.vector(both$other), c("LON", "LON"))
    expect_identical(attr(both$n, "label"), "N")
    expect_null(attr(both$code, "label"))
    expect_error(attrib(data.frame(n = c(5, 6)), lengths = c(n = "$3"), like = first), "which SAS rejects")
    undeclared <- data.frame(code = c("A", "A"))
    expect_identical(as.vector(attrib(step, lengths = c(code = "$1"), like = undeclared)$code), c("A", "BCD"))
    # RENAME: the declared length follows its variable to the new name, on the
    # caller's word. Without the pair, or under another, it stays behind.
    moved <- first
    names(moved)[names(moved) == "code"] <- "KEY"
    expect_identical(attr(moved$KEY, "sas2r_length"), c(code = 2L))
    named <- attrib(moved, renamed = c(key = "code"))
    expect_identical(attr(named$KEY, "sas2r_length"), c(key = 2L))
    expect_identical(attr(named$KEY, "label"), "First")
    expect_identical(attr(attrib(moved, renamed = c(key = "n"))$KEY, "sas2r_length"), c(code = 2L))
    expect_identical(attrib(moved, renamed = c(absent = "code")), moved)
    for (read in runtime_copies("sas_set")) {
      expect_identical(as.vector(suppressMessages(read(named, data.frame(KEY = "LONGER")))$KEY), c("A", "A", "LO"))
      expect_identical(as.vector(read(moved, data.frame(KEY = "LONGER"))$KEY), c("A", "A", "LONGER"))
    }
    # With the dataset read, the renamed column is described by its old name.
    out <- suppressMessages(attrib(data.frame(key = c("WXYZ", "Q")), like = first, renamed = c(key = "code")))
    expect_identical(as.vector(out$key), c("WX", "Q"))
    expect_identical(attr(out$key, "sas2r_length"), c(key = 2L))
    expect_identical(attr(out$key, "label"), "First")
    expect_error(attrib(first, renamed = "code"), "renamed")
    expect_error(attrib(first, renamed = c(key = "not a name")), "renamed")
    # Names match in any letter case, under the step's own spelling.
    upper <- suppressMessages(attrib(data.frame(CODE = "WXYZ"), like = first))
    expect_identical(as.vector(upper$CODE), "WX")
    expect_identical(attr(upper$CODE, "sas2r_length"), c(code = 2L))
    # A length that no longer describes the column it sits on is not passed on.
    stale <- first; stale$code[] <- "ABCDEF"; attr(stale$code, "sas2r_length") <- c(code = 2L)
    expect_identical(as.vector(attrib(data.frame(code = "WXYZ"), like = stale)$code), "WXYZ")
    copied <- data.frame(other = first$code)
    expect_identical(as.vector(attrib(data.frame(other = "WXYZ"), like = copied)$other), "WXYZ")
    # A column that is no longer character has no length to take.
    typed <- attrib(data.frame(code = 12), like = first)$code
    expect_identical(as.vector(typed), 12)
    expect_null(attr(typed, "sas2r_length"))
    expect_identical(attrib(first, like = first), first)
    expect_error(attrib(step, like = "first"), "like")
  }
})

test_that("sas_attrib gives a variable first assigned another variable that variable's length", {
  for (attrib in runtime_copies("sas_attrib")) {
    first <- attrib(data.frame(id = c(1, 2), code = c("A", "A"), wide = c("WXYZ", "WXYZ")),
      lengths = c(code = "$2", wide = "$4"))
    # `key = code;` copies the column in R, and the length stays recorded
    # under the name it was declared for, where it does not count.
    step <- first
    step$key <- step$code
    expect_identical(attr(step$key, "sas2r_length"), c(code = 2L))
    out <- attrib(step, copied = c(key = "code"), like = first)
    expect_identical(attr(out$key, "sas2r_length"), c(key = 2L))
    expect_identical(as.vector(out$key), c("A", "A"))
    expect_identical(out[names(first)], first)
    for (read in runtime_copies("sas_set")) {
      expect_identical(as.vector(suppressMessages(read(out["key"], data.frame(key = "LONGER")))$key), c("A", "A", "LO"))
      expect_identical(as.vector(read(step["key"], data.frame(key = "LONGER"))$key), c("A", "A", "LONGER"))
    }
    # A later assignment builds a column with no record: the pair gives the
    # length again, and the value is cut and counted under the new variable.
    step$key <- c("A", "LONG")
    expect_message(out <- attrib(step, copied = c(key = "code"), like = first),
      "assignment cut 1 of 2 values of key to its length of 2 bytes", class = "sas2r_character_truncation")
    expect_identical(as.vector(out$key), c("A", "LO"))
    expect_identical(attr(out$key, "sas2r_length"), c(key = 2L))
    # It is the caller's word: without the pair, or with no dataset read to
    # compare with, the answer follows what was said.
    expect_identical(as.vector(attrib(step, like = first)$key), c("A", "LONG"))
    expect_identical(as.vector(suppressMessages(attrib(step, copied = c(key = "code")))$key), c("A", "LO"))
    upper <- step
    names(upper)[names(upper) == "key"] <- "KEY"
    out <- suppressMessages(attrib(upper, copied = c(Key = "CODE"), like = first))
    expect_identical(as.vector(out$KEY), c("A", "LO"))
    expect_identical(attr(out$KEY, "sas2r_length"), c(key = 2L))
    # A variable the dataset read has keeps its own length, and so does one
    # declared in the same call or still carrying a length under its name.
    step$wide <- c("A", "ABCDEF")
    out <- suppressMessages(attrib(step, copied = c(wide = "code"), like = first))
    expect_identical(as.vector(out$wide), c("A", "ABCD"))
    expect_identical(attr(out$wide, "sas2r_length"), c(wide = 4L))
    out <- suppressMessages(attrib(step, lengths = c(key = "$3"), copied = c(key = "code"), like = first))
    expect_identical(as.vector(out$key), c("A", "LON"))
    expect_identical(attr(out$key, "sas2r_length"), c(key = 3L))
    own <- attrib(step, lengths = c(key = "$5"))
    expect_identical(attr(own$key, "sas2r_length"), c(key = 5L))
    expect_identical(suppressMessages(attrib(own, copied = c(key = "code"), like = first))$key, own$key)
    # A dataset with no rows passes the length on all the same.
    none <- attrib(data.frame(id = numeric(), code = character()), lengths = c(code = "$2"))
    made <- none
    made$key <- made$code
    expect_identical(attr(attrib(made, copied = c(key = "code"), like = none)$key, "sas2r_length"), c(key = 2L))
    # No length is read from values: a variable of unknown length gives none.
    plain <- data.frame(code = c("A", "A"), key = c("A", "LONG"))
    expect_identical(attrib(plain, copied = c(key = "code")), plain)
    outgrown <- step
    outgrown$code[] <- "ABCDEF"
    attr(outgrown$code, "sas2r_length") <- c(code = 2L)
    expect_identical(as.vector(attrib(outgrown, copied = c(key = "code"))$key), c("A", "LONG"))
    # Nothing to do for a number, a variable named for itself or an absent one.
    expect_identical(as.vector(attrib(step, copied = c(key = "id"))$key), c("A", "LONG"))
    expect_identical(attrib(first, copied = c(id = "code")), first)
    expect_identical(attrib(first, copied = c(code = "CODE")), first)
    expect_identical(attrib(first, copied = c(absent = "code")), first)
    expect_identical(attrib(first, copied = c(code = "absent")), first)
    expect_error(attrib(first, copied = "code"), "copied")
    expect_error(attrib(first, copied = c(key = "not a name")), "copied")
    expect_error(attrib(first, copied = c(key = "code", KEY = "wide")), "named twice")
  }
})

test_that("sas_attrib gives a variable the step makes no label from another column", {
  for (attrib in runtime_copies("sas_attrib")) {
    first <- attrib(data.frame(id = c(1, 2), code = c("A", "B"), n = c(1, 2), plain = c("p", "q")),
      lengths = c(code = "$2"), labels = c(code = "Code", n = "Count"))
    # R gives a computed column what the column it came from carries.
    step <- first
    step$key <- step$code
    step$m <- step$n + 1
    expect_identical(attr(step$key, "label"), "Code")
    expect_identical(attr(step$m, "label"), "Count")
    out <- attrib(step, assigned = c("key", "M"), like = first)
    expect_null(attributes(out$key))
    expect_identical(out$m, c(2, 3))
    expect_identical(out[names(first)], first)
    # A LABEL for the new variable is given in the same call. A variable that
    # is not named is left as it is.
    out <- attrib(step, labels = c(m = "More"), assigned = "m", like = first)
    expect_identical(attr(out$m, "label"), "More")
    expect_identical(attr(out$key, "label"), "Code")
    expect_null(attr(attrib(step, labels = c(m = " "), assigned = "m", like = first)$m, "label"))
    # With the pair, the length is recorded as the new variable's own.
    out <- attrib(step, copied = c(key = "code"), assigned = "key", like = first)
    expect_identical(attributes(out$key), list(sas2r_length = c(key = 2L)))
    # Only the variables named are compared with the dataset read.
    step$code <- c("A", "LONG")
    step$n <- c(5, 6)
    out <- attrib(step, assigned = "N", like = first)
    expect_identical(attr(out$n, "label"), "Count")
    expect_identical(out$code, step$code)
    out <- suppressMessages(attrib(step, assigned = "code", like = first))
    expect_identical(as.vector(out$code), c("A", "LO"))
    expect_identical(attr(out$code, "label"), "Code")
    expect_identical(out$n, step$n)
    # A variable the dataset has without a label or a length takes neither
    # from the column assigned to it, named or not.
    step$plain <- first$code
    expect_identical(attr(step$plain, "sas2r_length"), c(code = 2L))
    expect_null(attributes(attrib(step, assigned = "plain", like = first)$plain))
    expect_null(attributes(suppressMessages(attrib(step, like = first))$plain))
    expect_identical(attrib(first, assigned = "absent", like = first), first)
    # Without the dataset read there is no telling a new variable from an old.
    expect_error(attrib(step, assigned = "m"), "needs like")
    expect_error(attrib(step, assigned = c("m", "M"), like = first), "named twice")
    expect_error(attrib(step, assigned = c(1, 2), like = first), "assigned")
    expect_error(attrib(step, assigned = "not a name", like = first), "assigned")
  }
})

test_that("sas_set takes the label and format of each variable in input order", {
  for (set in runtime_copies("sas_set")) {
    later <- data.frame(x = haven::labelled(7, label = "SECOND"))
    attr(later$x, "format.sas") <- "BEST8"
    shell <- sas_attrib(data.frame(), lengths = c(x = "8"), labels = c(x = "FIRST"))
    out <- set(shell, later)
    expect_identical(attr(out$x, "label"), "FIRST")
    expect_identical(attr(out$x, "format.sas"), "BEST8")
    expect_identical(as.vector(unclass(out$x)), 7)
    filled <- data.frame(x = 1); attr(filled$x, "label") <- "FIRST"
    out <- set(filled, later)
    expect_identical(attr(out$x, "label"), "FIRST")
    expect_s3_class(out$x, "haven_labelled")
    # Without a label on the first dataset, the next one that has one gives it.
    expect_identical(attr(set(data.frame(x = 1), later)$x, "label"), "SECOND")
  }
})

test_that("a value cut to a declared length is recorded as counts, never as values", {
  in_each_runtime(function() {
    .sas2r_registry <- list()
    .sas2r_log_notes <- list()
    recorded <- function() {
      notes <- Filter(function(n) identical(n$note, "character_truncation"), .sas2r_log_notes)
      .sas2r_log_notes <<- list()
      notes
    }
    shell <- sas_attrib(data.frame(), lengths = c(id = "$4", code = "$2"))
    expect_length(recorded(), 0L)
    # Values that fit, missing values and trailing blanks lose nothing.
    quiet <- data.frame(id = c("S1", "S2", "S3", "S4"), code = c("AB", NA, "", "A   "))
    expect_silent(sas_set(shell, quiet))
    expect_silent(sas_merge(shell, quiet, by = "id"))
    expect_silent(sas_attrib(quiet, lengths = c(code = "$2")))
    expect_length(recorded(), 0L)
    # SET: two of three values lose characters.
    data <- data.frame(id = c("S1", "S2", "S3"), code = c("ABCD", "XY", "EFGHIJ"))
    expect_message(sas_set(shell, data), class = "sas2r_character_truncation")
    expect_identical(recorded(), list(list(note = "character_truncation", operation = "SET",
      variable = "code", width = 2L, longest = 6L, cut = 2L, values = 3L, multibyte = 0L, declared = NA_integer_,
      times = 1L)))
    # MERGE, and the same statement met twice is one record.
    for (i in 1:2) expect_message(sas_merge(shell, data, by = "id"), class = "sas2r_character_truncation")
    expect_identical(recorded(), list(list(note = "character_truncation", operation = "MERGE",
      variable = "code", width = 2L, longest = 6L, cut = 4L, values = 6L, multibyte = 0L, declared = NA_integer_,
      times = 2L)))
    # An assignment: a declared length, or the length of the dataset read.
    expect_message(sas_attrib(data, lengths = c(code = "$2")), class = "sas2r_character_truncation")
    expect_identical(recorded()[[1L]][c("operation", "variable", "cut", "values")],
      list(operation = "assignment", variable = "code", cut = 2L, values = 3L))
    first <- sas_attrib(data.frame(code = c("A", "A")), lengths = c(code = "$2"))
    expect_message(sas_attrib(data.frame(code = c("A", "BCD")), like = first), class = "sas2r_character_truncation")
    expect_identical(recorded(), list(list(note = "character_truncation", operation = "assignment",
      variable = "code", width = 2L, longest = 3L, cut = 1L, values = 2L, multibyte = 0L, declared = NA_integer_,
      times = 1L)))
    # A later dataset's longer declaration is recorded by MERGE as by SET.
    wide <- sas_attrib(data.frame(id = c("S1", "S2"), code = c("ABCD", "EF")), lengths = c(code = "$8"))
    narrow <- sas_attrib(data.frame(id = c("S1", "S2"), code = c("A", "A")), lengths = c(code = "$2"))
    expect_message(sas_merge(narrow, wide, by = "id"), class = "sas2r_character_truncation")
    expect_identical(recorded()[[1L]][c("operation", "cut", "values", "declared")],
      list(operation = "MERGE", cut = 1L, values = 2L, declared = 8L))
    # A branch no row took assigned nothing, so nothing was cut.
    expect_silent(sas_attrib(data.frame(code = sas_if_else(c(FALSE, FALSE), "BCD", first$code)), like = first))
    expect_length(recorded(), 0L)
    # Bytes, not characters: the accented letter fills the two bytes.
    expect_message(out <- sas_set(shell, data.frame(code = c("\u00e9AB", "\u00e9"))), class = "sas2r_character_truncation")
    expect_identical(as.vector(out$code), c("\u00e9", "\u00e9"))
    expect_identical(recorded()[[1L]][c("cut", "values", "longest", "multibyte")],
      list(cut = 1L, values = 2L, longest = 4L, multibyte = 1L))
    # A later dataset that declares a longer length, as SAS warns of, whether
    # or not a value is lost; a shorter or equal one is nothing to report.
    longer <- sas_attrib(data.frame(code = "AB"), lengths = c(code = "$8"))
    expect_silent(sas_set(shell, longer))
    expect_identical(recorded(), list(list(note = "character_truncation", operation = "SET",
      variable = "code", width = 2L, longest = 2L, cut = 0L, values = 1L, multibyte = 0L, declared = 8L,
      times = 1L)))
    expect_silent(sas_set(sas_attrib(data.frame(code = "AB"), lengths = c(code = "$8")), shell))
    # One SET statement is one count, however its values are spread over the
    # datasets it reads, and each value lands where its dataset put it.
    codes <- sas_attrib(data.frame(), lengths = c(code = "$2"))
    fits <- data.frame(code = rep("AB", 99))
    long <- data.frame(code = "ABCD")
    expect_message(split <- sas_set(codes, fits, long), "SET cut 1 of 100 values of code",
                   class = "sas2r_character_truncation")
    expect_message(single <- sas_set(codes, rbind(fits, long)), "SET cut 1 of 100 values of code",
                   class = "sas2r_character_truncation")
    expect_identical(split, single)
    expect_identical(recorded()[[1L]][c("cut", "values", "times")], list(cut = 2L, values = 200L, times = 2L))
    mixed <- suppressMessages(sas_set(codes, data.frame(code = c("ONE", NA)), data.frame(other = 1),
      data.frame(code = factor("TWO")), data.frame(code = c("T", "THREE", "TH"))))
    expect_identical(as.vector(mixed$code), c("ON", NA, NA, "TW", "T", "TH", "TH"))
    expect_identical(recorded()[[1L]][c("cut", "values", "longest", "times")],
      list(cut = 3L, values = 5L, longest = 5L, times = 1L))
    expect_silent(sas_attrib(longer, lengths = c(code = "$2")))
    expect_length(recorded(), 0L)
  })
  # Outside a run there is no registry: the value is cut and the message given.
  expect_message(out <- sas_attrib(data.frame(code = "ABCD"), lengths = c(code = "$2")),
    "1 of 1 value of code", class = "sas2r_character_truncation")
  expect_identical(as.vector(out$code), "AB")
})
