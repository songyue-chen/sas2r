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
    expect_identical(empty$flag, character(0))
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
    expect_identical(empty$flag, character(0))
    expect_identical(empty$n, numeric(0))
    # The class a frame read by lib_read() carries is kept.
    read <- structure(adsl, class = c("sas2r_dataset", "data.frame"))
    expect_s3_class(attrib(read, lengths = c(arm = "$2")), "sas2r_dataset")
    tbl <- attrib(tibble::as_tibble(adsl), lengths = c(arm = "$2", new = "$1"))
    expect_s3_class(tbl, "tbl_df")
    expect_identical(tbl$arm, c("Pl", "Ac", " "))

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
