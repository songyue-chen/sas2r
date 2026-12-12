test_that("select-from-where-group-order translates and executes", {
  skip_if_not_installed("dplyr")
  em <- emit_sql_create(
    "create table s as select trt, count(*) as n, avg(aval) as m from work.adsl where saffl = 'Y' group by trt order by trt", 1L)
  expect_no_error(parse(text = em$code))
  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(
    work = list(path = withr::local_tempdir(), engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) tibble::tibble(
    trt = c("A", "A", "B"), saffl = c("Y", "Y", "Y"), aval = c(1, 3, 5))
  eval(parse(text = em$code), envir = e)
  s <- get("s", envir = e)
  expect_identical(s$n, c(2L, 1L))
  expect_identical(s$m, c(2, 5))
})

test_that("plain column select without grouping", {
  em <- emit_sql_create("create table t as select a, b from work.x", 1L)
  expect_match(em$code, "dplyr::select\\(a, b\\)")
})

test_that("select star without column list emits no dplyr::select", {
  em <- emit_sql_create("create table t as select * from work.x", 1L)
  expect_false(grepl("dplyr::select", em$code))
  expect_match(em$code, 't <- lib_read\\("work", "x"\\)')
})

test_that("aggregates map correctly (count, sum, avg, min, max)", {
  em <- emit_sql_create(
    "create table res as select sum(val) as sm, avg(val) as av, min(val) as mn, max(val) as mx, count(*) as n from work.dt", 1L)
  expect_match(em$code, "sm = if \\(all\\(is.na\\(val\\)\\)\\) NA_real_ else sum\\(val, na.rm = TRUE\\)")
  expect_match(em$code, "av = if \\(all\\(is.na\\(val\\)\\)\\) NA_real_ else mean\\(val, na.rm = TRUE\\)")
  expect_match(em$code, "mn = if \\(all\\(is.na\\(val\\)\\)\\) NA_real_ else min\\(val, na.rm = TRUE\\)")
  expect_match(em$code, "mx = if \\(all\\(is.na\\(val\\)\\)\\) NA_real_ else max\\(val, na.rm = TRUE\\)")
  expect_match(em$code, "n = dplyr::n\\(\\)")

  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(
    work = list(path = withr::local_tempdir(), engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) tibble::tibble(val = c(10, 20, NA, 30))
  eval(parse(text = em$code), envir = e)
  res <- get("res", envir = e)
  expect_identical(res$sm, 60)
  expect_identical(res$av, 20)
  expect_identical(res$mn, 10)
  expect_identical(res$mx, 30)
  expect_identical(res$n, 4L)
})

test_that("joins and subqueries are rejected as not-T1", {
  em <- emit_sql_create(
    "create table t as select * from a left join b on a.k = b.k", 1L)
  expect_true(is.na(em$code))
  expect_identical(em$flags, "sql_not_t1")

  em2 <- emit_sql_create(
    "create table t as select * from (select * from x)", 1L)
  expect_identical(em2$flags, "sql_not_t1")

  em3 <- emit_sql_create(
    "create table t as select calculated x from y", 1L)
  expect_identical(em3$flags, "sql_not_t1")

  em4 <- emit_sql_create(
    "create table t as select a into :var from y", 1L)
  expect_identical(em4$flags, "sql_not_t1")

  em5 <- emit_sql_create(
    "create table t as select a from y(where=(a=1))", 1L)
  expect_identical(em5$flags, "sql_not_t1")

  # F7 / R2-7: distinct, having, desc, non-agg as alias, mixed agg+detail, unaliased expressions
  expect_identical(emit_sql_create("create table t as select distinct a from y", 1L)$flags, "sql_not_t1")
  expect_identical(emit_sql_create("create table t as select a, count(*) as n from y group by a having count(*) > 1", 1L)$flags, "sql_not_t1")
  expect_identical(emit_sql_create("create table t as select a from y order by a desc", 1L)$flags, "sql_not_t1")
  expect_identical(emit_sql_create("create table t as select a as new_a from y", 1L)$flags, "sql_not_t1")
  expect_identical(emit_sql_create("create table t as select trt, sex, count(*) as n from y group by trt", 1L)$flags, "sql_not_t1")
  expect_identical(emit_sql_create("create table t as select sum(a+b) from y", 1L)$flags, "sql_not_t1")
})

test_that("multiline SQL and case insensitivity", {
  sql <- "
    CREATE TABLE work.out AS
    SELECT trt, COUNT(*) AS n
    FROM adam.adsl
    WHERE age >= 18
    GROUP BY trt
    ORDER BY trt;
  "
  em <- emit_sql_create(sql, 42L)
  expect_false(is.na(em$code))
  expect_identical(em$stmt_map, 42L)
  expect_match(em$code, 'out <- lib_read\\("adam", "adsl"\\)')
  expect_match(em$code, "dplyr::filter")
  expect_match(em$code, "dplyr::group_by\\(trt\\)")
  expect_match(em$code, 'dplyr::summarise\\(n = dplyr::n\\(\\), .groups = "drop"\\)')
  expect_match(em$code, 'sas_sort(by = c("trt"))', fixed = TRUE)
})

test_that("aggregates over an all-missing column yield NA without warnings", {
  em <- emit_sql_create(
    "create table res as select sum(val) as sm, avg(val) as av, min(val) as mn, max(val) as mx from work.dt", 1L)
  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(
    work = list(path = withr::local_tempdir(), engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) tibble::tibble(val = c(NA_real_, NA_real_))
  expect_no_warning(eval(parse(text = em$code), envir = e))
  res <- get("res", envir = e)
  expect_identical(res$sm, NA_real_)
  expect_identical(res$av, NA_real_)
  expect_identical(res$mn, NA_real_)
  expect_identical(res$mx, NA_real_)
})

test_that("created SQL tables persist to the target library, not just a local variable", {
  em <- emit_sql_create("create table adam.res as select a, b from work.x", 1L)
  expect_match(em$code, 'lib_write\\(res, "adam", "res"\\)')

  # Behavioral: the dataset must actually reach the library directory.
  lib_dir <- withr::local_tempdir()
  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(
    adam = list(read_path = lib_dir, write_path = lib_dir, engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) tibble::tibble(a = 1:2, b = 3:4)
  eval(parse(text = em$code), envir = e)
  expect_true(file.exists(file.path(lib_dir, "res.rds")))

  # An unqualified target defaults to the work library.
  em2 <- emit_sql_create("create table t as select a from work.x", 1L)
  expect_match(em2$code, 'lib_write\\(t, "work", "t"\\)')
})

run_sql_emission <- function(sql, input, name) {
  em <- emit_sql_create(sql, 1L)
  e <- new.env(parent = globalenv())
  sys.source(system.file("templates", "sas2r-helpers.R", package = "sas2r"), e)
  e$.sas2r_registry <- list(work = list(path = withr::local_tempdir(), engine = "rds", write = "rds"))
  e$lib_read <- function(libref, member) input
  eval(parse(text = em$code), envir = e)
  get(name, envir = e)
}

test_that("an alias named like an input column does not feed the later aggregates", {
  skip_if_not_installed("dplyr")
  # SQL computes every aggregate from the input column, whatever the aliases.
  s <- run_sql_emission(
    "create table s as select trt, avg(x) as x, max(x) as hi, sum(x) as total from work.src group by trt",
    tibble::tibble(trt = c("A", "A", "B"), x = c(1, 2, 6)), "s")
  expect_identical(s$x, c(1.5, 6))
  expect_identical(s$hi, c(2, 6))
  expect_identical(s$total, c(3, 6))
  expect_identical(names(s), c("trt", "x", "hi", "total"))
})

test_that("aliases that swap two input columns are each computed from the input", {
  skip_if_not_installed("dplyr")
  s <- run_sql_emission("create table s as select sum(a) as b, sum(b) as a from work.src",
    tibble::tibble(a = c(1, 2), b = c(10, 20)), "s")
  expect_identical(s$b, 3)
  expect_identical(s$a, 30)
  expect_identical(names(s), c("b", "a"))
})

test_that("an alias named like the grouping column is computed from the input and takes its place", {
  skip_if_not_installed("dplyr")
  input <- tibble::tibble(trt = c(1, 1, 2), x = c(10, 20, 30))
  # The grouping column is not selected: the table holds the two aggregates.
  same <- run_sql_emission(
    "create table s as select max(trt) as trt, max(trt) as original from work.src group by trt",
    input, "s")
  expect_identical(names(same), c("trt", "original"))
  expect_identical(same$trt, c(1, 2))
  expect_identical(same$original, c(1, 2))

  # The second aggregate reads the grouping column, not the first result.
  other <- run_sql_emission(
    "create table s as select avg(x) as trt, max(trt) as original from work.src group by trt",
    input, "s")
  expect_identical(names(other), c("trt", "original"))
  expect_identical(other$trt, c(15, 30))
  expect_identical(other$original, c(1, 2))

  # Also when no later aggregate reads the name, and when the alias comes last.
  alone <- run_sql_emission("create table s as select avg(x) as trt from work.src group by trt",
                            input, "s")
  expect_identical(names(alone), "trt")
  expect_identical(alone$trt, c(15, 30))
  last <- run_sql_emission(
    "create table s as select count(*) as n, avg(x) as trt from work.src group by trt", input, "s")
  expect_identical(names(last), c("n", "trt"))
  expect_identical(last$n, c(2L, 1L))
  expect_identical(last$trt, c(15, 30))

  # A second grouping column that is selected stays, in the order selected.
  two <- run_sql_emission(
    "create table s as select site, sum(x) as trt from work.src group by site, trt",
    tibble::tibble(site = c("a", "a", "b"), trt = c(1, 1, 2), x = c(10, 20, 30)), "s")
  expect_identical(names(two), c("site", "trt"))
  expect_identical(two$trt, c(30, 30))
})

test_that("a query that uses one name for the grouping column and an aggregate is left to the translator", {
  # The table would hold two columns of one name.
  both <- emit_sql_create(
    "create table s as select trt, avg(x) as trt from work.src group by trt", 1L)
  expect_true(is.na(both$code))
  expect_identical(both$flags, "sql_not_t1")
  # ORDER BY could mean the grouping column or the aggregate.
  ordered <- emit_sql_create(
    "create table s as select avg(x) as trt from work.src group by trt order by trt", 1L)
  expect_true(is.na(ordered$code))
  expect_identical(ordered$flags, "sql_not_t1")
})

test_that("an alias no later aggregate reads needs no extra step", {
  em <- emit_sql_create("create table s as select trt, count(*) as n, sum(x) as x from work.src group by trt", 1L)
  expect_false(grepl("dplyr::rename", em$code, fixed = TRUE))
})

test_that("a grouped query writes only the selected columns, in the order selected", {
  skip_if_not_installed("dplyr")
  input <- tibble::tibble(trt = c("B", "A", "A"), x = c(6, 1, 2))
  # The grouping column is not in the SELECT list, so it is not in the table.
  only_n <- run_sql_emission("create table s as select count(*) as n from work.src group by trt", input, "s")
  expect_identical(names(only_n), "n")
  expect_identical(sort(only_n$n), c(1L, 2L))

  # The SELECT list sets the column order.
  reordered <- run_sql_emission(
    "create table s as select sum(x) as total, trt from work.src group by trt", input, "s")
  expect_identical(names(reordered), c("total", "trt"))

  # ORDER BY may name a grouping column the SELECT list leaves out.
  sorted <- run_sql_emission(
    "create table s as select count(*) as n from work.src group by trt order by trt", input, "s")
  expect_identical(names(sorted), "n")
  expect_identical(sorted$n, c(2L, 1L))
})

test_that("a grouped query that selects its grouping columns first needs no extra step", {
  em <- emit_sql_create(
    "create table s as select trt, count(*) as n from work.src group by trt order by trt", 1L)
  expect_false(grepl("dplyr::select", em$code, fixed = TRUE))
})

test_that("ORDER BY may name a column a plain SELECT leaves out", {
  skip_if_not_installed("dplyr")
  s <- run_sql_emission("create table s as select a from work.src order by b",
    tibble::tibble(a = c(1, 2, 3), b = c(30, 10, 20)), "s")
  expect_identical(names(s), "a")
  expect_identical(s$a, c(2, 3, 1))
})

test_that("a WHERE list with missing values selects those missing values only", {
  skip_if_not_installed("dplyr")
  special <- tibble::tibble(
    key = c(NA_real_, haven::tagged_na("a"), haven::tagged_na("b"), 1), obs = 1:4)
  listed <- run_sql_emission(
    "create table s as select obs from work.src where key in (., .B)", special, "s")
  expect_identical(listed$obs, c(1L, 3L))
  others <- run_sql_emission(
    "create table s as select obs from work.src where key not in (., 1)", special, "s")
  expect_identical(others$obs, 2:3)
})
