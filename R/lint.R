#' Default names of sas2r runtime helper functions
#'
#' The complete set of names `inst/templates/sas2r-helpers.R` defines, and so
#' the complete set of names that may appear as a function call in a staged
#' bundle without [lint_r_code()] reporting an unknown function.
#'
#' It is deliberately the whole template surface rather than only the helpers a
#' generated unit calls. `sas2r_lib_entry()`, `sas2r_lib_member_path()`, and
#' `sas2r_libref_stop()` are called by the other helpers and not by emitted
#' unit code today; they still belong here, because the lint allowlist governs
#' every line of R in the bundle -- including a unit an agent authored or a
#' reviewer hand-edited, which may legitimately call them, and including the
#' helpers file itself. A list that tracked only what today's emitters happen
#' to call would turn every future template helper into a lint error the first
#' time anything used it.
#'
#' `tests/testthat/test-lint.R` pins the two as set-equal in both directions
#' for that reason: a name here that the template does not define is an
#' allowlist that permits a call nothing can satisfy, and a name the template
#' defines that is missing here is a call the linter will reject.
#'
#' @noRd
SAS2R_HELPER_NAMES <- c("%+%", "%notin%", "sas_sum", "sas_mean", "sas_round",
                        "sas_compress", "sas_substr", "sas_min", "sas_max",
                        "sas_length", "sas_put", "sas_sort", "sas_merge",
                        "sas_if_else", "sas_true", "sas_missing", "sas2r_fold_names",
                        "apply_format", "lib_read", "lib_write", "lib_delete", "lib_exists", "lib_members", "chr_cmp",
                        "sas2r_source_include", "sas2r_libname_assign",
                        "sas2r_libname_clear", "sas2r_lib_entry",
                        "sas2r_lib_member_path", "sas2r_lib_member_file", "sas2r_libref_stop",
                        "$.sas2r_dataset", "[[.sas2r_dataset", "$<-.sas2r_dataset", "[[<-.sas2r_dataset", "split_ds",
                        "sas_display", "sas2r_registry_env",
                        "sas2r_resolve_registry", "sas2r_assignment_path",
                        "sas_output_path", "sas2r_tlf_relative_path", "sas_print_table",
                        "sas_uninitialized", "sas_set", "sas_attrib")


SAS2R_PROTECTED_HELPERS <- c("lib_write", "lib_read", "sas2r_lib_member_file",
  "sas2r_registry_env", "sas2r_lib_member_path", "sas2r_source_include",
  "sas2r_libname_assign", "sas2r_assignment_path", "lib_delete",
  "sas_output_path", "sas2r_tlf_relative_path")

BANNED_FUNCTIONS <- c("system", "system2", "shell", "download.file", "url",
                      "unlink", "file.remove", "Sys.setenv", "source",
                      "eval", "parse", "library", "require", "quit", "q")

DATA_MASK_PRONOUN_GUIDANCE <- paste(
  "Use bare .data[[col]] or .env$var inside a data-masking verb and df[[col]] outside it.",
  "The index in .data[[col]] is evaluated in the calling environment.",
  "Use col directly, without .env or .data in the index.")

uses_mask_pronoun <- function(x) {
  if (is.name(x)) return(as.character(x) %in% c(".data", ".env"))
  if (!is.call(x)) return(FALSE)
  op <- if (is.name(x[[1L]])) as.character(x[[1L]]) else ""
  # Field and slot names, quoted symbols and namespace members are literal.
  if (op %in% c("$", "@")) return(length(x) >= 2L && uses_mask_pronoun(x[[2L]]))
  if (op %in% c("quote", "::", ":::")) return(FALSE)
  any(vapply(as.list(x), uses_mask_pronoun, logical(1)))
}

find_isna_vars <- function(e) {
  vars <- character()
  if (!is.call(e)) return(vars)
  fn <- as.character(e[[1]])[1]
  if (fn == "(") {
    return(find_isna_vars(e[[2]]))
  }
  if (fn == "is.na" && length(e) >= 2L && is.name(e[[2]])) {
    return(as.character(e[[2]]))
  }
  if (fn == "!" && length(e) >= 2L) {
    return(find_isna_vars(e[[2]]))
  }
  if (fn %in% c("&", "|")) {
    for (i in seq_along(e)[-1]) vars <- c(vars, find_isna_vars(e[[i]]))
  }
  unique(vars)
}

#' Lint emitted or generated R code
#'
#' Scans R code for parse failures, banned functions, disallowed namespaces,
#' unknown functions, and unwrapped comparisons (missingness audits).
#'
#' @param code Character string or vector of R code.
#' @param allowlist Character vector of permitted package namespace names.
#' @param helpers Character vector of permitted helper function names.
#' @return A tibble with columns `level` ("error", "warn", or "info"),
#'   `kind`, and `detail`.
#' @noRd
# The bundle helpers accept exactly one call form each -- lib_read("lib",
# "member") and lib_write(df, "lib", "member"), the latter with an optional
# formats = c(column = "format.") -- and fail loudly otherwise.
# Flagging the other forms statically turns a wrong call into repair feedback
# in the immediate loop, before a smoke run spends a subprocess on it. Only
# literal arguments can be judged; symbolic calls pass through to the runtime.
lib_call_misuse <- function(e, fname) {
  tryCatch({
    args <- as.list(e)[-1]
    nms <- names(args)
    if (is.null(nms)) nms <- rep("", length(args))
    canonical <- if (identical(fname, "lib_read")) {
      'lib_read("lib", "member")'
    } else {
      'lib_write(df, "lib", "member")'
    }
    is_str <- function(a) is.character(a) && length(a) == 1L
    if (any(nms %in% c("dataset", "table"))) {
      return(sprintf("%s(): dataset=/table= aliases are not accepted; use %s",
                     fname, canonical))
    }
    positional <- args[!nzchar(nms)]
    if (identical(fname, "lib_write") && length(positional) >= 1L && is_str(positional[[1L]])) {
      return(sprintf("%s() takes the data frame first; use %s", fname, canonical))
    }
    # Only the libref position can carry the combined form; a member literal
    # is validated (and path traversal refused) by the helper at runtime.
    libref_arg <- if ("libref" %in% nms) {
      args[["libref"]]
    } else {
      idx <- if (identical(fname, "lib_read")) 1L else 2L
      if (length(positional) >= idx) positional[[idx]]
    }
    if (!is.null(libref_arg) && is_str(libref_arg) && grepl(".", libref_arg, fixed = TRUE)) {
      return(sprintf('%s() does not accept combined "lib.member" references; use %s',
                     fname, canonical))
    }
    need <- if (identical(fname, "lib_read")) 2L else 3L
    if (length(args[nms != "formats"]) < need) {
      return(sprintf("%s() needs both a libref and a member; use %s", fname, canonical))
    }
    # lib_write() takes the SAS formats of the dataset's variables as one named
    # argument. It has to be written out, so that what a program declares can
    # be read from its code and never depends on anything read at run time.
    if (identical(fname, "lib_write")) {
      written <- 'formats = c(column = "date9.")'
      if (length(positional) > 3L) {
        return(sprintf("lib_write() takes formats by name; use %s with %s", canonical, written))
      }
      if ("formats" %in% nms && !is.null(args[["formats"]])) {
        declared <- declared_write_formats(paste(deparse(e), collapse = "\n"))
        declared <- if (length(declared)) declared[[1L]]
        if (is.null(declared$formats)) {
          actual <- substr(paste(deparse(args[["formats"]]), collapse = " "), 1L, 100L)
          return(sprintf(paste0("lib_write(): invalid formats = %s. ",
            "In %s, write formats out with a name and a string for each column. ",
            "Use an inline named character vector such as %s. Variables, list(), empty or unnamed vectors ",
            "and computed values fail this check. Omit formats or use formats = NULL when SAS declares none."),
            actual, canonical, written))
        }
      }
    }
    NULL
  }, error = function(err) NULL)
}

# One package-list policy for prompts, facts, reconciliation and lint. An
# explicit list replaces the default; accept YAML lists and comma-separated text.
normalize_package_allowlist <- function(allowlist = NULL) {
  if (is.null(allowlist)) return(c("base", "dplyr", "tidyr", "ggplot2", "stringr", "forcats", "purrr",
    "lubridate", "tibble", "haven", "stats", "utils", "graphics", "grDevices", "grid"))
  packages <- trimws(unlist(strsplit(as.character(unlist(allowlist)), ",", fixed = TRUE)))
  unique(nonempty(packages))
}

# Inspect literal base-regex patterns only; do not evaluate model expressions
# or infer intent. Dynamic patterns/engine settings remain for source review.
regex_bracket_escape_notice <- function(call, name) {
  if (!name %in% c("grep", "grepl", "regexpr", "gregexpr", "regexec", "gregexec", "sub", "gsub")) return(FALSE)
  args <- tryCatch(match.call(get(name, envir = baseenv()), call), error = function(e) NULL)
  if (is.null(args) || (!is.null(args$perl) && !isFALSE(args$perl)) ||
      (!is.null(args$fixed) && !isFALSE(args$fixed))) return(FALSE)
  pattern <- args$pattern
  if (!is_scalar_character(pattern, TRUE)) return(FALSE)
  classes <- regmatches(pattern, gregexpr("\\[[^]]*\\]", pattern, perl = TRUE))[[1L]]
  any(grepl("\\\\[A-Za-z]", classes, perl = TRUE))
}

# The R of a startup unit (autoexec.sas or a configured startup file) is the
# record of that source and is never run: autoexec.R performs its LIBNAME
# statements and loads the compiled formats. A rule that protects the running
# session from what a statement does has nothing to protect there, and an
# error would block the run over code with no effect.
lint_for_component <- function(lint, project, component_id) {
  nodes <- project$graph$nodes
  inert <- !is.null(nodes) && length(component_id) == 1L &&
    any(nodes$component_id == component_id & nodes$type == "setup")
  if (inert && is.data.frame(lint)) lint <- lint[lint$kind != "format_catalog_replaced", , drop = FALSE]
  lint
}

lint_r_code <- function(code,
                        allowlist = NULL,
                        helpers = SAS2R_HELPER_NAMES) {
  allowlist <- normalize_package_allowlist(allowlist)
  out <- list()
  add <- function(level, kind, detail) {
    out[[length(out) + 1L]] <<- tibble::tibble(
      level = as.character(level),
      kind = as.character(kind),
      detail = as.character(detail)
    )
  }

  exprs <- tryCatch(parse(text = code), error = function(e) e)
  if (inherits(exprs, "error")) {
    add("error", "parse_failure", conditionMessage(exprs))
    return(do.call(rbind, out))
  }

  base_fns <- c(ls(baseenv()), "|>", helpers)
  helper_docs <- helper_documentation()

  walk <- function(e, parent_isna_vars = character()) {
    if (!is.call(e)) return(invisible())
    fn <- e[[1]]
    fname <- if (is.name(fn)) {
      as.character(fn)
    } else if (is.call(fn) && as.character(fn[[1]])[1] %in% c("::", ":::")) {
      paste0(as.character(fn[[2]]), "::", as.character(fn[[3]]))
    } else {
      ""
    }
    # In pkg::.data[[col]] the namespace operator is itself the call head.
    if (fname %in% c("::", ":::") && length(e) == 3L &&
        (is.name(e[[3L]]) || is_scalar_character(e[[3L]])) &&
        as.character(e[[3L]]) %in% c(".data", ".env")) {
      add("error", "qualified_data_mask_pronoun", paste(
        paste(deparse(e), collapse = " "), "cannot access a data mask.", DATA_MASK_PRONOUN_GUIDANCE))
      return(invisible())
    }
    if (fname == "[[" && length(e) >= 3L && identical(e[[2L]], quote(.data)) &&
        uses_mask_pronoun(e[[3L]])) {
      add("error", "nested_data_mask_pronoun", paste(
        paste(deparse(e), collapse = " "), "uses a pronoun outside the data mask.",
        DATA_MASK_PRONOUN_GUIDANCE))
    }
    plain <- sub("^.*::", "", fname)
    if ((!grepl("::", fname) || startsWith(fname, "base::")) && regex_bracket_escape_notice(e, plain))
      add("warn", "regex_bracket_escape", paste(paste(deparse(e), collapse = " "),
        ": in the default regex engine, backslash-letter escapes inside brackets can match literal letters.",
        "Check the source intent; use actual control characters, POSIX character classes or an appropriate explicit regex engine; advisory only."))
    if (plain %in% c("<", "<=", ">", ">=", "==", "!=")) {
      nested_comparison <- function(x) {
        while (is.call(x) && identical(x[[1L]], as.name("("))) x <- x[[2L]]
        is.call(x) && as.character(x[[1L]])[1L] %in% c("<", "<=", ">", ">=", "==", "!=")
      }
      if (any(vapply(as.list(e)[-1L], nested_comparison, logical(1))))
        add("warn", "nested_comparison", paste(paste(deparse(e), collapse = " "),
          ": check the source; an unparenthesized SAS comparison chain uses implied AND. Explicit source parentheses may justify this R expression."))
    }
    if (plain %in% c("<-", "=") && length(e) == 3L && is.name(e[[2L]]) &&
        as.character(e[[2L]]) %in% SAS2R_PROTECTED_HELPERS)
      add("error", "protected_runtime_helper", paste("Cannot redefine", as.character(e[[2L]])))
    # autoexec.R loads one catalog compiled from every PROC FORMAT of the
    # project. A new value under that name hides all of it from the code that
    # follows, and so does removing the name; adding to it (an element, or a
    # value built from the catalog) does not.
    catalog_lost <- FALSE
    if (plain %in% c("<-", "=", "<<-") && length(e) == 3L && identical(e[[2L]], as.name(".sas2r_formats"))) {
      catalog_lost <- !grepl(".sas2r_formats", paste(deparse(e[[3L]]), collapse = " "), fixed = TRUE)
    } else if (plain == "assign") {
      call <- tryCatch(match.call(base::assign, e), error = function(err) NULL)
      catalog_lost <- identical(call$x, ".sas2r_formats") &&
        !grepl(".sas2r_formats", paste(deparse(call$value), collapse = " "), fixed = TRUE)
    } else if (plain %in% c("rm", "remove")) {
      named <- names(e)[-1L] %||% rep("", length(e) - 1L)
      removed <- lapply(as.list(e)[-1L][named %in% c("", "list")], function(x)
        if (is.name(x)) as.character(x) else if (is.character(x)) x else
          if (is.call(x) && identical(x[[1L]], as.name("c"))) unlist(Filter(is.character, as.list(x)[-1L])))
      catalog_lost <- ".sas2r_formats" %in% unlist(removed)
    }
    if (catalog_lost)
      add("error", "format_catalog_replaced", paste(
        "Do not assign or remove .sas2r_formats: autoexec.R loads that catalog, compiled from every",
        "PROC FORMAT in the project, and the code that follows would no longer find it.",
        "Remove the statement and use sas_put(x, \"name.\") for a compiled format."))
    direct_io <- plain %in% c("readRDS", "readLines", "read.csv", "read.csv2",
      "read.table", "read.delim", "read.delim2", "scan", "load", "file",
      "file.exists", "list.files", "dir") || startsWith(fname, "haven::read_")
    memory_lines <- plain == "readLines" && length(e) >= 2L && is.call(e[[2L]]) &&
      identical(e[[2L]][[1L]], as.name("textConnection"))
    if (direct_io && !memory_lines) {
      add("warn", "direct_io", paste0(fname,
        ": possible registry-bypassing I/O; advisory only, not evidence of a translation defect"))
    }
    global_env <- function(x) identical(x, quote(.GlobalEnv)) ||
      identical(x, quote(globalenv())) || identical(x, quote(base::globalenv()))
    global_target <- plain %in% c("<-", "=") && length(e) == 3L &&
      is.call(e[[2L]]) && as.character(e[[2L]][[1L]])[1L] %in% c("$", "[[", "[") &&
      global_env(e[[2L]][[2L]])
    assign_call <- if (plain == "assign") tryCatch(match.call(base::assign, e), error = function(err) NULL)
    assign_global <- !is.null(assign_call$envir) && global_env(assign_call$envir)
    if (plain == "<<-" || global_target || assign_global) {
      add("warn", "nonlocal_assignment", paste0(paste(deparse(e), collapse = " "),
        ": changes an enclosing or global binding; check source scope (advisory only)"))
    }
    if (plain %in% BANNED_FUNCTIONS) {
      add("error", "banned_function", fname)
    }
    if (plain %in% SAS2R_HELPER_NAMES &&
        (!grepl("::", fname) || startsWith(fname, "sas2r::"))) {
      misuse <- if (plain %in% c("lib_read", "lib_write")) lib_call_misuse(e, plain)
      if (is.null(misuse)) misuse <- helper_call_misuse(e, plain, helper_docs)
      if (!is.null(misuse)) add("error", "helper_misuse", misuse)
    }
    if (grepl("::", fname)) {
      pkg <- sub("::.*$", "", fname)
      if (!pkg %in% allowlist) {
        add("warn", "disallowed_namespace", fname)
      }
    } else if (nzchar(fname) && !fname %in% base_fns &&
               !fname %in% c("<-", "=", "(", "{", "[", "[[", "$", "~")) {
      add("info", "unknown_function", fname)
    }
    cur_isna_vars <- parent_isna_vars
    head_name <- if (nzchar(fname)) plain else as.character(fn)[1]
    if (head_name %in% c("&", "|")) {
      cur_isna_vars <- unique(c(parent_isna_vars, unlist(lapply(e[-1], find_isna_vars))))
    }
    if (plain %in% c("<", ">", "<=", ">=")) {
      v1 <- if (is.name(e[[2]])) as.character(e[[2]])
      v2 <- if (length(e) > 2L && is.name(e[[3]])) as.character(e[[3]])
      vars <- c(v1, v2)
      txt <- paste(deparse(e), collapse = " ")
      if (length(vars) > 0L && !any(vars %in% cur_isna_vars)) {
        add("warn", "unwrapped_comparison", txt)
      }
    }
    for (i in seq_along(e)[-1]) {
      # Test the extracted element in place. Binding an empty argument -- the
      # blank in x[, 1] or df[1, ] -- to a variable makes any later use of that
      # variable raise "argument is missing, with no default", so the emptiness
      # check has to happen before the binding, not after it.
      element <- or_null(if (identical(e[[i]], quote(expr = ))) NULL else list(e[[i]]))
      if (!is.null(element)) {
        walk(element[[1L]], parent_isna_vars = cur_isna_vars)
      }
    }
  }

  for (ex in exprs) walk(ex)
  if (!length(out)) {
    tibble::tibble(level = character(), kind = character(), detail = character())
  } else {
    # Rows describe unique diagnostics, not occurrence counts or locations.
    unique(do.call(rbind, out))
  }
}

# A helper patch is executable model output. Only unchanged expressions from
# the package-produced runtime retain trusted low-level implementation details.
# Modified definitions are checked as a whole; a familiar name grants nothing.
lint_helper_patch <- function(content, allowlist = NULL) {
  parsed <- or_null(parse(text = content, keep.source = FALSE))
  if (is.null(parsed)) return(lint_r_code(content, allowlist = allowlist))
  template <- system.file("templates", "sas2r-helpers.R", package = "sas2r")
  trusted <- parse(file = template, keep.source = FALSE)
  changed <- Filter(function(expr) !any(vapply(as.list(trusted),
    function(stock) identical(expr, stock), logical(1))), as.list(parsed))

  results <- lapply(changed, function(expr) {
    lint <- lint_r_code(paste(deparse(expr), collapse = "\n"), allowlist = allowlist)
    if (nrow(lint)) {
      name <- if (is.call(expr) && length(expr) == 3L && is.name(expr[[1L]]) &&
        as.character(expr[[1L]]) %in% c("<-", "=") && is.name(expr[[2L]])) as.character(expr[[2L]]) else "top-level expression"
      lint$detail <- paste0("helper ", name, ": ", lint$detail)
    }
    lint
  })
  if (!length(results)) return(lint_r_code(""))
  unique(do.call(rbind, results))
}
