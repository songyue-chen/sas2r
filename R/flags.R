#' Add flags to comma-separated flag strings
#'
#' @param flags Character vector of existing comma-separated flags.
#' @param new Character vector of flag names to add.
#' @return Character vector of updated flag strings.
#' @noRd
add_flag <- function(flags, new) {
  if (length(flags) == 0L) return(character(0))
  new_clean <- unique(new[!is.na(new) & nzchar(trimws(new))])
  if (length(new_clean) == 0L) return(flags)
  vapply(flags, function(f) {
    existing <- if (is.na(f) || !nzchar(trimws(f))) character(0)
                else trimws(strsplit(f, ",")[[1]])
    existing <- existing[nzchar(existing)]
    paste(unique(c(existing, new_clean)), collapse = ",")
  }, character(1), USE.NAMES = FALSE)
}

#' @noRd
is_scalar_character <- function(x, allow_empty = FALSE) {
  is.character(x) && length(x) == 1L && !is.na(x) && (allow_empty || nzchar(x))
}

#' @noRd
is_positive_integer <- function(x) {
  y <- suppressWarnings(as.numeric(x))
  length(y) == 1L && !is.na(y) && is.finite(y) && y >= 1 && y == floor(y)
}

#' @noRd
path_is_absolute_or_escaping <- function(path) {
  if (!is_scalar_character(path)) return(TRUE)
  normalized <- gsub("\\\\", "/", path)
  if (grepl("^(?:/|[A-Za-z]:/|//)", normalized, perl = TRUE)) return(TRUE)
  components <- strsplit(normalized, "/", fixed = TRUE)[[1]]
  !length(components) || any(!nzchar(components)) ||
    any(components %in% c(".", ".."))
}

count_limit <- function(value, name, allow_null = FALSE) {
  if (is.null(value) && allow_null) return(NULL)
  abort_if(!is.numeric(value) || length(value) != 1L || is.na(value) ||
      !is.finite(value) || value < 0 || value != floor(value) ||
      value > .Machine$integer.max,
    "{.arg {name}} must be a non-negative finite integer", "sas2r_invalid_argument")
  as.integer(value)
}

# Stop with a classed error when `problem` is TRUE. The message is filled in
# from the calling function, which is also the one the error names.
abort_if <- function(problem, message, class, .envir = parent.frame()) {
  if (problem) cli::cli_abort(message, class = class, call = .envir, .envir = .envir)
}

# The value of an expression, or NULL when it raises an error.
or_null <- function(expr) tryCatch(expr, error = function(e) NULL)

# The entries that are neither missing nor empty text.
nonempty <- function(x) x[!is.na(x) & nzchar(x)]

# A list in which every entry has a name.
is_named_list <- function(x) {
  is.list(x) && !is.null(names(x)) && all(nzchar(names(x)))
}

# A full path written with forward slashes, whether or not it is there.
slash_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

utc_timestamp <- function(time = Sys.time()) {
  strftime(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
