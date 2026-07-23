#' Handle strict/non-strict validation failures
#'
#' Throws an error if `strict = TRUE`; otherwise returns `NULL`.
#'
#' @param strict Logical indicating whether validation failures should raise
#'   an error.
#' @param ... Components of the error message passed to [base::stop()].
#'
#' @return `NULL` if `strict = FALSE`; otherwise does not return.
#'
#' @noRd
handle_validation_fail <- function(strict, ...) {
  # Stop or return NULL depending on strictness
  if (strict) {
    stop(..., call. = FALSE)
  }

  NULL
}


#' Validate an `autoqmd_*()` dependency entry
#'
#' Checks whether an object has the expected structure for a dependency
#' recorded in `autoqmd_*()` metadata. A valid dependency is a list containing
#' scalar character elements named `path` and `modified`.
#'
#' @param x Object to validate.
#'
#' @return Logical scalar; `TRUE` if `x` is a valid dependency entry,
#'   otherwise `FALSE`.
#'
#' @noRd
is_dependency <- function(x) {
  if (!is.list(x)) {
    return(FALSE)
  }

  required <- c("path", "mtime")

  if (!all(required %in% names(x))) {
    return(FALSE)
  }

  is.character(x$path) &&
    length(x$path) == 1 &&
    is.character(x$mtime) &&
    length(x$mtime) == 1
}


#' Validate `autoqmd_*()` metadata
#'
#' Checks whether an object has the expected structure for metadata stored
#' in `autoqmd_*()`-generated files.
#'
#' @param metadata Object to validate.
#'
#' @return Logical scalar; `TRUE` if the metadata structure is valid,
#'   otherwise `FALSE`.
#'
#' @noRd
is_autoqmd_metadata <- function(metadata) {
  if (!is.list(metadata)) {
    return(FALSE)
  }

  if (!all(c("template", "dependencies", "freeze") %in% names(metadata))) {
    return(FALSE)
  }

  if (!is_dependency(metadata$template)) {
    return(FALSE)
  }

  if (!is.list(metadata$dependencies)) {
    return(FALSE)
  }

  if (!all(vapply(metadata$dependencies, is_dependency, logical(1)))) {
    return(FALSE)
  }

  is.logical(metadata$freeze) &&
    length(metadata$freeze) == 1
}
