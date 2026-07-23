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


#' Validate an autoqmd dependency entry
#'
#' Checks whether an object has the expected structure for a dependency
#' recorded in autoqmd metadata. A valid dependency is a list containing
#' scalar character elements named `path` and `modified`.
#'
#' @param x Object to validate.
#'
#' @return Logical scalar; `TRUE` if `x` is a valid dependency entry,
#'   otherwise `FALSE`.
#'
#' @noRd
is_dependency <- function(x) {
  is.list(x) &&
    all(c("path", "mtime") %in% names(x)) &&
    is.character(x$path) &&
    length(x$path) == 1 &&
    is.character(x$mtime) &&
    length(x$mtime) == 1
}
