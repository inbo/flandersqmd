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
