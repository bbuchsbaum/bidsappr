#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom jsonlite write_json read_json
#' @importFrom utils packageVersion write.table modifyList
## usethis namespace: end
NULL

# Internal null-coalescing operator
`%||%` <- function(x, y) if (!is.null(x)) x else y

# Exit code constants --------------------------------------------------------

#' Exit Codes
#'
#' Named constants for BIDS App exit codes.
#'
#' @export
EXIT_SUCCESS <- 0L

#' @rdname EXIT_SUCCESS
#' @export
EXIT_APP_ERROR <- 1L

#' @rdname EXIT_SUCCESS
#' @export
EXIT_UNSUPPORTED_LEVEL <- 17L

#' @rdname EXIT_SUCCESS
#' @export
EXIT_USAGE_ERROR <- 64L

#' @rdname EXIT_SUCCESS
#' @export
EXIT_VALIDATION_ERROR <- 65L

#' Log an error message and return an exit code
#' @param code Integer exit code.
#' @param msg Optional error message written to stderr.
#' @return The exit code (integer).
#' @noRd
bidsapp_exit <- function(code, msg = NULL) {
  if (!is.null(msg)) cat(msg, "\n", file = stderr())
  code
}
