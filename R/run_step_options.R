#' Set or get global defaults for run_step feature flags
#'
#' Sets global defaults for the four feature flags (`dim`, `row`, `fun`,
#' `source`) so you don't have to specify them on every `run_step()` call.
#' Called with no arguments, returns the current settings.
#'
#' @param dim Logical. Report input data.frame dimensions.
#' @param row Logical. Report row count deltas on reassignment.
#' @param fun Logical. List functions called in each step.
#' @param source Logical. Report file paths from I/O functions.
#'
#' @return Invisibly returns the current options list. When called with no
#'   arguments, returns the list visibly.
#'
#' @examples
#' # Set all feature flags globally
#' run_step_options(dim = TRUE, row = TRUE, fun = TRUE, source = TRUE)
#'
#' # Check current settings
#' run_step_options()
#'
#' # Override just one
#' run_step_options(dim = FALSE)
#'
#' @export
run_step_options <- function(dim, row, fun, source) {
  if (missing(dim) && missing(row) && missing(fun) && missing(source)) {
    return(.run_step_state$options)
  }
  if (!missing(dim)) {
    stopifnot(is.logical(dim) && length(dim) == 1L)
    .run_step_state$options$dim <- dim
  }
  if (!missing(row)) {
    stopifnot(is.logical(row) && length(row) == 1L)
    .run_step_state$options$row <- row
  }
  if (!missing(fun)) {
    stopifnot(is.logical(fun) && length(fun) == 1L)
    .run_step_state$options$fun <- fun
  }
  if (!missing(source)) {
    stopifnot(is.logical(source) && length(source) == 1L)
    .run_step_state$options$source <- source
  }
  invisible(.run_step_state$options)
}
