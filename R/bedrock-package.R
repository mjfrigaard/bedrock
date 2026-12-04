#' @keywords internal
"_PACKAGE"

#' @import shiny
#' @importFrom logger log_info log_debug log_error
NULL

.onLoad <- function(libname, pkgname) {
  logger::log_formatter(logger::formatter_glue, namespace = pkgname)
  logger::log_threshold(logger::INFO, namespace = pkgname)
}
