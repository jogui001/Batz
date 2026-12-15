#' Default taken from an object in the R session
#'
#' The default of \code{project.name}, \code{api.key}, \code{suntimes},
#' \code{fig.list} and \code{aes.plotopts} in the Batz functions (it is what
#' their Usage shows, so a call copied from a help page runs as written).
#' When the argument is not given in the call, the object \code{name} in the
#' R session (global environment) is used; when there is no such object,
#' \code{value.default} is used. A required argument (no \code{value.default}) with no
#' session object stops with an error.
#'
#' Only a call typed in the session (or a script) looks in the session. When
#' one Batz function calls another, the session is not searched, so an
#' object in the session never changes what the package does internally.
#'
#' @param name (required) Character. Name of the session object, e.g.
#'   \code{"project.name"}, \code{"api.weather"}, \code{"pltop.pooled"}.
#' @param value.default (optional, no default) Value used when there is no
#'   session object. Leave out for a required argument.
#' @return The session object, else \code{value.default}.
#' @examples
#' \dontrun{
#' project.name <- "Bristol NH"
#' batz.util_session.default("project.name", "")   # "Bristol NH"
#' rm(project.name)
#' batz.util_session.default("project.name", "")   # ""
#' }
#' @export
batz.util_session.default <- function(name, value.default) {
  caller <- parent.frame(2)                                       # the frame that called the Batz function
  internal <- identical(environmentName(topenv(caller)), "Batz")   # one Batz function calling another
  if (!internal && exists(name, envir = globalenv(), inherits = FALSE)) return(get(name, envir = globalenv()))
  if (missing(value.default)) {
    fn <- tryCatch(deparse(sys.call(-1)[[1]]), error = function(e) "batz")
    stop(fn, ": '", name, "' is required: give it in the call or create an object called ", name,
         " in the R session.", call. = FALSE)
  }
  value.default
}
