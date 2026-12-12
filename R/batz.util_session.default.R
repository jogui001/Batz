#' Default taken from an object in the R session (internal)
#'
#' Used as the default of \code{project.name}, \code{api.key},
#' \code{suntimes}, \code{fig.list} and \code{aes.plotopts} in the Batz
#' functions. When the argument is not given in the call, the object
#' \code{name} in the R session (global environment) is used; when there is
#' no such object, \code{fallback} is used. A required argument (no
#' \code{fallback}) with no session object stops with an error.
#'
#' Only a call typed in the session (or a script) looks in the session. When
#' one Batz function calls another, the session is not searched, so an
#' object in the session never changes what the package does internally.
#'
#' @param name Character. Name of the session object, e.g.
#'   \code{"project.name"}, \code{"api.weather"}, \code{"pltop.pooled"}.
#' @param fallback Value used when there is no session object. Leave out
#'   for a required argument.
#' @return The session object, else \code{fallback}.
#' @keywords internal
#' @noRd
util_session.default <- function(name, fallback) {
  caller <- parent.frame(2)                                       # the frame that called the Batz function
  internal <- identical(environmentName(topenv(caller)), "Batz")   # one Batz function calling another
  if (!internal && exists(name, envir = globalenv(), inherits = FALSE)) return(get(name, envir = globalenv()))
  if (missing(fallback)) {
    fn <- tryCatch(deparse(sys.call(-1)[[1]]), error = function(e) "batz")
    stop(fn, ": '", name, "' is required: give it in the call or create an object called ", name,
         " in the R session.", call. = FALSE)
  }
  fallback
}
