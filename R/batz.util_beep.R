#' Sounds when a Batz function finishes: beep.finished (internal)
#'
#' Every exported Batz function ends its inputs with
#' \code{beep.finished = FALSE, beep.success = 4, beep.failure = 9,
#' beep.mixed = 6}. With \code{beep.finished = TRUE} one sound is played
#' when the function finishes (sounds from the beepr package:
#' 1 "ping", 2 "coin", 3 "fanfare", 4 "complete", 5 "treasure", 6 "ready",
#' 7 "shotgun", 8 "mario", 9 "wilhelm", 10 "facebook", 11 "sword", or the
#' path to a .wav file):
#' \describe{
#'   \item{\code{beep.success}}{Everything was loaded / merged / processed
#'     with no problems reported.}
#'   \item{\code{beep.failure}}{The function stopped with an error, or a
#'     plot function made no plots at all ("No plots were generated / made").}
#'   \item{\code{beep.mixed}}{The function finished, but some files, rows
#'     or plots had problems: an R warning, a console line starting with
#'     \code{WARNING}, a skipped / failed file line, or a \code{NOTE} line
#'     that reports something skipped, dropped, unreadable, not found, not
#'     made or missing (see \code{BEEP_PROBLEM_WORDS}).}
#' }
#' \code{util_beep_run()} runs the body of the calling function (\code{expr})
#' and, when \code{beep.finished} is \code{TRUE}, watches its console output,
#' messages, warnings and errors to pick the sound. Console output is still
#' shown as usual. With \code{beep.finished = FALSE} the body is just run.
#' Errors and warnings raised in the body keep the Batz function's call in
#' their message (e.g. \code{Error in batz.x(...)}).
#' The last result is kept for the dev script: \code{util_beep_last()}.
#' Sounds need the beepr package (DESCRIPTION Suggests); without it a NOTE
#' says so and no sound is played.
#' @param beep.finished,beep.success,beep.failure,beep.mixed The calling
#'   function's inputs of the same name.
#' @param expr The body of the calling function.
#' @keywords internal
#' @noRd
util_beep_run <- function(beep.finished, beep.success, beep.failure, beep.mixed, expr) {
  outer <- sys.call(-1)                                     # the Batz function call, for error / warning messages
  on <- util_beep_on(beep.finished)
  st <- new.env(parent = emptyenv())
  st$error <- FALSE; st$warn <- 0L; st$msg <- character(0)
  if (on) {
    con <- textConnection(NULL, open = "w", local = TRUE)
    sink(con, split = TRUE)                                 # console output still shown
    n.sink <- sink.number()
    on.exit({                                               # also runs on an error or an early return()
      if (sink.number() == n.sink) sink()
      out <- textConnectionValue(con)
      close(con)
      status <- util_beep_status(st$error, st$warn, c(st$msg, out))
      util_beep_play(status, switch(status, success = beep.success, failure = beep.failure, mixed = beep.mixed))
    }, add = TRUE)
  }
  r <- tryCatch(
    withVisible(withCallingHandlers(expr,
      warning = function(w) {
        st$warn <- st$warn + 1L
        if (util_beep_inner(conditionCall(w))) { w$call <- outer; warning(w); invokeRestart("muffleWarning") }
      },
      message = function(m) if (on) st$msg <- c(st$msg, conditionMessage(m)))),
    error = function(e) {
      st$error <- TRUE
      if (util_beep_inner(conditionCall(e))) e$call <- outer
      stop(e)
    })
  if (r$visible) r$value else invisible(r$value)
}

#' TRUE when a condition's call is this wrapper's own code (it is then
#' reported with the Batz function's call, as before the wrapper).
#' @keywords internal
#' @noRd
util_beep_inner <- function(cl) {
  is.call(cl) && is.name(cl[[1]]) &&
    as.character(cl[[1]]) %in% c("withVisible", "withCallingHandlers", "doTryCatch", "tryCatch", "tryCatchList", "tryCatchOne", "util_beep_run")
}

#' beep.finished: TRUE / "TRUE" turn the sounds on; anything else off.
#' @keywords internal
#' @noRd
util_beep_on <- function(x) {
  length(x) == 1 && !is.na(x) && (isTRUE(x) || identical(toupper(trimws(as.character(x))), "TRUE"))
}

#' Words that make a NOTE line a problem (beep.mixed).
#' @keywords internal
#' @noRd
BEEP_PROBLEM_WORDS <- paste(c("skip", "dropped", "not read", "unreadable", "could not", "couldn't", "can't", "cannot",
                              "fail", "not made", "no plot", "not generated", "not found", "not in ", "not used",
                              "not counted", "no data", "no readings", "no values", "excluded", "missing",
                              "not recovered", "left unchanged", "nothing", "issue", "matched 0", "matched no",
                              "not shaded", "not plotted", "not reported", "not usable", "no usable",
                              "defaulting", "falling back", "out of range", "out-of-range"), collapse = "|")

#' Pick the sound: "failure", "mixed" or "success".
#' @param error \code{TRUE} when the function stopped with an error.
#' @param n.warn Number of R warnings.
#' @param lines Console lines and messages the function wrote.
#' @keywords internal
#' @noRd
util_beep_status <- function(error, n.warn, lines) {
  if (isTRUE(error)) return("failure")
  lines <- trimws(unlist(strsplit(as.character(lines), "\n", fixed = TRUE)))
  if (any(grepl("^No plots were (generated|made)", lines, ignore.case = TRUE))) return("failure")
  problem <- grepl("^WARNING", lines) |
    grepl("\\[skipped\\]|^skipped|^These .* failed", lines, ignore.case = TRUE) |
    (grepl("^NOTE", lines) & grepl(BEEP_PROBLEM_WORDS, lines, ignore.case = TRUE))
  if (n.warn > 0 || any(problem)) "mixed" else "success"
}

BEEP_STATE <- new.env(parent = emptyenv())

#' Play one beepr sound (no sound and a NOTE when beepr isn't installed).
#' @keywords internal
#' @noRd
util_beep_play <- function(status, sound) {
  BEEP_STATE$last <- list(status = status, sound = sound)
  if (!requireNamespace("beepr", quietly = TRUE)) {
    cat("NOTE: beep.finished = TRUE needs the beepr package - install.packages(\"beepr\"). No sound played.\n")
    return(invisible(status))
  }
  tryCatch(suppressWarnings(beepr::beep(sound)),
           error = function(e) cat("NOTE: beep.finished - sound not played: ", conditionMessage(e), "\n", sep = ""))
  invisible(status)
}

#' The status and sound of the last beep (for the dev script).
#' @keywords internal
#' @noRd
util_beep_last <- function() BEEP_STATE$last
