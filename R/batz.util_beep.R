#' Sounds when a Batz function finishes: beep.finished (internal)
#'
#' Every exported Batz function ends its inputs with
#' \code{beep.finished = "FALSE"}. \code{beep.finished} is a vector of 1 or 3
#' elements, each \code{"TRUE"} / \code{"T"}, \code{"FALSE"} / \code{"F"}
#' (case ignored, logical \code{TRUE} / \code{FALSE} too) or a whole number
#' from 0 to 11. The three positions are, in order:
#' \describe{
#'   \item{success}{Everything was loaded / merged / processed with no
#'     problems reported. Default sound 4 ("complete").}
#'   \item{mixed}{The function finished, but some files, rows or plots had
#'     problems: an R warning, a console line starting with \code{WARNING},
#'     a skipped / failed file line, or a \code{NOTE} line that reports
#'     something skipped, dropped, unreadable, not found, not made or missing
#'     (see \code{BEEP_PROBLEM_WORDS}). Default sound 6 ("ready").}
#'   \item{failure}{The function stopped with an error, or a plot function
#'     made no plots at all ("No plots were generated / made"). Default sound
#'     9 ("wilhelm").}
#' }
#' \code{"TRUE"} plays the position's default sound, \code{"FALSE"} or
#' \code{0} plays nothing, 1 to 11 plays that beepr sound (1 "ping",
#' 2 "coin", 3 "fanfare", 4 "complete", 5 "treasure", 6 "ready",
#' 7 "shotgun", 8 "mario", 9 "wilhelm", 10 "facebook", 11 "sword"). One
#' element sets all three positions. Any other value stops the function with
#' \code{BEEP_INPUT_MESSAGE} before anything else is done.
#' \code{util_beep_run()} runs the body of the calling function (\code{expr})
#' and, when any position is on, watches its console output, messages,
#' warnings and errors to pick the status. Console output is still shown as
#' usual. With every position off the body is just run. Errors and warnings
#' raised in the body keep the Batz function's call in their message (e.g.
#' \code{Error in batz.x(...)}). The last result is kept for the dev script:
#' \code{util_beep_last()}. Sounds need the beepr package (DESCRIPTION
#' Suggests); without it a NOTE says so and no sound is played.
#' @param beep.finished The calling function's input of the same name.
#' @param expr The body of the calling function.
#' @keywords internal
#' @noRd
util_beep_run <- function(beep.finished, expr) {
  outer <- sys.call(-1)                                     # the Batz function call, for error / warning messages
  bp <- util_beep_parse(beep.finished)
  if (is.null(bp)) stop(simpleError(BEEP_INPUT_MESSAGE, call = outer))
  on <- any(bp$on)
  st <- new.env(parent = emptyenv())
  st$error <- FALSE; st$warn <- 0L; st$msg <- character(0)
  ## console output, messages and warnings are always recorded: they make the
  ## log tab of every saved workbook (util_log_table) and pick the beep status
  con <- textConnection(NULL, open = "w", local = TRUE)
  sink(con, split = TRUE)                                   # console output still shown
  n.sink <- sink.number()
  rec <- new.env(parent = emptyenv()); rec$con <- con; rec$events <- list()
  LOG_STATE$stack <- c(LOG_STATE$stack, list(rec))
  depth <- length(LOG_STATE$stack)
  on.exit({                                                 # also runs on an error or an early return()
    if (sink.number() == n.sink) sink()
    out <- textConnectionValue(con)
    close(con)
    if (length(LOG_STATE$stack) >= depth) LOG_STATE$stack <- LOG_STATE$stack[seq_len(depth - 1)]
    if (on) {
      status <- util_beep_status(st$error, st$warn, c(st$msg, out))
      util_beep_play(status, if (bp$on[[status]]) bp$sound[[status]] else NA)
    }
  }, add = TRUE)
  event <- function(type, msg) {
    pos <- tryCatch(length(textConnectionValue(con)), error = function(e) 0L)
    rec$events[[length(rec$events) + 1]] <- list(pos = pos, type = type, message = msg)
  }
  r <- tryCatch(
    withVisible(withCallingHandlers(expr,
      warning = function(w) {
        st$warn <- st$warn + 1L
        event("WARNING", conditionMessage(w))
        if (util_beep_inner(conditionCall(w))) { w$call <- outer; warning(w); invokeRestart("muffleWarning") }
      },
      message = function(m) { st$msg <- c(st$msg, conditionMessage(m)); event("message", sub("\n$", "", conditionMessage(m))) })),
    error = function(e) {
      st$error <- TRUE
      if (util_beep_inner(conditionCall(e))) e$call <- outer
      stop(e)
    })
  if (r$visible) r$value else invisible(r$value)
}

#' Message for a beep.finished value that can't be read.
#' @keywords internal
#' @noRd
BEEP_INPUT_MESSAGE <- paste0("beep.finished requires a vector with either 1 element or 3 elements made up of ",
                             "\"T\"/\"F\" and/or \"TRUE\"/\"FALSE\" and/or numbers between 0 to 11")

#' Default sounds: success, mixed, failure.
#' @keywords internal
#' @noRd
BEEP_DEFAULT <- c(success = 4, mixed = 6, failure = 9)

#' Read beep.finished (internal)
#'
#' @param x \code{beep.finished}: 1 or 3 elements, each "T"/"TRUE",
#'   "F"/"FALSE" (case ignored; logical too) or a whole number 0 to 11.
#' @return \code{NULL} when \code{x} can't be read, else a list:
#'   \code{$on} (logical, named success / mixed / failure) and \code{$sound}
#'   (the sound number of each position; \code{NA} when off).
#' @keywords internal
#' @noRd
util_beep_parse <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (is.null(x) || !(is.atomic(x)) || !(length(x) %in% c(1L, 3L))) return(NULL)
  one <- function(v) {                                      # TRUE / FALSE / a number 0-11, or NULL
    if (is.na(v)) return(NULL)
    if (is.logical(v)) return(v)
    if (is.character(v)) {
      t <- toupper(trimws(v))
      if (t %in% c("T", "TRUE")) return(TRUE)
      if (t %in% c("F", "FALSE")) return(FALSE)
      if (!grepl("^[0-9]+(\\.0+)?$", t)) return(NULL)
      v <- as.numeric(t)
    }
    if (!is.numeric(v) || !is.finite(v) || v != round(v) || v < 0 || v > 11) return(NULL)
    as.numeric(v)
  }
  vals <- lapply(seq_along(x), function(i) one(x[[i]]))
  if (any(vapply(vals, is.null, logical(1)))) return(NULL)
  if (length(vals) == 1) vals <- rep(vals, 3)
  on <- sound <- stats::setNames(rep(NA, 3), names(BEEP_DEFAULT))
  for (i in 1:3) {
    v <- vals[[i]]
    if (is.logical(v)) { on[i] <- v; sound[i] <- if (v) BEEP_DEFAULT[[i]] else NA }
    else { on[i] <- v > 0; sound[i] <- if (v > 0) v else NA }
  }
  list(on = vapply(on, isTRUE, logical(1)), sound = stats::setNames(as.numeric(sound), names(BEEP_DEFAULT)))
}

#' TRUE when a condition's call is this wrapper's own code (it is then
#' reported with the Batz function's call, as before the wrapper).
#' @keywords internal
#' @noRd
util_beep_inner <- function(cl) {
  is.call(cl) && is.name(cl[[1]]) &&
    as.character(cl[[1]]) %in% c("withVisible", "withCallingHandlers", "doTryCatch", "tryCatch", "tryCatchList", "tryCatchOne", "util_beep_run")
}

#' Words that make a NOTE line a problem (mixed).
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

#' Console records of the running Batz functions (internal): one per
#' util_beep_run() call still running, innermost last; read by
#' util_log_table() when a workbook is saved.
#' @keywords internal
#' @noRd
LOG_STATE <- new.env(parent = emptyenv())
LOG_STATE$stack <- list()

#' Play one beepr sound (no sound and a NOTE when beepr isn't installed).
#' \code{sound = NA}: that position of beep.finished is off - nothing played.
#' @keywords internal
#' @noRd
util_beep_play <- function(status, sound) {
  BEEP_STATE$last <- list(status = status, sound = sound)
  if (is.na(sound)) return(invisible(status))
  if (!requireNamespace("beepr", quietly = TRUE)) {
    cat("NOTE: beep.finished needs the beepr package - install.packages(\"beepr\"). No sound played.\n")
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


#' The log tab of a saved workbook (internal)
#'
#' Everything the running Batz function has printed so far (the innermost
#' \code{util_beep_run()} record), one row per line, with the R warnings and
#' messages at the point they happened: \code{$source} (\code{"console"}),
#' \code{$type} (\code{NOTE}, \code{WARNING}, \code{ERROR}, \code{Saved},
#' \code{message} or \code{info}) and \code{$message}. Blank lines are left
#' out. \code{own}: the function's own log (e.g. one row per file read) - its
#' rows follow, \code{$source = "function log"}, with its own columns.
#' @param own Optional data frame (the function's own log).
#' @return Data frame.
#' @keywords internal
#' @noRd
util_log_table <- function(own = NULL) {
  n <- length(LOG_STATE$stack)
  lines <- character(0); ev <- list()
  if (n) {
    rec <- LOG_STATE$stack[[n]]
    lines <- tryCatch(textConnectionValue(rec$con), error = function(e) character(0))
    ev <- rec$events
  }
  kind <- function(x) {
    t <- trimws(x)
    ifelse(grepl("^NOTE", t), "NOTE", ifelse(grepl("^WARNING", t), "WARNING", ifelse(grepl("^(ERROR|Error)", t), "ERROR",
      ifelse(grepl("^Saved:", t), "Saved", "info"))))
  }
  rows <- data.frame(pos = seq_along(lines), ord = rep(0, length(lines)), source = rep("console", length(lines)),
                     type = as.character(kind(lines)), message = as.character(lines), stringsAsFactors = FALSE)
  if (length(ev)) rows <- rbind(rows, data.frame(pos = vapply(ev, function(e) e$pos + 0.5, 0), ord = seq_along(ev), source = "console",
                                                 type = vapply(ev, `[[`, "", "type"), message = vapply(ev, `[[`, "", "message"),
                                                 stringsAsFactors = FALSE))
  rows <- rows[nzchar(trimws(rows$message)), , drop = FALSE]
  rows <- rows[order(rows$pos, rows$ord), c("source", "type", "message"), drop = FALSE]
  if (!nrow(rows)) rows <- data.frame(source = "console", type = "info", message = "(nothing printed)", stringsAsFactors = FALSE)
  if (is.data.frame(own) && nrow(own)) {
    own <- own; for (h in names(own)) if (!is.atomic(own[[h]])) own[[h]] <- vapply(own[[h]], function(v) paste(format(v), collapse = "; "), "")
    for (h in setdiff(names(own), names(rows))) rows[[h]] <- NA
    o2 <- own; o2$source <- "function log"
    if (!"type" %in% names(own)) o2$type <- NA
    if (!"message" %in% names(own)) o2$message <- NA
    for (h in setdiff(names(rows), names(o2))) o2[[h]] <- NA
    rows <- rbind(rows, o2[names(rows)])
  }
  rownames(rows) <- NULL
  rows
}
