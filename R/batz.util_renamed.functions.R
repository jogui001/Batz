## Old function names that still work (2026-12-26, per Josh: batz.datawrangler_* renamed batz.prep_*).
## Each prints a WARNING and runs the new function as if it had been called from the same place.
## batz.merge_sitevisit.acoustics() and batz.generate.aru.list_log.vettsheets() were merged into
## batz.prep_survey123.aru.list(): their old names run the part of it they did.

util_renamed_call <- function(call, old, new, env) {
  cat(sprintf("WARNING: %s() was renamed %s() - please use the new name.\n", old, new))
  call[[1]] <- call("::", as.name("Batz"), as.name(new))
  r <- withVisible(eval(call, env))
  if (r$visible) r$value else invisible(r$value)
}

#' Old function names that still work
#'
#' The \code{batz.datawrangler_} functions were renamed \code{batz.prep_} on
#' 2026-12-26. The old names still work: they print a WARNING and run the new
#' function with the same inputs.
#'
#' \code{batz.merge_sitevisit.acoustics} and
#' \code{batz.generate.aru.list_log.vettsheets} were merged into
#' \code{\link{batz.prep_survey123.aru.list}}. The old names run only their own
#' part of it and always make a new ARU list: the first reads the Survey123
#' forms (ARU list with \code{generate.arulist = TRUE}), the second the log
#' files and vetting sheets (its \code{$log} is the new function's
#' \code{$records.log}).
#'
#' \tabular{ll}{
#'   \strong{Old name} \tab \strong{New name} \cr
#'   \code{batz.datawrangler_call.datetime} \tab \code{\link{batz.prep_call.datetime}} \cr
#'   \code{batz.datawrangler_consolidate.globalID} \tab \code{\link{batz.prep_consolidate.globalID}} \cr
#'   \code{batz.datawrangler_format.vetted} \tab \code{\link{batz.prep_format.vetted}} \cr
#'   \code{batz.datawrangler_headers.acceptold} \tab \code{\link{batz.prep_headers.acceptold}} \cr
#'   \code{batz.datawrangler_load.files} \tab \code{\link{batz.prep_load.files}} \cr
#'   \code{batz.datawrangler_rename} \tab \code{\link{batz.prep_rename}} \cr
#'   \code{batz.datawrangler_rename_arulist} \tab \code{\link{batz.prep_rename.arulist}} \cr
#'   \code{batz.merge_sitevisit.acoustics} \tab \code{\link{batz.prep_survey123.aru.list}} \cr
#'   \code{batz.generate.aru.list_log.vettsheets} \tab \code{\link{batz.prep_survey123.aru.list}} \cr
#' }
#'
#' @param ... The inputs of the new function.
#' @return What the new function returns.
#' @name batz.datawrangler
NULL

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_call.datetime <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_call.datetime", "batz.prep_call.datetime", parent.frame())

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_consolidate.globalID <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_consolidate.globalID", "batz.prep_consolidate.globalID", parent.frame())

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_format.vetted <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_format.vetted", "batz.prep_format.vetted", parent.frame())

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_headers.acceptold <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_headers.acceptold", "batz.prep_headers.acceptold", parent.frame())

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_load.files <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_load.files", "batz.prep_load.files", parent.frame())

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_rename <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_rename", "batz.prep_rename", parent.frame())

#' @rdname batz.datawrangler
#' @export
batz.datawrangler_rename_arulist <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_rename_arulist", "batz.prep_rename.arulist", parent.frame())

## inputs of a merged function's old name: unnamed ones get the old function's argument names, in its order
util_merged_args <- function(a, order.old) {
  nm <- names(a); if (is.null(nm)) nm <- rep("", length(a))
  nm[!nzchar(nm)] <- setdiff(order.old, nm)[seq_len(sum(!nzchar(nm)))]
  stats::setNames(a, nm)
}

#' @rdname batz.datawrangler
#' @export
batz.merge_sitevisit.acoustics <- function(...) {
  cat("WARNING: batz.merge_sitevisit.acoustics() was merged into batz.prep_survey123.aru.list() - please use the new name.\n")
  a <- util_merged_args(list(...), c("project.name", "dir.load", "dir.sub", "load.pattern", "save.auto", "dir.save", "date.buffer", "generate.arulist",
                                     "header.combo", "header.dates", "header.uniqueid", "project.merged", "save.name", "sunregion"))
  if (is.null(a$generate.arulist)) a$generate.arulist <- FALSE
  a <- c(a, list(aru.list = FALSE), stats::setNames(list(NULL, NULL), c("load.pattern_sm.logs", "load.pattern_vett.sheets")))
  invisible(do.call(batz.prep_survey123.aru.list, a))
}

#' @rdname batz.datawrangler
#' @export
batz.generate.aru.list_log.vettsheets <- function(...) {
  cat("WARNING: batz.generate.aru.list_log.vettsheets() was merged into batz.prep_survey123.aru.list() - please use the new name.\n")
  a <- util_merged_args(list(...), c("project.name", "dir.load", "dir.sub", "load.pattern", "save.auto", "dir.save", "date.buffer",
                                     "netting_aru.names", "netting_sheets", "sunregion", "time.zone"))
  p <- if (is.null(a$load.pattern)) c("*A_Summary.txt", "*B_Summary.txt", "*_FinalVetted.csv") else a$load.pattern
  csv <- grepl("\\.csv\\*?$", p, ignore.case = TRUE)
  a <- c(a[setdiff(names(a), "load.pattern")], list(aru.list = FALSE),
         stats::setNames(list(NULL, p[!csv], p[csv]), c("load.pattern", "load.pattern_sm.logs", "load.pattern_vett.sheets")))
  r <- do.call(batz.prep_survey123.aru.list, a)
  r$log <- r$records.log
  invisible(r)
}
