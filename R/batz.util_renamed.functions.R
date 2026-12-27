## Old function names that still work (2026-12-26, per Josh: batz.datawrangler_* renamed batz.prep_*;
## 2026-12-27: batz.generate_aru.appendix / _capture.appendix renamed batz.generate_appendix.aru / .capture).
## Each prints a WARNING and runs the new function as if it had been called from the same place.
## batz.merge_sitevisit.acoustics() and batz.generate.aru.list_log.vettsheets() were merged into
## batz.prep_survey123.aru.list(): their old names run the part of it they did (always a new ARU list;
## the second one's $log is the new function's $records.log).
## No help page (2026-12-27, per Josh): only the new names are in the help files.

util_renamed_call <- function(call, old, new, env) {
  cat(sprintf("WARNING: %s() was renamed %s() - please use the new name.\n", old, new))
  call[[1]] <- call("::", as.name("Batz"), as.name(new))
  r <- withVisible(eval(call, env))
  if (r$visible) r$value else invisible(r$value)
}

#' @noRd
#' @export
batz.datawrangler_call.datetime <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_call.datetime", "batz.prep_call.datetime", parent.frame())

#' @noRd
#' @export
batz.datawrangler_consolidate.globalID <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_consolidate.globalID", "batz.prep_consolidate.globalID", parent.frame())

#' @noRd
#' @export
batz.datawrangler_format.vetted <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_format.vetted", "batz.prep_format.vetted", parent.frame())

#' @noRd
#' @export
batz.datawrangler_headers.acceptold <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_headers.acceptold", "batz.prep_headers.acceptold", parent.frame())

#' @noRd
#' @export
batz.datawrangler_load.files <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_load.files", "batz.prep_load.files", parent.frame())

#' @noRd
#' @export
batz.datawrangler_rename <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_rename", "batz.prep_rename", parent.frame())

#' @noRd
#' @export
batz.datawrangler_rename_arulist <- function(...) util_renamed_call(sys.call(), "batz.datawrangler_rename_arulist", "batz.prep_rename.arulist", parent.frame())

#' @noRd
#' @export
batz.generate_aru.appendix <- function(...) util_renamed_call(sys.call(), "batz.generate_aru.appendix", "batz.generate_appendix.aru", parent.frame())

#' @noRd
#' @export
batz.generate_capture.appendix <- function(...) util_renamed_call(sys.call(), "batz.generate_capture.appendix", "batz.generate_appendix.capture", parent.frame())

## inputs of a merged function's old name: unnamed ones get the old function's argument names, in its order
util_merged_args <- function(a, order.old) {
  nm <- names(a); if (is.null(nm)) nm <- rep("", length(a))
  nm[!nzchar(nm)] <- setdiff(order.old, nm)[seq_len(sum(!nzchar(nm)))]
  stats::setNames(a, nm)
}

#' @noRd
#' @export
batz.merge_sitevisit.acoustics <- function(...) {
  cat("WARNING: batz.merge_sitevisit.acoustics() was merged into batz.prep_survey123.aru.list() - please use the new name.\n")
  a <- util_merged_args(list(...), c("project.name", "dir.load", "dir.sub", "load.pattern", "save.auto", "dir.save", "date.buffer", "generate.arulist",
                                     "header.combo", "header.dates", "header.uniqueid", "project.merged", "save.name", "sunregion"))
  if (is.null(a$generate.arulist)) a$generate.arulist <- FALSE
  a <- c(a, list(aru.list = FALSE), stats::setNames(list(NULL, NULL), c("load.pattern_sm.logs", "load.pattern_vett.sheets")))
  invisible(do.call(batz.prep_survey123.aru.list, a))
}

#' @noRd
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
