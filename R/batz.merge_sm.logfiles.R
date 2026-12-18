#' Merge activity-log summary files from any SM ARU (SM4 and SM5)
#'
#' Loads every summary file matching \code{load.pattern}, works out from each
#' file's headers whether an SM4 or an SM5 (firmware 1.5 or earlier, or 1.6
#' or later) wrote it, and merges each version into its own data frame:
#' \code{SM4}, \code{SM5_1.5}, \code{SM5_1.6}. A version with no data is
#' not created. Inputs, conversions and log
#' columns are the same as in \code{\link{batz.merge_sm4.logfiles}} and
#' \code{\link{batz.merge_sm5.logfiles}}.
#'
#' @param aru.list (optional, default = \code{NULL}) Data frame of the ARUs in the summary
#'   files, or the path of a .csv or .xlsx file of it (e.g. an \verb{*arulist}
#'   file): \code{$aru.name}, \code{$aru.label} and \code{$date.start} /
#'   \code{$date.end} of each deployment. Headers are matched ignoring case
#'   and "." / "_" / spaces. A list (e.g. a workbook read one tab per element)
#'   is searched for its comparable table (NOTE). With \code{aru.list}, one
#'   workbook is saved for each unique \code{$aru.name} and \code{$aru.label}
#'   (see Details, "ARU files"); \code{NULL}: no ARU workbooks.
#' @param dir.load (optional, default = \code{getwd()}) Character. Directory to search for files matching
#'   \code{load.pattern}. Default \code{getwd()}.
#'   \code{dir.load} may be one folder or several (e.g. \code{c(wd.in, wd.out)});
#'   every folder must exist, and a file found more than once is read once.
#' @param dir.sub (optional, default = \code{FALSE}) Logical, default \code{FALSE}. If \code{TRUE}, also search
#'   subdirectories of \code{dir.load}.
#' @param load.pattern (optional, default = \code{c("*_A_Summary*.txt", "*_B_Summary*.txt")}) Character vector of wildcard (glob) patterns, converted
#'   to a regular expression with \code{utils::glob2rx()} and matched
#'   case-insensitively. Default
#'   \code{c("*_A_Summary*.txt", "*_B_Summary*.txt")}.
#' @param save.auto (optional, default = \code{TRUE}) How the ARU workbooks are handed over:
#'   \code{TRUE} saved in \code{dir.save}; \code{FALSE} not saved;
#'   \code{"BOTH"} saved and printed; \code{"print"} printed only;
#'   \code{"generate <number>"} created as objects in the R session instead
#'   (e.g. \code{"generate 5"}). Only used when \code{aru.list} is given.
#' @param dir.save (optional, default = \code{getwd()}) Folder the ARU workbooks are saved
#'   in (created if needed).
#' @param duplicates.remove (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Drop exact
#'   duplicate rows from each merged data frame.
#' @param log.file (optional, default = \code{FALSE}) Logical, default \code{FALSE}. If \code{TRUE}, also
#'   return (and assign) \code{log.file_sm}: one row per file examined, with
#'   the same columns as \code{log.file_sm4} (see
#'   \code{\link{batz.merge_sm4.logfiles}}). \code{$version} is
#'   \code{"SM4"}, \code{"SM5.1.5"}, \code{"SM5.1.6"} or \code{"unknown"}.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. If \code{TRUE},
#'   accented letters and common symbols are simplified (\code{é} -> \code{e},
#'   \code{×} -> \code{X}, curly quotes -> straight quotes) and other
#'   non-ASCII characters (e.g. \code{°}, \code{µ}, \code{™}) are removed,
#'   in column names and data, right after each file is read. Files are
#'   always read as UTF-8 with a Latin-1 fallback, whatever this is set to.
#'   The log columns \code{$strip.special}, \code{$accented.letters.header},
#'   \code{$removed.symbols.header}, \code{$accented.letters.data} and
#'   \code{$removed.symbols.data} report what was changed.
#' @param beep.finished (optional, default = \code{"FALSE"}) Sounds played when
#'   the function finishes (needs the beepr package). A vector of 1 or 3
#'   elements, each \code{"TRUE"} / \code{"T"}, \code{"FALSE"} / \code{"F"} or a
#'   number from 0 to 11. The 3 positions are, in order: success (no
#'   problems), mixed (finished, but an R warning, a \code{WARNING} line or a
#'   \code{NOTE} that something was skipped, dropped, not read, not found,
#'   not made or missing) and failure (stopped with an error; for the plot
#'   functions also when no plot is made). \code{"TRUE"} plays the default
#'   sound (success 4 "complete", mixed 6 "ready", failure 9 "wilhelm");
#'   \code{"FALSE"} or \code{0} plays nothing; 1 to 11 plays that beepr sound.
#'   One element sets all three: \code{"FALSE"} no sounds, \code{"TRUE"} the
#'   default sounds, a number that sound for all three. E.g.
#'   \code{c("FALSE", "TRUE", 7)}: nothing on success, 6 on mixed, 7 on
#'   failure. Quote \code{"TRUE"} / \code{"FALSE"} when mixing them with
#'   numbers (\code{c(TRUE, 7, FALSE)} is read by R as \code{c(1, 7, 0)}).
#'   Any other value stops the function with "beep.finished requires a
#'   vector with either 1 element or 3 elements made up of "T"/"F" and/or
#'   "TRUE"/"FALSE" and/or numbers between 0 to 11".
#'
#' @return Invisibly, a named list: \code{SM4}, \code{SM5_1.5} and
#'   \code{SM5_1.6}, each only when that version has data (a NOTE names any
#'   left out), plus \code{log.file_sm} when \code{log.file = TRUE}. Each
#'   element is also assigned into the calling environment.
#'
#'   \code{SM4} has the same columns as \code{sm4logs.merged}:
#'   \code{$aru.name}, \code{$date}, \code{$time}, \code{$latitude}, \code{$ns},
#'   \code{$longitude}, \code{$ew}, \code{$power.v}, \code{$temperature.c},
#'   \code{$files}, \code{$scrubbed}, \code{$mic0.type} (\code{$latitude} /
#'   \code{$longitude} signed decimal degrees). \code{SM5_1.5}/\code{SM5_1.6} are as described in
#'   \code{\link{batz.merge_sm5.logfiles}}.
#'
#'   With \code{aru.list}, the ARU workbooks are saved as described in Details
#'   ("ARU files").
#'
#' @details
#' Uses the same internal engine (\code{sm.logfile.merge()},
#' \code{batz.util_sm.logfile.R}) as the SM4 and SM5 functions, but keeps all
#' three versions. Version detection is described in
#' \code{\link{batz.merge_sm5.logfiles}}. A file whose headers match none of
#' the three layouts is logged as \code{$version = "unknown"},
#' \code{"Failure"}, reason \code{"could not identify SM version from
#' headers"}; it is not merged.
#'
#' Each SM merge function has its own log name (\code{log.file_sm4},
#' \code{log.file_sm5}, \code{log.file_sm}), so none overwrites another.
#'
#'
#' \strong{ARU files.} With \code{aru.list}, one Excel workbook is saved for
#' each unique \code{$aru.name} and \code{$aru.label} in \code{aru.list} (case
#' and leading / trailing spaces ignored), named
#' \verb{ARU.name<aru.name>_site<aru.label>_<first date>to<last
#' date>_<YYYYMMDDHHMMSS>.xlsx} (dates \code{YYYYMMDD}, the first and last
#' \code{$date} in the file; characters Windows does not allow in a file name,
#' \verb{\\ / : * ? " < > |}, are removed). Tabs: \code{data} (the merged rows
#' of that ARU whose \code{$date} falls in the \code{$date.start} to
#' \code{$date.end} of any of its \code{aru.list} rows, both days included, a
#' blank date open; \code{$aru.label} added after \code{$aru.name}; the
#' columns of every SM version in the file), \code{log} (everything the
#' function printed, then the log rows of that ARU's summary files),
#' \code{function.inputs} (\code{$input}, \code{$value.entered},
#' \code{$value.used}) and \code{aru.list} (a copy of \code{aru.list}). An
#' \code{$aru.name} cell listing several ARUs separated by \code{";"} (e.g.
#' \code{"NWS01;NWS02;NWS03"} labelled \code{"All ARUs"}) gives one workbook
#' with the rows of all of them, so a row can be in more than one workbook. A
#' combination with no rows in its dates is not saved (NOTE, naming the SM
#' version of the ARU's files when this function does not load it);
#' \code{aru.list} rows with a blank \code{$aru.name} or \code{$aru.label} are
#' not used (NOTE); merged rows in no \code{aru.list} row are in no workbook
#' (NOTE with the count per \code{$aru.name}). A table of the workbooks
#' (\code{$aru.name}, \code{$aru.label}, \code{$date.start}, \code{$date.end},
#' \code{$records}, \code{$file}) is printed. An \code{aru.list} date that
#' can't be read (m/d/yyyy, yyyy-mm-dd, yyyymmdd or an Excel date number)
#' stops the function. The returned data frames are unchanged (no
#' \code{$aru.label}).
#'
#' @seealso \code{\link{batz.merge_sm4.logfiles}},
#'   \code{\link{batz.merge_sm5.logfiles}}
#'
#' @examples
#' \dontrun{
#' batz.merge_sm.logfiles(dir.sub = TRUE, log.file = TRUE)
#' # SM4, SM5_1.5, SM5_1.6 (those with data) and log.file_sm are now in your workspace
#' table(log.file_sm$version, log.file_sm$load.status)
#'
#' batz.merge_sm.logfiles(aru.list = "path/to/Norcross.arulist.csv", dir.sub = TRUE,
#'                        dir.save = "path/to/out")
#' # one ARU.name<aru.name>_site<aru.label>_<dates>_<timestamp>.xlsx per aru.list $aru.name / $aru.label
#' }
#'
#' @export
batz.merge_sm.logfiles <- function(aru.list          = NULL,
                                   dir.load          = getwd(),
                                   dir.sub           = FALSE,
                                   load.pattern      = c("*_A_Summary*.txt", "*_B_Summary*.txt"),
                                   save.auto         = TRUE,
                                   dir.save          = getwd(),
                                   duplicates.remove = TRUE,
                                   log.file          = FALSE,
                                   strip.special     = TRUE,
                                   beep.finished     = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.merge_sm.logfiles"
  ## aru.list (optional): one workbook per $aru.name / $aru.label (sm.logfile.save.arulist)
  aru.list <- vetted.read.arulist(aru.list, FN)
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"

  out <- sm.logfile.merge(dir.load, dir.sub, load.pattern, duplicates.remove,
                          versions.keep = c("SM4", "SM5.1.5", "SM5.1.6"),
                          caller.name = "batz.merge_sm.logfiles()",
                          strip.special = strip.special)

  ## one workbook per aru.list $aru.name / $aru.label (tabs data, log, function.inputs, aru.list)
  if (!is.null(aru.list)) {
    sm.logfile.save.arulist(out$data, out$log, aru.list, sv, dir.save, FN)
  } else {
    cat(FN, ": no aru.list given - no ARU files saved.\n", sep = "")
  }

  result <- list(SM4     = out$data[["SM4"]],
                 SM5_1.5 = out$data[["SM5.1.5"]],
                 SM5_1.6 = out$data[["SM5.1.6"]])
  ## a version with no rows (no files of that version) is left out
  empty <- vapply(result, function(d) is.null(d) || nrow(d) == 0, logical(1))
  if (any(empty)) cat("NOTE: batz.merge_sm.logfiles - no data for ", paste(names(result)[empty], collapse = ", "),
                      " - not created.\n", sep = "")
  result <- result[!empty]
  if (log.file) result$log.file_sm <- out$log

  caller.env <- parent.frame()
  for (nm in names(result)) assign(nm, result[[nm]], envir = caller.env)

  invisible(result)
  })
}
