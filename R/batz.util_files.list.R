#' List input files from one or more folders (internal)
#'
#' Shared by every Batz function with a \code{dir.load} input, so
#' \code{dir.load} can be one folder or several (e.g.
#' \code{dir.load = c(wd.in, wd.out)}).
#' \itemize{
#'   \item Every folder must exist; otherwise the run stops naming the
#'     missing ones.
#'   \item Files are listed from each folder (and its sub-folders with
#'     \code{dir.sub = TRUE}). A file found more than once (e.g. one folder
#'     is inside another and \code{dir.sub = TRUE}, or a folder is given
#'     twice) is kept once, and a NOTE gives how many were dropped.
#'   \item Excel / Word lock files (names starting \code{~$}) are skipped.
#' }
#' @param dir.load Character vector of folders.
#' @param pattern Regular expression for the file names (as in
#'   \code{list.files()}); \code{NULL} = every file.
#' @param dir.sub Logical: also search sub-folders.
#' @param ignore.case Logical, default \code{TRUE}: \code{pattern} ignores case.
#' @param FN Name of the calling function, for messages.
#' @return Full paths of the files, in folder order, each once.
#' @keywords internal
#' @noRd
util_files.list <- function(dir.load, pattern = NULL, dir.sub = FALSE, ignore.case = TRUE, FN = "batz") {
  d <- trimws(as.character(dir.load))
  d <- d[!is.na(d) & nzchar(d)]
  if (!length(d)) stop(FN, ": dir.load is blank.", call. = FALSE)
  miss <- d[!dir.exists(d)]
  if (length(miss)) stop(FN, ": dir.load folder(s) not found: ", paste(miss, collapse = "; "), call. = FALSE)
  f <- unlist(lapply(d, function(x) list.files(x, pattern = pattern, recursive = isTRUE(dir.sub),
                                                full.names = TRUE, ignore.case = isTRUE(ignore.case))))
  f <- f[!startsWith(basename(f), "~$")]                    # Excel / Word lock files of open workbooks
  if (!length(f)) return(character(0))
  k <- tolower(normalizePath(f, winslash = "/", mustWork = FALSE))
  dup <- duplicated(k)
  if (any(dup)) cat(sprintf("NOTE: %s - %d file(s) found more than once in dir.load (a folder inside another, or given twice) - each read once.\n",
                            FN, sum(dup)))
  f[!dup]
}

#' dir.load as one line for messages: folders separated by "; " (internal)
#' @noRd
util_dir.label <- function(dir.load) paste(as.character(dir.load), collapse = "; ")

#' Date-time stamp of a file: the YYYYMMDDHHMMSS (or YYYYMMDD) in its name, else when it was saved (internal)
#'
#' The last 14-digit run in the file name (e.g.
#' \verb{NA-Bat_20261118173904.arulist.csv}), else the last 8-digit run
#' (\verb{_20261118}), else the file's modified time.
#' @return POSIXct (UTC), one per file.
#' @noRd
util_file.stamp <- function(f) {
  b <- basename(f)
  out <- as.POSIXct(rep(NA_real_, length(f)), origin = "1970-01-01", tz = "UTC")
  for (i in seq_along(b)) {
    s14 <- regmatches(b[i], gregexpr("(?<![0-9])[0-9]{14}(?![0-9])", b[i], perl = TRUE))[[1]]
    s8 <- regmatches(b[i], gregexpr("(?<![0-9])[0-9]{8}(?![0-9])", b[i], perl = TRUE))[[1]]
    v <- if (length(s14)) as.POSIXct(utils::tail(s14, 1), format = "%Y%m%d%H%M%S", tz = "UTC") else
      if (length(s8)) as.POSIXct(utils::tail(s8, 1), format = "%Y%m%d", tz = "UTC") else NA
    if (is.na(v)) v <- as.POSIXct(file.mtime(f[i]), tz = "UTC")
    out[i] <- v
  }
  out
}
