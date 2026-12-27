#' Generate the unique sun regions of an ARU list
#'
#' Makes a data frame with one row per \code{$sunregion} of an ARU list and
#' its \code{$sunregion.longitude} / \code{$sunregion.latitude}. When rows
#' with the same \code{$sunregion} name have different coordinates, the
#' central point of those coordinates is calculated and used.
#'
#' @details
#' \strong{Headers.} \code{data} must have \code{$sunregion},
#' \code{$sunregion.longitude} and \code{$sunregion.latitude}. Headers are
#' matched with \code{canonicalize.headers()} (case ignored, \code{"."},
#' \code{"_"} and spaces treated as the same). If any is missing, the
#' function stops with \code{"data is missing these headers: ..."}. Other
#' columns are ignored.
#'
#' \strong{Sun region names.} Names are trimmed of leading and trailing
#' spaces; otherwise they must match exactly (case counts). Rows with a
#' blank \code{$sunregion} are dropped with a console NOTE.
#'
#' \strong{Coordinates.} Values are read as signed decimal degrees. A row
#' with a blank or unreadable \code{$sunregion.longitude} or
#' \code{$sunregion.latitude} is left out of its sun region's coordinates.
#' For each sun region:
#' \itemize{
#'   \item one longitude/latitude pair: that pair is used;
#'   \item more than one different pair: the central point is used - the
#'     mean longitude and the mean latitude of the different pairs (each
#'     pair counted once, however many rows have it), rounded to 8
#'     decimals. A NOTE lists each sun region and how many pairs it had;
#'   \item no readable pair: \code{NA} coordinates, with a NOTE.
#' }
#'
#' \strong{Output file.} An Excel file named
#' \verb{<project.name>_unique.sunregion_<YYYYMMDDHHMMSS>.xlsx} (without
#' \verb{<project.name>_} when \code{project.name} is blank) is written to
#' \code{dir.save}, with the tabs
#' \code{data} (the unique sun regions), \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log} (everything the function printed, then its own log rows). \code{dir.save = NULL} writes no file.
#'
#' @param data (required) The ARU list: a data frame (e.g. a loaded
#'   \verb{*arulist.csv}) or the path of an \verb{*arulist.csv} or
#'   \verb{*arulist.xlsx} file (Excel: its \code{data} tab, else its first
#'   tab that is not \code{function.inputs} or \code{log}).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. First part of the file
#'   name (see Details).
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the file is saved in \code{dir.save}.
#'   \code{FALSE}: no file is saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; the table is printed instead.
#'   \code{"generate <number>"} (e.g. \code{"generate 1"}): nothing is
#'   saved; the table is created as an object in the R global environment,
#'   named after the file it would have been saved as, without the extension
#'   and the time stamp (e.g. \code{acme_unique.sunregion});
#'   \code{"generate"} alone does the same.
#' @param dir.save (optional, default = \code{getwd()}) Directory for the output Excel file. Default \code{getwd()}.
#'   \code{NULL}: no file is written.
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
#' @return Invisibly, a data frame with one row per sun region, in the order
#'   they first appear in \code{data}: \code{$sunregion},
#'   \code{$sunregion.longitude}, \code{$sunregion.latitude}.
#'
#' @seealso \code{\link{batz.generate_suntimes.arulist}}
#'
#' @examples
#' \dontrun{
#' arulist <- read.csv("NA-Bat_20261118173904.arulist.csv")
#' sr <- batz.generate_unique.sunregion(arulist, project.name = "NA-Bat")
#'
#' # from the file path, no file written
#' sr <- batz.generate_unique.sunregion("NA-Bat_20261118173904.arulist.csv",
#'                                      dir.save = NULL)
#' }
#'
#' @export
batz.generate_unique.sunregion <- function(data,
                                           project.name = batz.util_session.default("project.name", ""),
                                           save.auto = TRUE,
                                           dir.save = getwd(),
                                           beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.generate_unique.sunregion")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  FN <- "batz.generate_unique.sunregion"
  sv <- util_saver(save.auto, FN)

  ## ---- input: data frame or the path of a CSV ------------------------------
  if (is.character(data) && length(data) == 1 && !is.na(data)) {
    if (!file.exists(data)) stop(FN, ": file not found: ", data, call. = FALSE)
    data <- util_headers.std(special.read.csv(data, colClasses = "character", check.names = FALSE, na.strings = ""))
  }
  if (!is.data.frame(data)) stop(FN, ": data must be a data frame or the path of an arulist CSV file", call. = FALSE)

  required <- c("sunregion", "sunregion.longitude", "sunregion.latitude")
  ch <- canonicalize.headers(data, required)
  if (length(ch$missing)) stop(FN, ": data is missing these headers: ", paste(ch$missing, collapse = ", "), call. = FALSE)
  d <- ch$df[required]
  d$sunregion <- trimws(as.character(d$sunregion))
  num <- function(x) suppressWarnings(as.numeric(trimws(as.character(x))))
  d$sunregion.longitude <- num(d$sunregion.longitude)
  d$sunregion.latitude  <- num(d$sunregion.latitude)

  blank <- is.na(d$sunregion) | !nzchar(d$sunregion)
  if (any(blank)) {
    cat(sprintf("NOTE: %s - %d row(s) with a blank $sunregion dropped.\n", FN, sum(blank)))
    d <- d[!blank, , drop = FALSE]
  }
  if (!nrow(d)) stop(FN, ": no rows with a $sunregion", call. = FALSE)

  ## ---- one row per sun region ---------------------------------------------
  regions <- unique(d$sunregion)
  lon <- lat <- rep(NA_real_, length(regions))
  central <- character(0); none <- character(0)
  for (i in seq_along(regions)) {
    x <- d[d$sunregion == regions[i] & !is.na(d$sunregion.longitude) & !is.na(d$sunregion.latitude), , drop = FALSE]
    pairs <- unique(x[c("sunregion.longitude", "sunregion.latitude")])
    if (!nrow(pairs)) { none <- c(none, regions[i]); next }
    if (nrow(pairs) == 1) {
      lon[i] <- pairs$sunregion.longitude; lat[i] <- pairs$sunregion.latitude
    } else {
      lon[i] <- round(mean(pairs$sunregion.longitude), 8)
      lat[i] <- round(mean(pairs$sunregion.latitude), 8)
      central <- c(central, sprintf("%s (%d pairs)", regions[i], nrow(pairs)))
    }
  }
  if (length(central))
    cat(sprintf("NOTE: %s - central point used for sun region(s) with more than one longitude/latitude: %s\n",
                FN, paste(central, collapse = ", ")))
  if (length(none))
    cat(sprintf("NOTE: %s - no readable $sunregion.longitude/$sunregion.latitude (NA) for: %s\n",
                FN, paste(none, collapse = ", ")))
  out <- data.frame(sunregion = regions, sunregion.longitude = lon, sunregion.latitude = lat,
                    stringsAsFactors = FALSE)

  ## ---- save ----------------------------------------------------------------
  if (!is.null(dir.save) && length(dir.save) && !is.na(dir.save[1]) && nzchar(dir.save[1])) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    pj <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1]) || !nzchar(trimws(project.name[1]))) "" else
      paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(project.name[1]))), "_")
    path <- file.path(dir.save, paste0(pj, "unique.sunregion_", format(Sys.time(), "%Y%m%d%H%M%S"), ".xlsx"))
    sv$xlsx(list(unique.sunregion = out), path)
  }
  invisible(out)
  })
}
