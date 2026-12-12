#' Read the reference table of old (deprecated) headers
#'
#' Reads the package's header-rename reference table: each old column-name
#' spelling (\code{$header.old}), its current name (\code{$header.new}), and
#' which \code{batz} functions accept it as input (\code{$functions.in}) or
#' produced it as output (\code{$functions.out}).
#' \code{\link{batz.datawrangler_headers.acceptold}} uses this table to
#' rename old headers when data are loaded.
#'
#' @param dir.load (optional, default = \code{NULL}) Character, default \code{NULL}: the table carried by the
#'   package is used (Batz_reference_db, tab \code{DB_headers.acceptold};
#'   see \code{\link{batz.util_refdb.sync}}). A folder reads
#'   \code{file.name} from that folder instead.
#' @param file.name (optional, default = \code{"batz_headers_acceptold.csv"}) Character, default \code{"batz_headers_acceptold.csv"}.
#'   Name of the reference CSV when \code{dir.load} is given.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. If \code{TRUE},
#'   accented letters and common symbols in the table are simplified to a
#'   plain equivalent and other non-ASCII characters are removed (see
#'   Details).
#' @param beep.finished (optional, default = \code{FALSE}) Logical, default \code{FALSE}. If \code{TRUE}, a sound
#'   is played when the function finishes: \code{beep.success},
#'   \code{beep.failure} or \code{beep.mixed} (needs the beepr package).
#' @param beep.success (optional, default = \code{4}) Sound played when everything was loaded / merged /
#'   processed with no problems. beepr sound number (1-11) or name, or the
#'   path to a .wav file. Default \code{4} ("complete").
#' @param beep.failure (optional, default = \code{9}) Sound played when the function stops with an error
#'   (for the plot functions, also when no plot is made). Default \code{9}
#'   ("wilhelm").
#' @param beep.mixed (optional, default = \code{6}) Sound played when the function finishes but some files,
#'   rows or plots had problems: an R warning, a \code{WARNING} line, or a
#'   \code{NOTE} that something was skipped, dropped, not read, not found,
#'   not made or missing. Default \code{6} ("ready").
#'
#' @return A data frame with four character columns, in this order:
#'   \code{$header.old} (old header, original spelling), \code{$header.new}
#'   (current name; blank when no replacement has been confirmed),
#'   \code{$functions.in} and \code{$functions.out} (semicolon-separated
#'   function names; blank if none). Other columns in the CSV are dropped.
#'
#' @details
#' \itemize{
#'   \item With \code{dir.load} given, the CSV is read as UTF-8; if that fails it is re-read as Latin-1,
#'     so a stray Excel-saved byte (e.g. a degree sign) does not stop it
#'     loading. All columns are read as character.
#'   \item With \code{strip.special = TRUE} the table is cleaned straight
#'     after reading (headers and values): accented letters and common
#'     symbols are simplified (\code{café} to \code{cafe}, \code{×} to
#'     \code{X}, curly quotes to straight quotes);
#'     characters with no plain equivalent (e.g. \code{°}, \code{µ},
#'     \code{™}) are removed. No log is written.
#'   \item The function stops with an error if the file is missing or if any
#'     of the four required columns is missing.
#'   \item \code{NA} values become \code{""} and surrounding white space is
#'     trimmed.
#'   \item A blank \code{$header.new} means "known old header, no confirmed
#'     replacement". \code{\link{batz.datawrangler_headers.acceptold}} never
#'     renames to a blank name; it leaves the column as is and warns.
#' }
#'
#' @seealso \code{\link{batz.datawrangler_headers.acceptold}}
#'
#' @examples
#' \dontrun{
#' headers.table <- batz.generate_headers.acceptold()
#' head(headers.table)
#'
#' # old headers with no confirmed replacement
#' subset(headers.table, header.new == "")
#' }
#'
#' @export
batz.generate_headers.acceptold <- function(dir.load = NULL,
                                            file.name = "batz_headers_acceptold.csv",
                                            strip.special = TRUE,
                                            beep.finished = FALSE,
                                            beep.success = 4,
                                            beep.failure = 9,
                                            beep.mixed = 6) {
  util_beep_run(beep.finished, beep.success, beep.failure, beep.mixed, {   # beep.finished sounds (batz.util_beep.R)

  if (is.null(dir.load)) {                  # the package's copy of Batz_reference_db, tab DB_headers.acceptold
    tbl <- batz.db("headers.acceptold"); path <- "Batz_reference_db (tab DB_headers.acceptold)"
  } else {
  path <- file.path(dir.load, file.name)
  if (!file.exists(path)) {
    stop("batz.generate_headers.acceptold(): reference file not found at: ", path,
         " - give the folder holding file.name, or leave dir.load = NULL to use the table in Batz_reference_db (tab DB_headers.acceptold).")
  }

  tbl <- special.read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                          colClasses = "character")
  }
  s <- special.strip(tbl, strip.special); tbl <- s$df

  required <- c("header.old", "header.new", "functions.in", "functions.out")
  missing <- setdiff(required, names(tbl))
  if (length(missing) > 0) {
    stop("batz.generate_headers.acceptold(): reference file at ", path,
         " is missing these column(s): ", paste(missing, collapse = ", "))
  }

  tbl <- tbl[, required, drop = FALSE]

  ## defensive: NA/whitespace-only in any column collapses to a clean "" -
  ## a blank $header.new means "flagged, pending review" (see @details);
  ## blank $functions.in/$functions.out just mean "not accepted/produced
  ## as that role anywhere".
  for (col in required) {
    tbl[[col]] <- ifelse(is.na(tbl[[col]]), "", trimws(tbl[[col]]))
  }

  tbl
  })
}
