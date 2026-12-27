#' Summarize ARU locations and calculate median locations for sets of ARUs
#'
#' Splits each ARU's records into separate location records (one row per
#' continuous stay at one \code{longitude}/\code{latitude}), counts the
#' records in each, and calculates the median location for each set of ARUs
#' listed in \code{aru.combo}.
#'
#' @param data (required) Data frame of ARU log records - e.g. the output of
#'   \code{\link{batz.merge_sm.logfiles}}. Must have the \code{group.by}
#'   column (default \code{$aru.name}), \code{$date}, \code{$time} (see "Dates
#'   and times" below), \code{$longitude} and \code{$latitude} (signed decimal
#'   degrees). Header spelling is matched loosely (\code{"."}/\code{"_"}/space/
#'   case ignored). Other columns are ignored.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aru.combo (required) Data frame of ARU sets. The \strong{first column} is
#'   used, whatever it is called (e.g. \code{$Sets}); each row lists one set
#'   of ARU names separated by \code{";"} (e.g. \code{"NWS01; NWS02;
#'   NWS03"}). Blank rows are dropped. Names are matched to the
#'   \code{group.by} column ignoring case and surrounding spaces.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param gap.days (optional, default = \code{1}) Numeric, default \code{1}. A gap longer than this many
#'   days between two consecutive records of the same ARU at the same
#'   location starts a new location record.
#' @param group.by (optional, default = \code{"aru.name"}) Character, default \code{"aru.name"}. The column in
#'   \code{data} that identifies each ARU, e.g. \code{"aru.name"} or
#'   \code{"aru.label"} (useful when one ARU was redeployed under several
#'   labels, e.g. \code{NWS03-1}, \code{NWS03-2}). Location records are split
#'   by this column, \code{aru.combo} names are matched against it, and it is
#'   the first column of \code{coordinate.summary} (named after
#'   \code{group.by}).
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. \code{TRUE}: simplifies
#'   accented letters and common symbols (curly quotes become straight
#'   quotes) and removes other non-ASCII characters (e.g. degree and micro
#'   signs) from the headers and text of \code{data} and \code{aru.combo}
#'   before anything else, so e.g. a latitude written with a degree sign is
#'   read as a number instead of being dropped as unreadable.
#' @param zero.remove (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Drop records where
#'   \code{longitude} and \code{latitude} are both \code{0} - what SM units
#'   log before they get a GPS fix - before summarizing.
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
#' @return Invisibly, a named list with two data frames, also assigned
#'   into the calling environment:
#'
#'   \code{coordinate.summary} - one row per location record, ordered by
#'   the \code{group.by} column then \code{$datetime.start}:
#'   \code{$aru.name} (or whichever column \code{group.by} names),
#'   \code{$datetime.start} and \code{$datetime.end} (earliest/latest record,
#'   character \code{"YYYY-MM-DD HH:MM:SS"} in the unit's own clock time),
#'   \code{$longitude}, \code{$latitude}, \code{$records} (number of records).
#'
#'   \code{coordinate.average} - one row per non-blank row of
#'   \code{aru.combo}: \code{$aru.names} (the set as written in
#'   \code{aru.combo}), \code{$longitude}, \code{$latitude} (median of the
#'   unique locations of the ARUs in that set).
#'
#' @details
#' \strong{Header check.} \code{data} must have the \code{group.by} column,
#' \code{date}, \code{time}, \code{longitude}, \code{latitude}; missing ones
#' stop the function with \code{"data is missing these headers: ..."}. A
#' record with a missing or unreadable coordinate, or whose
#' \code{date}/\code{time} can't be read, is dropped with a console NOTE (the
#' date/time NOTE shows an example value).
#'
#' \strong{Location records.} Records are sorted by ARU and date/time. A new
#' location record starts whenever (1) the ARU's \code{longitude}/
#' \code{latitude} differs from its previous record - so an ARU that moves
#' from A to B and back to A gets three records, not two - or (2) the gap
#' since its previous record is more than \code{gap.days}. Coordinates must
#' match exactly; any GPS jitter counts as a new location.
#'
#' \strong{Median location.} For each set, the median \code{longitude} and
#' the median \code{latitude} are taken separately over the \emph{unique}
#' ARU/\code{longitude}/\code{latitude} combinations of the ARUs in that set -
#' each distinct location counts once, however many records or location
#' records it has. An ARU with many distinct GPS fixes therefore pulls the
#' median toward itself more than an ARU with one.
#'
#' \strong{Unmatched names.} An \code{aru.combo} name not found in the
#' \code{group.by} column gives a warning naming the closest match (e.g.
#' \code{"NWSO1"} with a letter O vs \code{"NWS01"} with a zero) and is left
#' out of that set's median. A set with no matched names gets \code{NA}.
#'
#' \strong{Dates and times.} \code{$date} can be a \code{Date} or
#' \code{POSIXct} column or text as \code{YYYY-MM-DD}, \code{YYYY/MM/DD},
#' \code{M/D/YYYY} (US order, as Excel saves it), \code{M-D-YYYY} or
#' \code{YYYY-Mon-DD}; the first layout that reads every value is used, else
#' each value is read with the first layout that fits it. \code{$time} can be
#' text \code{HH:MM:SS} or \code{HH:MM}, an Excel time read by \code{readxl}
#' (\code{POSIXct} on 1899-12-31), an \code{hms}/\code{difftime} column, or an
#' Excel fraction of a day. Day-first dates (\code{D/M/YYYY}) aren't
#' supported, since they can't be told apart from US dates.
#'
#' @seealso \code{\link{batz.merge_sm.logfiles}}
#'
#' @examples
#' \dontrun{
#' data <- read.csv("norcross2.csv")
#' aru.combo <- read.csv("aru.combos.csv")
#' batz.summarize_aruloc.coordinates(data, aru.combo)
#' # coordinate.summary and coordinate.average are now in your workspace
#' }
#'
#' @export
batz.summarize_aruloc.coordinates <- function(data,
                                              aru.combo,
                                              gap.days    = 1,
                                              group.by    = "aru.name",
                                              strip.special = TRUE,
                                              zero.remove = TRUE,
                                              beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.summarize_aruloc.coordinates")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  group.by <- util_headers.name(group.by)
  if (!missing(aru.combo) && util_is.layered(aru.combo)) aru.combo <- util_df.layer(aru.combo, "aru.combo", "batz.summarize_aruloc.coordinates")
  if (!missing(aru.combo)) aru.combo <- util_headers.std(aru.combo)   # headings with "." or "_"

  if (!is.data.frame(data)) stop("data must be a data frame")
  if (!is.data.frame(aru.combo) || ncol(aru.combo) < 1) stop("aru.combo must be a data frame with at least one column")
  if (!is.character(group.by) || length(group.by) != 1 || !nzchar(group.by)) {
    stop("group.by must be one column name, e.g. \"aru.name\" or \"aru.label\"")
  }

  ## ---- special characters (per Josh, 2026-09-30) ---------------------------
  data      <- special.strip(data, strip.special)$df
  aru.combo <- special.strip(aru.combo, strip.special)$df

  ## ---- header check ------------------------------------------------------
  ## group.by (per Josh, 2026-09-30) names the ARU identifier column. Inside
  ## the function it is always worked on as aru.name; the output column is
  ## renamed back to group.by at the end.
  required <- c(group.by, "date", "time", "longitude", "latitude")
  ch <- canonicalize.headers(data, required)
  if (length(ch$missing) > 0) {
    stop("data is missing these headers: ", paste(ch$missing, collapse = ", "))
  }
  d <- ch$df[required]
  names(d)[1] <- "aru.name"
  d$aru.name  <- trimws(as.character(d$aru.name))
  d$longitude <- suppressWarnings(as.numeric(d$longitude))
  d$latitude  <- suppressWarnings(as.numeric(d$latitude))

  ## ---- clean ---------------------------------------------------------------
  bad.xy <- is.na(d$longitude) | is.na(d$latitude)
  if (any(bad.xy)) {
    cat("NOTE:", sum(bad.xy), "record(s) with a missing longitude/latitude dropped.\n")
    d <- d[!bad.xy, , drop = FALSE]
  }
  if (zero.remove) {
    zero <- d$longitude == 0 & d$latitude == 0
    if (any(zero)) {
      cat("NOTE:", sum(zero), "record(s) at 0,0 (no GPS fix) dropped.\n")
      d <- d[!zero, , drop = FALSE]
    }
  }
  d$datetime <- aruloc.parse.datetime(d$date, d$time)
  bad.dt <- is.na(d$datetime)
  if (any(bad.dt)) {
    i <- which(bad.dt)[1]
    cat("NOTE:", sum(bad.dt), "record(s) with an unreadable date/time dropped",
        paste0("(e.g. date = '", format(d$date[i]), "', time = '", format(d$time[i]), "').\n"))
    d <- d[!bad.dt, , drop = FALSE]
  }
  if (nrow(d) == 0) stop("no usable records left in data")

  ## ---- location records ----------------------------------------------------
  d <- d[order(d$aru.name, d$datetime), , drop = FALSE]
  n <- nrow(d)
  loc.key   <- paste(d$longitude, d$latitude)
  new.aru   <- c(TRUE, d$aru.name[-1] != d$aru.name[-n])
  new.loc   <- c(TRUE, loc.key[-1] != loc.key[-n])
  gap.secs  <- c(Inf, diff(as.numeric(d$datetime)))
  new.gap   <- gap.secs > gap.days * 86400
  d$loc.id  <- cumsum(new.aru | new.loc | new.gap)

  fmt <- function(x) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  first <- !duplicated(d$loc.id)
  last  <- !duplicated(d$loc.id, fromLast = TRUE)
  coordinate.summary <- data.frame(
    aru.name       = d$aru.name[first],
    datetime.start = fmt(d$datetime[first]),
    datetime.end   = fmt(d$datetime[last]),
    longitude      = d$longitude[first],
    latitude       = d$latitude[first],
    records        = as.integer(tabulate(d$loc.id)),
    stringsAsFactors = FALSE
  )
  rownames(coordinate.summary) <- NULL
  cat("coordinate.summary:", nrow(coordinate.summary), "location record(s) across",
      length(unique(d$aru.name)), "ARU(s).\n")

  ## ---- median location per set ----------------------------------------------
  sets <- trimws(as.character(aru.combo[[1]]))
  sets <- sets[!is.na(sets) & nzchar(sets)]
  unique.locs <- unique(d[c("aru.name", "longitude", "latitude")])
  aru.all <- unique(d$aru.name)

  med <- lapply(sets, function(s) {
    members <- trimws(strsplit(s, ";", fixed = TRUE)[[1]])
    members <- members[nzchar(members)]
    hit <- match(tolower(members), tolower(aru.all))
    if (any(is.na(hit))) {
      for (m in members[is.na(hit)]) {
        close <- aru.all[which.min(utils::adist(tolower(m), tolower(aru.all)))]
        warning("aru.combo name '", m, "' not found in data$", group.by, " (closest: '",
                close, "') - left out of set '", s, "'", call. = FALSE)
      }
    }
    locs <- unique.locs[unique.locs$aru.name %in% aru.all[hit[!is.na(hit)]], ]
    if (nrow(locs) == 0) return(c(NA_real_, NA_real_))
    c(stats::median(locs$longitude), stats::median(locs$latitude))
  })
  coordinate.average <- data.frame(
    aru.names = sets,
    longitude = vapply(med, `[`, numeric(1), 1),
    latitude  = vapply(med, `[`, numeric(1), 2),
    stringsAsFactors = FALSE
  )

  names(coordinate.summary)[1] <- group.by

  result <- list(coordinate.summary = coordinate.summary,
                 coordinate.average = coordinate.average)
  caller.env <- parent.frame()
  for (nm in names(result)) assign(nm, result[[nm]], envir = caller.env)
  invisible(result)
  })
}

#' Parse date + time columns into POSIXct (internal helper)
#'
#' Used by \code{batz.summarize_aruloc.coordinates()}. Accepts:
#' \itemize{
#'   \item date: a \code{Date}/\code{POSIXct} column, or text as
#'     \code{YYYY-MM-DD}, \code{YYYY/MM/DD}, \code{M/D/YYYY} (US order,
#'     as Excel writes it on a US machine), \code{M-D-YYYY} or
#'     \code{YYYY-Mon-DD} (raw SM log layout).
#'   \item time: text as \code{HH:MM:SS} or \code{HH:MM}; a
#'     \code{POSIXct} column (how \code{readxl} reads Excel times, dated
#'     1899-12-31); an \code{hms}/\code{difftime} column; or an Excel time
#'     fraction of a day (e.g. \code{0.8229}).
#' }
#' The first date layout that reads every non-blank value is used (else each
#' value is read with the first layout that fits it). Day-first
#' dates (\code{D/M/YYYY}) are not tried, since they can't be told apart
#' from US month-first dates.
#'
#' @keywords internal
#' @noRd
aruloc.parse.datetime <- function(date, time) {
  ## ---- date -> "YYYY-MM-DD" --------------------------------------------
  if (inherits(date, c("Date", "POSIXt"))) {
    date.txt <- format(as.Date(date), "%Y-%m-%d")
  } else {
    txt <- trimws(as.character(date))
    formats <- c("%Y-%m-%d", "%Y/%m/%d", "%m/%d/%Y", "%m-%d-%Y", "%Y-%b-%d")
    ok <- !is.na(txt) & nzchar(txt)
    date.txt <- rep(NA_character_, length(txt))
    for (f in formats) {
      parsed <- as.Date(txt, format = f)
      yr <- as.integer(format(parsed, "%Y"))
      if (all(!is.na(parsed[ok])) && all(yr[ok] > 1900)) {
        date.txt <- format(parsed, "%Y-%m-%d"); break
      }
    }
    if (all(is.na(date.txt))) {                 # no single layout fits: per value
      for (f in formats) {
        parsed <- as.Date(txt, format = f)
        fill <- is.na(date.txt) & !is.na(parsed) & as.integer(format(parsed, "%Y")) > 1900
        date.txt[fill] <- format(parsed[fill], "%Y-%m-%d")
      }
    }
  }
  ## ---- time -> seconds after midnight -----------------------------------
  if (inherits(time, "POSIXt")) {
    lt <- as.POSIXlt(time)
    secs <- lt$hour * 3600 + lt$min * 60 + floor(lt$sec)
  } else if (inherits(time, "difftime")) {
    secs <- as.numeric(time, units = "secs")
  } else if (is.numeric(time)) {
    secs <- round(ifelse(time >= 0 & time < 1, time * 86400, NA))
  } else {
    txt <- trimws(as.character(time))
    m <- regmatches(txt, regexec("^([0-9]{1,2}):([0-9]{2})(:([0-9]{2}))?", txt))
    secs <- vapply(m, function(p) {
      if (length(p) == 0) return(NA_real_)
      h <- as.numeric(p[2]); mi <- as.numeric(p[3])
      se <- if (nzchar(p[5])) as.numeric(p[5]) else 0
      if (h > 23 || mi > 59 || se > 59) NA_real_ else h * 3600 + mi * 60 + se
    }, numeric(1))
  }
  as.POSIXct(date.txt, tz = "UTC", format = "%Y-%m-%d") + secs
}
