#' Download Weather Underground data for every ARU in an ARU list
#'
#' Reads an ARU list (\verb{*arulist.csv}) the same way as
#' \code{\link{batz.generate_suntimes.arulist}}, and for each ARU picks the
#' nearest Weather Underground stations that record every
#' \code{weather.type} (or, with \code{weather.patched = TRUE}, that add data
#' the stations already picked are missing) at least every
#' \code{sample.interval_min} minutes, up to \code{station.max} stations
#' within \code{distance.max} km, and downloads their observations over the
#' ARU's dates. Data already downloaded for a previous ARU (same station and
#' dates) is not downloaded again.
#'
#' @inheritParams batz.generate_weatherstation.list
#' @param dir.load Character, default \code{getwd()}. Folder searched for
#'   files matching \code{load.pattern}. The function stops if no file is
#'   found.
#'   \code{dir.load} may be one folder or several (e.g. \code{c(wd.in, wd.out)});
#'   every folder must exist, and a file found more than once is read once.
#' @param load.pattern Character, default \code{"*arulist.csv"}. Wildcard
#'   (glob) file-name pattern of the ARU list(s). All matching files are
#'   stacked.
#' @param dir.sub Logical, default \code{FALSE}. \code{TRUE}: also search
#'   sub-folders of \code{dir.load}.
#' @param data \code{NULL} (default) or a data frame: an ARU list already in
#'   R (e.g. \code{data = aru.list}). When given, it is used instead of the
#'   files (\code{dir.load}, \code{load.pattern} and \code{dir.sub} are not
#'   used), with the same headers and checks.
#' @param strip.special Logical, default \code{TRUE}. Simplify or remove
#'   non-ASCII characters in each loaded file (as in
#'   \code{batz.generate_suntimes.arulist()}), so e.g. a latitude followed by
#'   a degree sign still reads as a number.
#' @param sunregion Logical, default \code{TRUE}. \code{TRUE}: the weather
#'   stations are found from \code{$sunregion} and its
#'   \code{$sunregion.latitude} / \code{$sunregion.longitude}. \code{FALSE}:
#'   from \code{$aru.name} and its \code{$latitude} / \code{$longitude}.
#' @param units Character, default \code{"metric"} (when not given). Weather
#'   Underground gives imperial units; metric columns are converted to the
#'   units Weather Underground itself uses for metric (°C, km/h, hPa, mm, km).
#'   \code{"metric"}: metric columns only. \code{"imperial"}: imperial only.
#'   \code{"both"}: each metric column with its imperial column next to it.
#'   \code{c("metric", "imperial")}: all the metric columns, then all the
#'   imperial ones (in the order given). Columns whose unit doesn't change
#'   (humidity, wind direction, UV, solar, condition) appear once. Column names
#'   follow \code{name.standard_suggested.metric} /
#'   \code{name.standard_suggested.imperial} in
#'   \code{wunderground_headers_20261104.csv} (see Value).
#' @param weather.type Character, default \code{c("Temperature", "Dew Point",
#'   "Humidity", "Wind", "Wind Speed", "Wind Gust", "Pressure", "Precip.",
#'   "UV", "Solar")}. The kinds of data required (wunderground.com table
#'   headers, matched ignoring case; \code{"Condition"} and
#'   \code{"Visibility"} - airports only - may also be used). A station that
#'   doesn't record all of them over the dates is not counted (unless
#'   \code{weather.patched = TRUE}). An unknown type stops the function.
#' @param weather.patched Logical, default \code{FALSE}. \code{TRUE}: a station
#'   counts when it adds data the stations already picked don't have - an hour
#'   (station local time) with no value yet for one of the
#'   \code{weather.type}s - even if it doesn't record every type. Use it to fill
#'   gaps from several stations.
#' @param date.start,date.end Character \code{"YYYY-MM-DD"} (or Date), default
#'   \code{NULL}: each ARU's dates come from the ARU list (Details, "Dates").
#'   When given, each replaces that date of the ARU list for every ARU (one
#'   can be given without the other). Dates after today: see Details,
#'   "Dates".
#' @param dir.save Character, default \code{getwd()}. Folder the Excel
#'   workbook is saved in (created if needed), named
#'   \verb{<project.name>_weatherdata_<YYYYMMDD>to<YYYYMMDD>_<YYYYMMDDHHMMSS>.xlsx}
#'   (the first and last date downloaded, then the time of the run;
#'   \verb{weatherdata_...} when \code{project.name} is blank). Tabs: see
#'   Value. It is saved also when no data was downloaded (the log says why).
#' @param save.auto Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param project.name Character, default \code{""}. Written in the
#'   \code{$project.name} column of \code{$weatherstation.data}, and first part of the file
#'   name (spaces become "-").
#' @param ... The old argument \code{save} is still read as \code{save.auto}
#'   (WARNING); when \code{save.auto} is also given, \code{save} is ignored.
#' @param beep.finished Logical, default \code{FALSE}. If \code{TRUE}, a sound
#'   is played when the function finishes: \code{beep.success},
#'   \code{beep.failure} or \code{beep.mixed} (needs the beepr package).
#' @param beep.success Sound played when everything was loaded / merged /
#'   processed with no problems. beepr sound number (1-11) or name, or the
#'   path to a .wav file. Default \code{4} ("complete").
#' @param beep.failure Sound played when the function stops with an error
#'   (for the plot functions, also when no plot is made). Default \code{9}
#'   ("wilhelm").
#' @param beep.mixed Sound played when the function finishes but some files,
#'   rows or plots had problems: an R warning, a \code{WARNING} line, or a
#'   \code{NOTE} that something was skipped, dropped, not read, not found,
#'   not made or missing. Default \code{6} ("ready").
#'
#' @return Invisibly, a list: \code{$weatherstation.list},
#'   \code{$weatherstation.data}, \code{$arulist}, \code{$settings},
#'   \code{$log} and \code{$file} (the workbook saved, or \code{NA}). The
#'   workbook has three tabs: \code{"Weatherdata"}
#'   (\code{$weatherstation.data}), \code{"settings"} (\code{$settings}: the
#'   ARU list as used (\code{$arulist}) with the columns \code{$sunregion}
#'   (TRUE/FALSE; \code{$sunregion_setting} when the ARU list has its own
#'   \code{$sunregion}), \code{$distance.max}, \code{$station.max},
#'   \code{$station.type}, \code{$query.max}, \code{$sample.interval_min},
#'   \code{$weather.type}, \code{$weather.patched}, \code{$date.start_weather}
#'   and \code{$date.end_weather} added; lists joined with ";"; the API key is
#'   never written) and \code{"log"} (\code{$log}: one row per ARU-list row -
#'   \code{$aru.name}, \code{$aru.label}, \code{$site} (the \code{$sunregion}
#'   or \code{$aru.name} the stations were found for), \code{$site.latitude},
#'   \code{$site.longitude}, \code{$date.start_weather},
#'   \code{$date.end_weather}, \code{$status} ("downloaded", "partial" when a
#'   \code{weather.type} or a day is missing, or "no data"),
#'   \code{$stations.picked} (code and km), \code{$stations.skipped} (code and
#'   reason), \code{$stations.found}, \code{$stations.multiple} ("yes" when the
#'   ARU needed data from more than one station because of missing data, else
#'   "no"), \code{$stations.multiple_detail} (each station after the first
#'   that filled missing hours: the hours it added per \code{weather.type}),
#'   \code{$data.reused} (stations whose data was already downloaded for a
#'   previous ARU, with the number of days reused), \code{$observations},
#'   \code{$record.first}, \code{$record.last}, \code{$days.no.data}
#'   (count), \code{$dates.no.data} (list), and one
#'   \verb{$hours.with.data_<weather.type>} column per \code{weather.type}:
#'   the percent of the hours of the ARU's dates with at least one value).
#'   \code{$weatherstation.list} - the stations picked, one block per
#'   location and dates, in the layout of
#'   \code{batz.generate_weatherstation.list()} with \code{$aru.name},
#'   \code{$aru.label}, \code{$date.start_weather} and
#'   \code{$date.end_weather} added after \code{$site} (\code{$station.total}
#'   counts only picked stations; \code{$sample.interval} is measured over
#'   the downloaded dates), and \code{$weatherstation.data} - their
#'   observations: \code{$project.name} (the \code{project.name}
#'   argument), \code{$aru.name} and \code{$aru.label} (every ARU the
#'   record was downloaded or reused for, separated by ";" - see Details),
#'   \code{$station.name}, \code{$station.code},
#'   \code{$station.area}, \code{$station.latitude}, \code{$station.longitude},
#'   then \code{$date.time} (station local time), \code{$date.time_utc} and one
#'   column per weather type (all 12 types, named for \code{units}), with the
#'   precipitation since the previous record after the precipitation column:
#'   \tabular{lll}{
#'   weather.type \tab metric \tab imperial \cr
#'   Temperature \tab \code{temperature.c} (°C) \tab \code{temperature.f} (°F) \cr
#'   Dew Point \tab \code{dewpoint.c} (°C) \tab \code{dewpoint.f} (°F) \cr
#'   Humidity \tab \code{humidity.percent} \tab (same) \cr
#'   Wind \tab \code{wind.direction.degrees} \tab (same) \cr
#'   Wind Speed \tab \code{wind.speed.kmh} (km/h) \tab \code{wind.speed.mph} (mph) \cr
#'   Wind Gust \tab \code{wind.gust.kmh} (km/h) \tab \code{wind.gust.mph} (mph) \cr
#'   Pressure \tab \code{pressure.hpa} (hPa = mbar) \tab \code{pressure.inhg} (inHg) \cr
#'   Precip. \tab \code{precipitation.mm} (mm) \tab \code{precipitation.in} (in) \cr
#'   (from Precip.) \tab \code{precipitation.mm_interval} (mm) \tab \code{precipitation.in_interval} (in) \cr
#'   UV \tab \code{uv.index} \tab (same) \cr
#'   Solar \tab \code{solar.radiation.wm2} (W/m2) \tab (same) \cr
#'   Condition \tab \code{condition} \tab (same) \cr
#'   Visibility \tab \code{visibility.km} (km) \tab \code{visibility.mi} (mi)
#'   }
#'   Visibility isn't in \code{wunderground_headers_20261104.csv}; its names
#'   follow the same pattern. \code{weather.type} uses the wunderground.com
#'   names (first column). The list is printed (without \code{$station.type}
#'   and \code{$station.id}), with the number of observations.
#'
#' @details
#' \strong{Loading.} Every file in \code{dir.load} matching
#' \code{load.pattern} is read as text with \code{special.read.csv()} (UTF-8
#' with a Latin-1 fallback), cleaned with \code{strip.special}, and all files
#' are stacked. With \code{data}, that data frame is used instead (read as
#' text and cleaned the same way). Headers are matched ignoring case and "." / "_" / spaces.
#' Required: \code{$aru.name}, plus \code{$sunregion},
#' \code{$sunregion.latitude}, \code{$sunregion.longitude}
#' (\code{sunregion = TRUE}) or \code{$latitude}, \code{$longitude}
#' (\code{sunregion = FALSE}), and the dates (below); a missing header stops
#' the function with "input file is missing these headers: ...".
#' \code{$aru.label} is optional (blank = \code{$aru.name}). Rows with no
#' usable coordinates or dates are left out (NOTE).
#'
#' \strong{Dates.} As in \code{batz.generate_suntimes.arulist()}: each row's
#' \code{$sunregion_date.start} to \code{$sunregion_date.end}, or, when
#' either is blank or absent, its \code{$date.start} to \code{$date.end}
#' (m/d/Y, Y-m-d or m/d/y). \code{date.start} / \code{date.end}, when
#' given, replace the start / end date of every row. Dates are then checked
#' against today:
#' \itemize{
#'   \item start and end both after today: "date.end (...) and date.start
#'     (...) are still in the future, can't run code." - the run stops when
#'     every row is, else those rows are left out (NOTE naming them);
#'   \item only the end after today: the end becomes today, and "date.end
#'     (...) are still in the future. Used current date for date.end (...)"
#'     is printed.
#' }
#'
#' \strong{Locations.} \code{sunregion = TRUE}: each row's stations are
#' found from its \code{$sunregion} at \code{$sunregion.latitude} /
#' \code{$sunregion.longitude} (\code{$site} = the sun region).
#' \code{sunregion = FALSE}: from its \code{$aru.name} at \code{$latitude}
#' / \code{$longitude} (\code{$site} = the ARU). A sun region with more than
#' one coordinate pair is named in a NOTE (each pair is looked up).
#'
#' \strong{Speed.} The unique \code{$latitude} / \code{$longitude} pairs (the
#' sun-region pairs with \code{sunregion = TRUE}) are listed first, and the
#' stations near each pair are looked up once. Rows with the same pair and
#' dates share one result. For each ARU, a station's data already downloaded
#' for a previous ARU is reused for the days it covers, and only the missing
#' days are downloaded; the current ARU is added to \code{$aru.name} and
#' \code{$aru.label} of those records (separated by ";", in the order of the
#' ARU list). Each record (station and date-time) is listed once in
#' \code{$weatherstation.data}. \code{$log$data.reused} names the stations
#' reused for each ARU.
#'
#' \strong{More than one station.} For each ARU, the picked stations are
#' taken in order (nearest first); a station after the first that adds an
#' hour (station local time) with no value yet for a \code{weather.type}
#' means the ARU needed data from more than one station because of missing
#' data. The log gives \code{$stations.multiple} = "yes" and, in
#' \code{$stations.multiple_detail}, each such station and the hours it
#' added per type (e.g. \code{"KMEPORTL12: 14 hour(s) (Solar 14, UV 9)"});
#' a NOTE names these ARUs.
#'
#' \strong{Which stations count.} Stations are tried nearest first. A quick
#' check of the station's current data types (see
#' \code{batz.generate_weatherstation.list()}) skips one that clearly lacks a
#' \code{weather.type} (with \code{weather.patched = TRUE}: lacks all of them),
#' is not reporting, or records less often than \code{sample.interval_min}.
#' The rest are downloaded and checked over the ARU's dates: a type counts
#' when it has at least one value, and the average minutes between records
#' over the dates (\code{$sample.interval}) must be at most
#' \code{sample.interval_min}. Each skipped station is listed in a NOTE with
#' the reason, and a NOTE is printed when fewer than \code{station.max}
#' stations were found. Airports have no Solar (and seldom UV), so with the
#' default \code{weather.type} only personal weather stations qualify.
#'
#' \strong{Patching.} With \code{weather.patched = TRUE}, a station is picked
#' only if it adds at least one new (hour, type) pair. Once every hour of the
#' dates has every \code{weather.type}, no more stations are tried.
#'
#' \strong{What is downloaded.} Personal weather stations: every observation
#' (usually 5-minute) from the wunderground.com history, one API call per
#' station per day - for a PWS, Temperature/Dew Point/Humidity/Wind
#' (direction)/Wind Speed are the period averages, Wind Gust/UV/Solar the
#' period highs, Pressure the period high and Precip. the day's running total.
#' Airports: every reported observation (usually hourly), one call per station
#' per 31 days; Precip. is the hourly amount.
#'
#' \strong{Precipitation per record.} \code{$precipitation.mm_interval} (and
#' \code{$precipitation.in_interval}) is the precipitation since the
#' station's previous record. For a personal weather station it is the
#' running total minus the previous record's total on the same local date
#' (the first record of a date keeps its total; a drop in the total gives 0).
#' For an airport it is the reported hourly amount. Every API call is spaced 2
#' seconds apart, so a month for 10 stations takes about 10 minutes per
#' location; data already downloaded is not downloaded again.
#'
#' @seealso \code{\link{batz.generate_weatherstation.list}},
#'   \code{\link{batz.generate_suntimes.arulist}}
#'
#' @examples
#' \dontrun{
#' Sys.setenv(WU_API_KEY = "<key>")
#' w <- batz.generate_weatherunderground.arulist(dir.load = "C:/data/arulists",
#'                                               sunregion = TRUE, station.max = 3)
#' w$weatherstation.list
#' head(w$weatherstation.data)
#' w$log[, c("aru.name", "status", "stations.multiple", "data.reused")]
#' }
#'
#' @export
batz.generate_weatherunderground.arulist <- function(dir.load = getwd(),
                                                     load.pattern = "*arulist.csv",
                                                     dir.sub = FALSE,
                                                     data = NULL,
                                                     strip.special = TRUE,
                                                     sunregion = TRUE,
                                                     distance.max = 50,
                                                     station.max = 10,
                                                     station.type = c("pws", "airport"),
                                                     api.key = Sys.getenv("WU_API_KEY"),
                                                     query.max = 60,
                                                     sample.interval_min = 60,
                                                     units = c("metric", "imperial", "both"),
                                                     weather.type = c("Temperature", "Dew Point", "Humidity", "Wind", "Wind Speed",
                                                                      "Wind Gust", "Pressure", "Precip.", "UV", "Solar"),
                                                     weather.patched = FALSE,
                                                     date.start = NULL,
                                                     date.end = NULL,
                                                     dir.save = getwd(), save.auto = TRUE,
                                                     project.name = "", ...,
                                                     beep.finished = FALSE,
                                                     beep.success = 4,
                                                     beep.failure = 9,
                                                     beep.mixed = 6) {
  util_beep_run(beep.finished, beep.success, beep.failure, beep.mixed, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.generate_weatherunderground.arulist"
  dots <- list(...)
  if ("save" %in% c(names(sys.call()), names(dots))) {    # old argument, replaced by save.auto
    old <- if ("save" %in% names(dots)) dots$save else save.auto   # R matches save = to save.auto when save.auto isn't given
    cat("WARNING: ", FN, " - argument 'save' has been replaced by save.auto",
        if ("save" %in% names(dots)) " - save ignored, save.auto used" else sprintf(" - used as save.auto = %s", format(old)), ".\n", sep = "")
    dots$save <- NULL
  }
  if (length(dots)) stop(FN, ": unknown argument(s): ", paste(names(dots), collapse = ", "), call. = FALSE)
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"
  if (missing(units)) units <- "metric"
  units <- unique(match.arg(units, c("metric", "imperial", "both"), several.ok = TRUE))
  if ("both" %in% units) units <- "both"
  types.all <- c("Temperature", "Dew Point", "Humidity", "Wind", "Wind Speed", "Wind Gust", "Pressure",
                 "Precip.", "UV", "Solar", "Condition", "Visibility")
  wt <- types.all[match(tolower(trimws(weather.type)), tolower(types.all))]
  if (length(weather.type) == 0 || anyNA(wt)) stop(FN, ": unknown weather.type: ",
    paste(weather.type[is.na(wt)], collapse = ", "), " - use any of: ", paste(types.all, collapse = ", "), call. = FALSE)
  weather.type <- unique(wt)
  ## date.start / date.end: NULL = the ARU list's dates; "YYYY-MM-DD" = used for every ARU
  rd <- function(x, nm) {
    if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(as.character(x[1])))) return(NULL)
    v <- tryCatch(as.Date(x[1]), error = function(e) NA)
    if (is.na(v)) stop(FN, ": ", nm, ' must be "YYYY-MM-DD" (or NULL to use the ARU list\'s dates).', call. = FALSE)
    v
  }
  a0 <- rd(date.start, "date.start"); a1 <- rd(date.end, "date.end")
  if (!is.null(a0) && !is.null(a1) && a1 < a0) stop(FN, ": date.end is before date.start.", call. = FALSE)

  ## ---- ARU list, read as in batz.generate_suntimes.arulist() ---------------------
  al <- wu.read.arulist(dir.load, load.pattern, dir.sub, strip.special, isTRUE(sunregion), a0, a1, FN, data = data)
  chk <- wu.check.inputs(al[c("site", "site.latitude", "site.longitude")], distance.max, station.max, station.type,
                         api.key, FN, sample.interval_min)
  d.all0 <- min(al$date.start_weather); d.all1 <- max(al$date.end_weather)
  cat(sprintf("%s: %d ARU-list row(s), %s to %s; stations found from %s; stations must record: %s%s\n", FN, nrow(al),
              d.all0, d.all1, if (isTRUE(sunregion)) "$sunregion / $sunregion.latitude / $sunregion.longitude" else
                "$aru.name / $latitude / $longitude", paste(weather.type, collapse = ", "),
              if (isTRUE(weather.patched)) " (patched from several stations)" else ""))

  ## ---- 1. the unique latitude / longitude pairs: stations looked up once each ----
  al$xy <- sprintf("%.8f|%.8f", chk$lat, chk$lon)
  xy <- unique(al$xy)
  cat(sprintf("  %d unique latitude / longitude pair(s).\n", length(xy)))
  cand.cache <- list()
  for (k in xy) {
    i <- which(al$xy == k)
    cand.cache[[k]] <- wu.candidates(chk$lat[i[1]], chk$lon[i[1]], chk$station.type, max(chk$distance),
                                     if (is.finite(station.max)) station.max * 5 else Inf, api.key, query.max,
                                     paste(unique(al$site[i]), collapse = ";"))
  }

  ## ---- 2. one job per pair + dates; rows with the same pair and dates share it ---
  al$job <- match(paste(al$xy, al$date.start_weather, al$date.end_weather),
                  unique(paste(al$xy, al$date.start_weather, al$date.end_weather)))
  info.cache <- new.env(); data.cache <- new.env()
  jobs <- list(); obs <- list()
  for (jb in unique(al$job)) {
    r <- which(al$job == jb); i <- r[1]
    site <- al$site[i]; d0 <- al$date.start_weather[i]; d1 <- al$date.end_weather[i]
    tag <- sprintf("%s [%s] %s to %s", site, paste(unique(al$aru.name[r]), collapse = ";"), d0, d1)
    cand <- cand.cache[[al$xy[i]]]
    picked <- integer(0); skipped <- character(0); covered <- character(0); all.cells <- NULL; full <- FALSE
    dl <- list(); reused <- character(0)
    for (k in seq_len(nrow(cand))) {
      if (length(picked) >= station.max) break
      if (!is.null(all.cells) && length(setdiff(all.cells, covered)) == 0) {
        cat(sprintf("  %s: every hour already has every weather.type - no more stations needed.\n", tag)); full <- TRUE; break
      }
      s <- wu.add.info(cand[k, , drop = FALSE], api.key, info.cache)
      cand[k, names(s)] <- s[1, ]
      slow <- wu.too.slow(s$sample.interval, sample.interval_min)
      if (!is.na(slow)) { skipped <- c(skipped, sprintf("%s (%s)", s$station.code, slow)); next }
      has.now <- trimws(strsplit(s$station.datatypes, ";")[[1]])
      lacks <- setdiff(weather.type, has.now)
      if (identical(s$station.datatypes, "not reporting") ||
          (!isTRUE(weather.patched) && length(lacks) > 0) || (isTRUE(weather.patched) && length(lacks) == length(weather.type))) {
        skipped <- c(skipped, sprintf("%s (%s)", s$station.code,
                                      if (identical(s$station.datatypes, "not reporting")) "not reporting" else paste("no", paste(lacks, collapse = ", "))))
        next
      }
      g <- wu.cached(s, d0, d1, api.key, data.cache)              # only days not downloaded before
      if (g$days.reused > 0) reused <- c(reused, sprintf("%s (%d of %d day(s))", s$station.code, g$days.reused, g$days.reused + g$days.downloaded))
      d <- g$d
      if (is.null(d) || nrow(d) == 0) { skipped <- c(skipped, sprintf("%s (no data for the dates)", s$station.code)); next }
      si <- wu.mean.gap(as.numeric(as.POSIXct(d$date.time_utc, tz = "UTC")))
      cand$sample.interval[k] <- si
      slow <- wu.too.slow(si, sample.interval_min)
      if (!is.na(slow)) { skipped <- c(skipped, sprintf("%s (%s over the dates)", s$station.code, slow)); next }
      present <- weather.type[vapply(weather.type, function(t) t %in% names(d) && any(!is.na(d[[t]])), logical(1))]
      if (!isTRUE(weather.patched)) {
        if (length(present) < length(weather.type)) {
          skipped <- c(skipped, sprintf("%s (no %s for the dates)", s$station.code, paste(setdiff(weather.type, present), collapse = ", ")))
          next
        }
      } else {
        if (is.null(all.cells)) {                           # every hour of the dates
          h <- as.vector(outer(sprintf("%02d", 0:23), format(seq(d0, d1, by = "day")), function(x, y) paste(y, x)))
          all.cells <- as.vector(outer(h, weather.type, paste))
        }
        new <- setdiff(wu.cells(d, weather.type), covered)
        if (length(new) == 0) { skipped <- c(skipped, sprintf("%s (adds no new hours)", s$station.code)); next }
        covered <- c(covered, new)
      }
      picked <- c(picked, k)
      d <- wu.precip.interval(d, s$station.type)
      dl[[length(dl) + 1]] <- data.frame(station.name = s$station.name, station.code = s$station.code,
                                         station.area = s$station.area, station.latitude = s$station.latitude,
                                         station.longitude = s$station.longitude, d, check.names = FALSE,
                                         stringsAsFactors = FALSE)
      cat(sprintf("  %s: picked %s, %.1f km (%d observations%s)\n", tag, s$station.code, s$station.distance, nrow(d),
                  if (g$days.reused > 0) sprintf("; %d day(s) already downloaded", g$days.reused) else ""))
    }
    if (length(skipped) > 0) cat(sprintf("NOTE: %s - %d station(s) not counted: %s\n", tag, length(skipped), paste(skipped, collapse = "; ")))
    if (!full && length(picked) < station.max && is.finite(station.max))
      cat(sprintf("NOTE: %s - only %d of station.max = %d suitable station(s) found within %s km.\n",
                  tag, length(picked), station.max, max(chk$distance)))
    multi <- wu.multiple(dl, weather.type)                        # stations after the first that filled missing hours
    wl <- wu.rows(site, chk$lat[i], chk$lon[i], cand[picked, , drop = FALSE], chk$distance)
    wl <- cbind(wl[1], aru.name = paste(unique(al$aru.name[r]), collapse = ";"),
                aru.label = paste(unique(al$aru.label[r]), collapse = ";"),
                date.start_weather = format(d0), date.end_weather = format(d1), wl[-1], stringsAsFactors = FALSE)
    jobs[[jb]] <- list(list = wl,
                       log = data.frame(stations.picked = paste(sprintf("%s (%.1f km)", cand$station.code[picked], cand$station.distance[picked]), collapse = "; "),
                                        stations.skipped = paste(skipped, collapse = "; "), stations.found = nrow(cand),
                                        stations.multiple = if (nzchar(multi)) "yes" else "no", stations.multiple_detail = multi,
                                        data.reused = paste(reused, collapse = "; "), stringsAsFactors = FALSE),
                       cover = wu.coverage.job(dl, weather.type, d0, d1))
    for (x in dl) { x$.job <- jb; obs[[length(obs) + 1]] <- x }
  }

  ## ---- 3. one record per station and date-time, with every ARU it was used for ----
  wd <- wu.aru.records(obs, al)
  wd <- wu.units(wd, units)
  if (nrow(wd)) {
    pjv <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1])) "" else trimws(as.character(project.name[1]))
    wd <- cbind(project.name = pjv, wd, stringsAsFactors = FALSE)
  }
  rownames(wd) <- NULL
  wl <- do.call(rbind, lapply(jobs, `[[`, "list")); rownames(wl) <- NULL

  ## ---- 4. log: one row per ARU-list row ---------------------------------------------
  lg <- data.frame(aru.name = al$aru.name, aru.label = al$aru.label, site = al$site,
                   site.latitude = chk$lat, site.longitude = chk$lon,
                   date.start_weather = format(al$date.start_weather), date.end_weather = format(al$date.end_weather),
                   stringsAsFactors = FALSE)
  lg <- cbind(lg, do.call(rbind, lapply(al$job, function(j) jobs[[j]]$log)), do.call(rbind, lapply(al$job, function(j) jobs[[j]]$cover)))
  ## a row sharing its job with an earlier row reuses all of that row's data
  first <- !duplicated(al$job)
  for (q in which(!first)) {
    p <- which(al$job == al$job[q])[1]
    lg$data.reused[q] <- paste0("all - same location and dates as ", al$aru.name[p], " (row ", p, ")")
  }
  hcols <- grep("^hours.with.data_", names(lg), value = TRUE)
  lg$status <- ifelse(lg$observations == 0, "no data",
                      ifelse(lg$days.no.data > 0 | apply(lg[hcols], 1, function(v) any(v == 0)), "partial", "downloaded"))
  lg <- lg[c("aru.name", "aru.label", "site", "site.latitude", "site.longitude", "date.start_weather", "date.end_weather",
             "status", "stations.picked", "stations.skipped", "stations.found", "stations.multiple", "stations.multiple_detail",
             "data.reused", "observations", "record.first", "record.last", "days.no.data", "dates.no.data", hcols)]
  rownames(lg) <- NULL
  mm <- lg$stations.multiple == "yes"
  if (any(mm)) cat(sprintf("NOTE: %s - %d ARU(s) needed data from more than one station because of missing data (log $stations.multiple): %s\n",
                           FN, sum(mm), paste(unique(lg$aru.name[mm]), collapse = ", ")))

  ## ---- 5. settings: the ARU list as used, with the run's settings -------------------
  arulist <- al[setdiff(names(al), c("site", "site.latitude", "site.longitude", "date.start_weather", "date.end_weather", "xy", "job"))]
  st <- arulist
  extra <- list(sunregion = isTRUE(sunregion), distance.max = paste(distance.max, collapse = ";"), station.max = station.max,
                station.type = paste(chk$station.type, collapse = ";"), query.max = query.max, sample.interval_min = sample.interval_min,
                weather.type = paste(weather.type, collapse = ";"), weather.patched = isTRUE(weather.patched),
                date.start_weather = format(al$date.start_weather), date.end_weather = format(al$date.end_weather))
  if ("sunregion" %in% names(st)) names(extra)[1] <- "sunregion_setting"    # the ARU list's own $sunregion is kept as is
  for (k in names(extra)) st[[k]] <- extra[[k]]

  print(wl[, setdiff(names(wl), c("station.type", "station.id"))], row.names = FALSE)
  cat(sprintf("weatherstation.data: %d observation(s) from %d station(s).\n", nrow(wd), length(unique(wd$station.code))))
  if (nrow(wd) == 0) cat("NOTE: ", FN, " - no weather data downloaded - see the log tab.\n", sep = "")
  print(lg[c("aru.name", "site", "status", "observations", "days.no.data", "stations.multiple")], row.names = FALSE)
  pj <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1]) || !nzchar(trimws(project.name[1]))) "" else
    paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(project.name[1]))), "_")
  file <- NA_character_
  if (!is.null(dir.save)) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    file <- file.path(dir.save, sprintf("%sweatherdata_%sto%s_%s.xlsx", pj, format(d.all0, "%Y%m%d"), format(d.all1, "%Y%m%d"),
                                        format(Sys.time(), "%Y%m%d%H%M%S")))
    tabs <- list(Weatherdata = wd, settings = st, log = lg)
    file <- sv$out(tabs, file, function(.f) {
      wb <- openxlsx::createWorkbook()
      for (tb in names(tabs)) {
        openxlsx::addWorksheet(wb, tb)
        openxlsx::writeData(wb, tb, tabs[[tb]], headerStyle = openxlsx::createStyle(textDecoration = "bold"))
        openxlsx::freezePane(wb, tb, firstRow = TRUE)
      }
      openxlsx::saveWorkbook(wb, .f, overwrite = TRUE)
    })
  }
  invisible(list(weatherstation.list = wl, weatherstation.data = wd, arulist = arulist, settings = st, log = lg, file = file))
  })
}

#' Read the ARU list(s) as batz.generate_suntimes.arulist() does (internal)
#'
#' Stacks every file matching \code{load.pattern}, read with
#' \code{special.read.csv()} and cleaned with \code{special.strip()}, and
#' checks the headers. Adds \code{$site}, \code{$site.latitude},
#' \code{$site.longitude} (the sun region or the ARU, per \code{sunregion})
#' and \code{$date.start_weather} / \code{$date.end_weather} (Date:
#' \code{$sunregion_date.start/end}, else \code{$date.start/end}, or
#' \code{a0} / \code{a1} when given). Rows without coordinates or dates are
#' dropped (NOTE).
#' @noRd
wu.read.arulist <- function(dir.load, load.pattern, dir.sub, strip.special, sunregion, a0, a1, FN, data = NULL) {
  clean <- function(df) {                                     # text columns, special characters stripped
    df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
    df[] <- lapply(df, function(v) if (inherits(v, "Date")) format(v, "%Y-%m-%d") else as.character(v))
    s <- special.strip(df, strip.special)
    df <- s$df
    for (h in s$headers) df[[h]] <- as.character(df[[h]])
    df
  }
  if (!is.null(data)) {                                       # an ARU list already in R
    if (!is.data.frame(data) || !nrow(data)) stop(FN, ": data must be a data frame (an ARU list) with rows.", call. = FALSE)
    al <- clean(data)
  } else {
    rx <- paste(vapply(load.pattern, utils::glob2rx, character(1)), collapse = "|")
    f <- util_files.list(dir.load, pattern = rx, dir.sub = dir.sub, ignore.case = FALSE, FN = FN)
    if (length(f) == 0) {
      stop("No files matching load.pattern (\"", paste(load.pattern, collapse = "\", \""),
           "\") were found in dir.load (\"", util_dir.label(dir.load), "\"). Check that dir.load points ",
           "to the folder containing your *arulist.csv file.", call. = FALSE)
    }
    al <- do.call(rbind, lapply(f, function(x) clean(special.read.csv(x, stringsAsFactors = FALSE, colClasses = "character"))))
  }
  loc.h <- if (sunregion) c("sunregion", "sunregion.latitude", "sunregion.longitude") else c("latitude", "longitude")
  canon <- canonicalize.headers(al, c("aru.name", loc.h))
  if (length(canon$missing) > 0) stop(if (is.null(data)) "input file" else "data", " is missing these headers: ", paste(canon$missing, collapse = ", "),
                                      if (sunregion) " (sunregion = TRUE)" else " (sunregion = FALSE)", call. = FALSE)
  opt <- c("aru.label", "latitude", "longitude", "sunregion", "sunregion.latitude", "sunregion.longitude",
           "date.start", "date.end", "sunregion_date.start", "sunregion_date.end")
  al <- canonicalize.headers(canon$df, opt)$df
  for (h in opt) if (!h %in% names(al)) al[[h]] <- rep("", nrow(al))
  for (h in names(al)) { v <- as.character(al[[h]]); v[is.na(v)] <- ""; al[[h]] <- trimws(v) }
  al$aru.label[!nzchar(al$aru.label)] <- al$aru.name[!nzchar(al$aru.label)]
  ## location
  al$site <- if (sunregion) al$sunregion else al$aru.name
  al$site.latitude  <- suppressWarnings(as.numeric(if (sunregion) al$sunregion.latitude else al$latitude))
  al$site.longitude <- suppressWarnings(as.numeric(if (sunregion) al$sunregion.longitude else al$longitude))
  ## dates: $sunregion_date.start/end, else $date.start/end (as in batz.generate_suntimes.arulist)
  rs <- wu.parse.date(al$sunregion_date.start); re <- wu.parse.date(al$sunregion_date.end)
  use.r <- !is.na(rs) & !is.na(re)
  al$date.start_weather <- wu.parse.date(al$date.start); al$date.end_weather <- wu.parse.date(al$date.end)
  al$date.start_weather[use.r] <- rs[use.r]; al$date.end_weather[use.r] <- re[use.r]
  ## date.start / date.end, when given, replace the ARU list's dates (each on its own)
  if (!is.null(a0)) al$date.start_weather <- rep(a0, nrow(al))
  if (!is.null(a1)) al$date.end_weather <- rep(a1, nrow(al))
  no.site <- !nzchar(al$site) | is.na(al$site.latitude) | is.na(al$site.longitude)
  if (any(no.site)) cat(sprintf("NOTE: %s - %d row(s) left out - no %s: %s\n", FN, sum(no.site),
                                if (sunregion) "$sunregion / $sunregion.latitude / $sunregion.longitude" else "$latitude / $longitude",
                                paste(al$aru.name[no.site], collapse = ", ")))
  no.date <- !no.site & (is.na(al$date.start_weather) | is.na(al$date.end_weather) | al$date.end_weather < al$date.start_weather)
  if (any(no.date)) cat(sprintf("NOTE: %s - %d row(s) left out - no usable date range: %s\n", FN, sum(no.date),
                                paste(al$aru.name[no.date], collapse = ", ")))
  al <- al[!no.site & !no.date, , drop = FALSE]
  rownames(al) <- NULL
  if (nrow(al) == 0) stop(FN, ": no ARU-list rows with coordinates and dates - nothing to download.", call. = FALSE)
  al <- wu.future.dates(al, FN)
  if (sunregion) {
    pr <- unique(al[c("site", "site.latitude", "site.longitude")])
    two <- unique(pr$site[duplicated(pr$site)])
    if (length(two)) cat(sprintf("NOTE: %s - sun region(s) with more than one $sunregion.latitude / $sunregion.longitude pair (each pair is looked up): %s\n",
                                 FN, paste(two, collapse = ", ")))
  }
  al
}

#' Dates that have not happened yet (internal)
#'
#' Rows whose \code{$date.start_weather} and \code{$date.end_weather} are
#' both after today: "date.end and date.start are still in the future, can't
#' run code." - the run stops when every row is, else those rows are left
#' out. Rows whose \code{$date.end_weather} only is after today: set to
#' today, "date.end are still in the future. Used current date for date.end".
#' @noRd
wu.future.dates <- function(al, FN, today = Sys.Date()) {
  fut <- al$date.start_weather > today
  if (any(fut)) {
    msg <- sprintf("date.end (%s) and date.start (%s) are still in the future, can't run code.",
                   paste(unique(format(al$date.end_weather[fut])), collapse = ", "),
                   paste(unique(format(al$date.start_weather[fut])), collapse = ", "))
    if (all(fut)) stop(msg, call. = FALSE)
    cat(sprintf("NOTE: %s - %s %d row(s) left out: %s\n", FN, msg, sum(fut), paste(al$aru.name[fut], collapse = ", ")))
    al <- al[!fut, , drop = FALSE]; rownames(al) <- NULL
  }
  late <- al$date.end_weather > today
  if (any(late)) {
    cat(sprintf("date.end (%s) are still in the future. Used current date for date.end (%s)%s\n",
                paste(unique(format(al$date.end_weather[late])), collapse = ", "), format(today),
                if (all(late)) "" else paste0(": ", paste(al$aru.name[late], collapse = ", "))))
    al$date.end_weather[late] <- today
  }
  al
}

#' Dates m/d/Y, Y-m-d or m/d/y (as batz.generate_suntimes.arulist reads them) (internal)
#' @noRd
wu.parse.date <- function(x) {
  x <- trimws(as.character(x)); x[is.na(x)] <- ""
  out <- as.Date(rep(NA_character_, length(x)))
  for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y")) {
    still <- is.na(out) & nzchar(x)
    if (!any(still)) break
    out[still] <- as.Date(x[still], format = fmt)
  }
  out
}

#' A station's records for d0 to d1, downloading only the days not downloaded before (internal)
#'
#' \code{cache[[station.id]]} keeps \code{$days} (local dates already
#' asked for, with or without data) and \code{$d} (the records). Missing days
#' are downloaded in runs of consecutive days.
#' @return list(d = records of the dates (NULL if none), days.reused, days.downloaded)
#' @noRd
wu.cached <- function(s, d0, d1, api.key, cache) {
  id <- s$station.id
  e <- cache[[id]]
  if (is.null(e)) e <- list(days = character(0), d = NULL)
  need <- format(seq(d0, d1, by = "day"))
  miss <- setdiff(need, e$days)
  if (length(miss)) {
    md <- as.Date(miss)
    for (run in split(md, cumsum(c(1, diff(md) != 1)))) {
      x <- wu.download(id, s$station.type, s$station.country, s$station.tz, min(run), max(run), api.key)
      if (!is.null(x) && nrow(x)) e$d <- if (is.null(e$d)) x else rbind(e$d, x)
    }
    if (!is.null(e$d)) e$d <- e$d[!duplicated(e$d$date.time_utc), , drop = FALSE]
    e$days <- c(e$days, miss)
    cache[[id]] <- e
  }
  d <- e$d
  if (!is.null(d)) {
    d <- d[substr(d$date.time, 1, 10) %in% need, , drop = FALSE]
    d <- d[order(d$date.time_utc), , drop = FALSE]; rownames(d) <- NULL
  }
  list(d = d, days.reused = length(need) - length(miss), days.downloaded = length(miss))
}

#' (local hour, weather.type) pairs with a value (internal)
#' @noRd
wu.cells <- function(d, weather.type) {
  hr <- substr(d$date.time, 1, 13)
  unique(unlist(lapply(intersect(weather.type, names(d)), function(t) paste(hr[!is.na(d[[t]])], t))))
}

#' Stations after the first that filled hours the ones before had no value for (internal)
#'
#' @param dl One ARU's picked stations' records, in the order picked.
#' @return Text, e.g. "KXYZ1: 14 hour(s) (Solar 14, UV 9)", several joined
#'   with "; "; "" when the first station had every hour or only one
#'   station was picked.
#' @noRd
wu.multiple <- function(dl, weather.type) {
  if (length(dl) < 2) return("")
  covered <- wu.cells(dl[[1]], weather.type); out <- character(0)
  for (x in dl[-1]) {
    new <- setdiff(wu.cells(x, weather.type), covered)
    if (!length(new)) next
    covered <- c(covered, new)
    tp <- sub("^\\S+ \\S+ ", "", new)                     # "YYYY-MM-DD HH <type>" -> type
    n <- table(factor(tp, levels = weather.type)); n <- n[n > 0]
    out <- c(out, sprintf("%s: %d hour(s) (%s)", x$station.code[1], length(unique(sub("^(\\S+ \\S+) .*$", "\\1", new))),
                          paste(names(n), n, collapse = ", ")))
  }
  paste(out, collapse = "; ")
}

#' Days and hours with data for one ARU's dates (internal)
#'
#' From the ARU's picked stations' records: observations, first and last
#' record, the dates from d0 to d1 with no record, and per weather.type the
#' percent of hours with at least one value.
#' @noRd
wu.coverage.job <- function(dl, weather.type, d0, d1) {
  all.d <- format(seq(d0, d1, by = "day")); n.h <- length(all.d) * 24
  d <- if (length(dl)) do.call(rbind, lapply(dl, function(o) o[c("date.time", intersect(weather.type, names(o)))])) else NULL
  out <- data.frame(observations = if (is.null(d)) 0L else nrow(d),
                    record.first = if (is.null(d)) NA_character_ else min(d$date.time),
                    record.last = if (is.null(d)) NA_character_ else max(d$date.time), stringsAsFactors = FALSE)
  miss <- setdiff(all.d, if (is.null(d)) character(0) else unique(substr(d$date.time, 1, 10)))
  out$days.no.data <- length(miss)
  out$dates.no.data <- paste(miss, collapse = ";")
  for (t in weather.type) {
    h <- if (is.null(d) || !t %in% names(d)) character(0) else unique(substr(d$date.time[!is.na(d[[t]])], 1, 13))
    out[[paste0("hours.with.data_", gsub("[^A-Za-z]", "", t))]] <- round(100 * length(h) / n.h, 1)
  }
  out
}

#' One record per station and date-time, with every ARU it was used for (internal)
#'
#' Records (\code{$.job} = the job they were picked for) with the same
#' \code{$station.code}, \code{$date.time} and \code{$date.time_utc} are kept
#' once; \code{$aru.name} and \code{$aru.label} list the ARUs of every job
#' that used the record, separated by ";", in the order of the ARU list.
#' @noRd
wu.aru.records <- function(obs, al) {
  if (!length(obs)) return(data.frame())
  wd <- do.call(rbind, obs)
  k <- paste(wd$station.code, wd$date.time, wd$date.time_utc, sep = "|")
  f <- factor(k, levels = unique(k))
  job.rows <- split(seq_len(nrow(al)), al$job)                 # ARU-list rows of each job
  jobs.of <- split(wd$.job, f)
  sets <- vapply(jobs.of, function(j) paste(sort(unique(j)), collapse = ","), "")   # same job set -> same ARUs
  lab <- function(col) {
    u <- unique(sets)
    m <- vapply(u, function(s) {
      rows <- sort(unique(unlist(job.rows[strsplit(s, ",", fixed = TRUE)[[1]]])))
      paste(unique(al[[col]][rows]), collapse = ";")
    }, "")
    unname(m[match(sets, u)])
  }
  keep <- !duplicated(k)
  out <- wd[keep, setdiff(names(wd), ".job"), drop = FALSE]
  out <- cbind(aru.name = lab("aru.name"), aru.label = lab("aru.label"), out, stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

#' Download one station's observations, d0 to d1, as wunderground.com headers (internal)
#' @noRd
wu.download <- function(id, type, country, tz, d0, d1, api.key) {
  col <- function(x, n) if (is.null(x)) rep(NA, n) else x
  days <- seq(d0, d1, by = "day")
  if (identical(type, "pws")) {
    parts <- list()
    for (dy in as.list(days)) {
      j <- wu.fetch(sprintf("https://api.weather.com/v2/pws/history/all?stationId=%s&format=json&units=e&numericPrecision=decimal&date=%s&apiKey=%s",
                            utils::URLencode(id, reserved = TRUE), format(dy, "%Y%m%d"), api.key))
      o <- j$observations
      if (is.null(o) || NROW(o) == 0) next
      n <- NROW(o); im <- o$imperial
      parts[[length(parts) + 1]] <- data.frame(
        date.time = sub("T", " ", substr(as.character(o$obsTimeLocal), 1, 19)),
        date.time_utc = sub("T", " ", substr(as.character(o$obsTimeUtc), 1, 19)),
        Temperature = col(im$tempAvg, n), `Dew Point` = col(im$dewptAvg, n), Humidity = col(o$humidityAvg, n),
        Wind = col(o$winddirAvg, n), `Wind Speed` = col(im$windspeedAvg, n), `Wind Gust` = col(im$windgustHigh, n),
        Pressure = col(im$pressureMax, n), `Precip.` = col(im$precipTotal, n), UV = col(o$uvHigh, n),
        Solar = col(o$solarRadiationHigh, n), Condition = NA_character_, Visibility = NA_real_,
        check.names = FALSE, stringsAsFactors = FALSE)
    }
    return(if (length(parts) > 0) do.call(rbind, parts) else NULL)
  }
  if (is.na(tz) || !nzchar(tz)) tz <- "UTC"
  parts <- list()
  starts <- seq(d0, d1, by = "31 days")
  for (k in seq_along(starts)) {
    e <- min(d1, starts[k] + 30)
    j <- wu.fetch(sprintf("https://api.weather.com/v1/location/%s:9:%s/observations/historical.json?apiKey=%s&units=e&startDate=%s&endDate=%s",
                          id, if (is.na(country) || !nzchar(country)) "US" else country, api.key,
                          format(starts[k], "%Y%m%d"), format(e, "%Y%m%d")))
    o <- j$observations
    if (is.null(o) || NROW(o) == 0) next
    n <- NROW(o)
    t <- as.POSIXct(as.numeric(o$valid_time_gmt), origin = "1970-01-01", tz = "UTC")
    parts[[length(parts) + 1]] <- data.frame(
      date.time = format(t, "%Y-%m-%d %H:%M:%S", tz = tz), date.time_utc = format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      Temperature = col(o$temp, n), `Dew Point` = col(o$dewPt, n), Humidity = col(o$rh, n),
      Wind = col(o$wdir, n), `Wind Speed` = col(o$wspd, n), `Wind Gust` = col(o$gust, n),
      Pressure = col(o$pressure, n), `Precip.` = col(o$precip_hrly, n), UV = col(o$uv_index, n),
      Solar = NA_real_, Condition = col(o$wx_phrase, n), Visibility = col(o$vis, n),
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (length(parts) > 0) do.call(rbind, parts) else NULL
}

#' Name the weather columns for the units, converting to metric (internal)
#'
#' Names from wunderground_headers_20261104.csv
#' ($name.standard_suggested.metric / .imperial). Data arrive imperial;
#' metric = the units Weather Underground uses for metric (°C, km/h, hPa, mm, km).
#' Columns with no unit change (humidity, wind direction, UV, solar, condition)
#' appear once.
#' @noRd
wu.units <- function(d, units) {
  if (nrow(d) == 0) return(d)
  num <- function(x) suppressWarnings(as.numeric(x))
  same <- function(x) x
  f2c <- function(x) round((num(x) - 32) * 5 / 9, 2)
  k <- function(f, r) function(x) round(num(x) * f, r)
  map <- list(
    list(wu = "Temperature", metric = "temperature.c",          imperial = "temperature.f",          conv = f2c),
    list(wu = "Dew Point",   metric = "dewpoint.c",             imperial = "dewpoint.f",             conv = f2c),
    list(wu = "Humidity",    metric = "humidity.percent",       imperial = "humidity.percent",       conv = same),
    list(wu = "Wind",        metric = "wind.direction.degrees", imperial = "wind.direction.degrees", conv = same),
    list(wu = "Wind Speed",  metric = "wind.speed.kmh",         imperial = "wind.speed.mph",         conv = k(1.609344, 2)),
    list(wu = "Wind Gust",   metric = "wind.gust.kmh",          imperial = "wind.gust.mph",          conv = k(1.609344, 2)),
    list(wu = "Pressure",    metric = "pressure.hpa",           imperial = "pressure.inhg",          conv = k(33.8639, 1)),
    list(wu = "Precip.",     metric = "precipitation.mm",       imperial = "precipitation.in",       conv = k(25.4, 2)),
    list(wu = "Precip. interval", metric = "precipitation.mm_interval", imperial = "precipitation.in_interval", conv = k(25.4, 2)),
    list(wu = "UV",          metric = "uv.index",               imperial = "uv.index",               conv = same),
    list(wu = "Solar",       metric = "solar.radiation.wm2",    imperial = "solar.radiation.wm2",    conv = same),
    list(wu = "Condition",   metric = "condition",              imperial = "condition",              conv = same),
    list(wu = "Visibility",  metric = "visibility.km",          imperial = "visibility.mi",          conv = k(1.609344, 2)))
  base <- d[, setdiff(names(d), vapply(map, `[[`, "", "wu")), drop = FALSE]
  col <- function(m, u) {                                   # one weather column, in unit u
    v <- d[[m$wu]]
    stats::setNames(data.frame(if (u == "metric") m$conv(v) else v, stringsAsFactors = FALSE), m[[u]])
  }
  pieces <- list()
  if (identical(units, "both")) {                           # metric, imperial next to it
    for (m in map) { pieces[[length(pieces) + 1]] <- col(m, "metric")
                     if (m$imperial != m$metric) pieces[[length(pieces) + 1]] <- col(m, "imperial") }
  } else {                                                  # one block per unit, in the order given
    for (u in units) for (m in map) {
      if (u != units[1] && m$imperial == m$metric) next     # unit-free columns only once
      pieces[[length(pieces) + 1]] <- col(m, u)
    }
  }
  cbind(base, do.call(cbind, pieces))
}

#' Precipitation since the previous record (internal)
#'
#' Adds \code{"Precip. interval"} next to \code{"Precip."} (inches, as
#' downloaded). For a personal weather station \code{"Precip."} is the day's
#' running total, so the interval is the total minus the previous record's
#' total on the same local date (the first record of a date keeps its total;
#' a drop in the total gives 0). For an airport \code{"Precip."} is already
#' the amount for the reporting period and is copied. Records are taken in
#' time order; a missing total gives a missing interval.
#' @param d One station's downloaded records (\code{wu.download()} output).
#' @param type \code{"pws"} or \code{"airport"}.
#' @return \code{d} with the new column.
#' @keywords internal
#' @noRd
wu.precip.interval <- function(d, type) {
  if (is.null(d) || nrow(d) == 0 || !"Precip." %in% names(d)) return(d)
  p <- suppressWarnings(as.numeric(d[["Precip."]]))
  if (identical(type, "pws")) {
    o <- order(d$date.time); out <- rep(NA_real_, length(p))
    day <- substr(d$date.time[o], 1, 10); po <- p[o]
    for (dd in unique(day)) {
      i <- which(day == dd); prev <- NA_real_
      for (j in i) {
        if (is.na(po[j])) next
        out[o[j]] <- if (is.na(prev)) po[j] else max(0, po[j] - prev)
        prev <- po[j]
      }
    }
    out <- round(out, 4)
  } else out <- p
  pos <- match("Precip.", names(d))
  d <- cbind(d[seq_len(pos)], `Precip. interval` = out, d[-seq_len(pos)])
  names(d)[pos + 1] <- "Precip. interval"
  d
}
