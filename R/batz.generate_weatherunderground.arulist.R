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
#' @param data (optional, default = \code{NULL}) \code{NULL} (default) or a data frame: an ARU list already in
#'   R (e.g. \code{data = aru.list}). When given, it is used instead of the
#'   files (\code{dir.load}, \code{load.pattern} and \code{dir.sub} are not
#'   used), with the same headers and checks.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. Written in the
#'   \code{$project.name} column of \code{$weatherstation.data}, and first part of the file
#'   name (spaces become "-").
#' @param dir.load (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder searched for
#'   files matching \code{load.pattern}. The function stops if no file is
#'   found.
#'   \code{dir.load} may be one folder or several (e.g. \code{c(wd.in, wd.out)});
#'   every folder must exist, and a file found more than once is read once.
#' @param dir.sub (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{TRUE}: also search
#'   sub-folders of \code{dir.load}.
#' @param load.pattern (optional, default = \code{c("*arulist.csv", "*arulist.xlsx")}) Character, default \code{c("*arulist.csv",
#'   "*arulist.xlsx")}. Wildcard (glob) file-name pattern of the ARU list(s).
#'   All matching files are stacked; an Excel file is read from its \code{data} tab,
#'   else its first tab that is not \code{function.inputs} or \code{log}.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the Excel
#'   workbook is saved in (created if needed), named
#'   \verb{<project.name>_weatherdata_<YYYYMMDD>to<YYYYMMDD>_<YYYYMMDDHHMMSS>.xlsx}
#'   (the first and last date downloaded, then the time of the run;
#'   \verb{weatherdata_...} when \code{project.name} is blank). Tabs: see
#'   Value. It is saved also when no data was downloaded (the log says why).
#' @param data.check (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Step 2 of picking a
#'   station: after it passes the check that it records the data needed,
#'   compare its daily values with the stations around it (see
#'   \strong{data.check} in Details). \code{FALSE}: no comparison.
#' @param date.start,date.end (optional, default = \code{NULL}) Character \code{"YYYY-MM-DD"} (or Date), default
#'   \code{NULL}: each ARU's dates come from the ARU list (Details, "Dates").
#'   When given, each replaces that date of the ARU list for every ARU (one
#'   can be given without the other). Dates after today: see Details,
#'   "Dates".
#' @param day.check (optional, default = \code{7}) Whole number, default \code{7}. Number of days of data
#'   to check in each \code{interval.check} window; \code{""}: every date.
#' @param distance.check (optional, default = \code{5}) Number, default \code{5}. Distance (km) from the
#'   station being checked within which the comparison stations must be;
#'   \code{""}: no distance limit (the nearest stations Weather Underground
#'   returns for the point, up to 10).
#' @param flag.check (optional, default = \code{0.5}) Number between 0 and 1, default \code{0.5}. A value is
#'   flagged when it is outside the accepted difference on more than this
#'   proportion of the days checked.
#' @param interval.check (optional, default = \code{c("random", "month", "season")}) Character, default \code{"random"}. How the dates
#'   are cut into windows: \code{"random"} one window, the whole date range;
#'   \code{"month"} one window every 30 days; \code{"season"} one window
#'   every 120 days (from the first date).
#' @param plot.all (optional, default = \code{TRUE}) Logical. \code{TRUE}:
#'   every night is drawn with \code{\link{batz.plot.line_weather.daily}},
#'   one set of plots per station (at most 8 nights per plot, titled with the
#'   \code{$aru.label} of every ARU using the station); a night that meets
#'   the survey weather conditions has \code{****} on each side of its date.
#'   The plots are only printed (not saved), to check the data.
#' @param plot.compliance (optional, default = \code{TRUE}) Logical.
#'   \code{TRUE}: the nights in \code{$compliance.nights_dates} are drawn as
#'   for \code{plot.all}, one set per station. Printed only, not saved.
#' @param precip.check (optional, default = \code{5}) Number, default \code{5}. Accepted difference
#'   (mm/day) in daily precipitation total (\code{""} / \code{NULL}: not
#'   checked). Used when \code{weather.type} includes Precip.
#' @param sample.check (optional, default = \code{c("random", "consecutive")}) Character, default \code{"random"}. Which days in
#'   each window: \code{"random"} \code{day.check} days at random
#'   (repeatable: the same days on a re-run); \code{"consecutive"}
#'   \code{day.check} days in a row from the window's first day. A window
#'   shorter than \code{day.check} days is checked on all its days.
#' @param skip.stations (optional, default = \code{TRUE}) Logical, default \code{TRUE}. \code{TRUE}: a
#'   flagged station is skipped and the next nearest station tried (the flag
#'   is kept in the log). \code{FALSE}: a flagged station is kept and
#'   flagged for the user (NOTE, log, data.check tab).
#' @param station.check (optional, default = \code{4}) Whole number, 3 or more, default \code{4}. Number of
#'   nearby stations to compare with (the nearest that have daily
#'   summaries). At least 3 are needed: with fewer the station is not
#'   checked; with 3 or more but fewer than \code{station.check} it is
#'   checked against those found. Either way a NOTE says so.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Simplify or remove
#'   non-ASCII characters in each loaded file (as in
#'   \code{batz.generate_suntimes.arulist()}), so e.g. a latitude followed by
#'   a degree sign still reads as a number.
#' @param sunregion (optional, default = \code{TRUE}) Logical, default \code{TRUE}. \code{TRUE}: the weather
#'   stations are found from \code{$sunregion} and its
#'   \code{$sunregion.latitude} / \code{$sunregion.longitude}. \code{FALSE}:
#'   from \code{$aru.name} and its \code{$latitude} / \code{$longitude}.
#' @param temp.check (optional, default = \code{2}) Number, default \code{2}. Accepted difference (C)
#'   between the station's daily average / maximum / minimum temperature and
#'   the median of the nearby stations' (\code{""} / \code{NULL}: not
#'   checked). Used when \code{weather.type} includes Temperature.
#' @param units (optional, default = \code{c("metric", "imperial", "both")}) Character, default \code{"metric"} (when not given). Weather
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
#' @param weather.patched (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{TRUE}: a station
#'   counts when it adds data the stations already picked don't have - an hour
#'   (station local time) with no value yet for one of the
#'   \code{weather.type}s - even if it doesn't record every type. Use it to fill
#'   gaps from several stations.
#' @param weather.type (optional, default = \code{c("Temperature", "Dew Point", "Humidity", "Wind", "Wind Speed", "Wind Gust", "Pressure", "Precip.", "UV", "Solar")}) Character, default \code{c("Temperature", "Dew Point",
#'   "Humidity", "Wind", "Wind Speed", "Wind Gust", "Pressure", "Precip.",
#'   "UV", "Solar")}. The kinds of data required (wunderground.com table
#'   headers, matched ignoring case; \code{"Condition"} and
#'   \code{"Visibility"} - airports only - may also be used). A station that
#'   doesn't record all of them over the dates is not counted (unless
#'   \code{weather.patched = TRUE}). An unknown type stops the function.
#' @param wind.check (optional, default = \code{2}) Number, default \code{2}. Accepted difference (m/s) in
#'   daily average / maximum / minimum wind speed (\code{""} / \code{NULL}:
#'   not checked). Used when \code{weather.type} includes Wind or Wind
#'   Speed.
#' @param ... (optional) The old argument \code{save} is still read as \code{save.auto}
#'   (WARNING); when \code{save.auto} is also given, \code{save} is ignored.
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
#' @return Invisibly, a list: \code{$weatherstation.list},
#'   \code{$weatherstation.data}, \code{$arulist}, \code{$settings},
#'   \code{$log}, \code{$data.check}, \code{$failed.nights} and \code{$file} (the workbook saved,
#'   or \code{NA}). The workbook has the tabs \code{"Weatherdata"}
#'   (\code{$weatherstation.data}), \code{"settings"} (\code{$settings}: the
#'   ARU list as used (\code{$arulist}) with the columns \code{$sunregion}
#'   (TRUE/FALSE; \code{$sunregion_setting} when the ARU list has its own
#'   \code{$sunregion}), \code{$distance.max}, \code{$station.max},
#'   \code{$station.type}, \code{$query.max}, \code{$sample.interval_min},
#'   \code{$weather.type}, \code{$weather.patched}, \code{$date.start_weather}
#'   and \code{$date.end_weather} added; lists joined with ";"; the API key is
#'   never written), \code{"function.inputs"} (one row per input:
#'   \code{$input}, \code{$value.entered}, \code{$value.used}; the API key
#'   is written as \code{"(not written)"}), \code{"failed.nights"}
#'   (\code{$failed.nights}: one row per ARU-list row and night of its own
#'   \code{$date.start} - \code{$date.end} that does not meet the survey
#'   weather conditions - \code{$night}, \code{$aru.label},
#'   \code{$aru.name}, \code{$window} (local time, 30 min before sunset to
#'   4.5 h after), \code{$temperature.min_c}, \code{$wind.max_ms},
#'   \code{$rain.minutes}, \code{$failed.on} (temperature / wind / rain, or
#'   no records)), \code{"data.check"} (with
#'   \code{data.check = TRUE}: \code{$data.check}, one row per station
#'   checked and value - \code{$site}, \code{$aru.name},
#'   \code{$date.start_weather}, \code{$date.end_weather},
#'   \code{$station.code}, \code{$value.checked} (\code{temperature.c_avg/max/min},
#'   \code{precipitation.mm_day}, \code{wind.speed.ms_avg/max/min}),
#'   \code{$tolerance}, \code{$days.checked}, \code{$days.outside},
#'   \code{$proportion.outside}, \code{$difference.mean} (mean over the days
#'   of the station's value minus the nearby stations' median), \code{$stations.compared} (code and km),
#'   \code{$dates.checked} and \code{$result} ("ok", "flagged" or "not
#'   checked - <reason>")) and \code{"log"} (\code{$log}: one row per ARU-list row -
#'   \code{$aru.name}, \code{$aru.label}, \code{$site} (the \code{$sunregion}
#'   or \code{$aru.name} the stations were found for), \code{$site.latitude},
#'   \code{$site.longitude}, \code{$date.start_weather},
#'   \code{$date.end_weather}, \code{$compliance.nights_count} (nights from
#'   the ARU's own \code{$date.start} to \code{$date.end} that meet the
#'   survey weather conditions - see Details), \code{$compliance.nights_dates}
#'   (those nights, \code{"YYYY-MM-DD"} joined with "; "), \code{$status} ("downloaded", "partial" when a
#'   \code{weather.type} or a day is missing, or "no data"),
#'   \code{$stations.picked} (code and km), \code{$stations.skipped} (code and
#'   reason), \code{$stations.found}, \code{$stations.multiple} ("yes" when the
#'   ARU needed data from more than one station because of missing data, else
#'   "no"), \code{$stations.multiple_detail} (each station after the first
#'   that filled missing hours: the hours it added per \code{weather.type}),
#'   \code{$data.reused} (stations whose data was already downloaded for a
#'   previous ARU, with the number of days reused), \code{$data.check} (each
#'   station checked: "ok", "flagged - <values>" or "not checked -
#'   <reason>"), \code{$observations},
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
#' \strong{data.check.} With \code{data.check = TRUE}, a station that
#' passes step 1 (it records the \code{weather.type}s needed over the dates)
#' is compared with the \code{station.check} nearest other personal weather
#' stations within \code{distance.check} km of it, on the days chosen by
#' \code{day.check}, \code{interval.check} and \code{sample.check}. Daily
#' summaries are used (\code{/v2/pws/history/daily}, metric, one API call
#' per station per calendar month). For each day, the station's daily
#' temperature average, maximum and minimum, precipitation total and wind
#' speed average, maximum and minimum are compared with the median of the
#' nearby stations' values that day (the median, so one faulty nearby
#' station does not move it; a day counts only when 3 or more nearby
#' stations have a value); a day is outside when the difference is more
#' than \code{temp.check}, \code{precip.check} or
#' \code{wind.check}. A value outside on more than \code{flag.check} of the
#' days checked is flagged, and the station with it: a NOTE, the
#' \code{data.check} tab and \code{$log$data.check}. With
#' \code{skip.stations = TRUE} the flagged station is skipped and the next
#' one tried. Not checked (NOTE): airports, and a station with fewer than 3
#' other stations (with daily summaries) within \code{distance.check} km.
#' Fewer than \code{station.check} but 3 or more: checked, with a NOTE.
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
#' when it has at least one value. When a personal weather station
#' reports Precip., Solar, UV, Wind Speed or Wind Gust only as 0 over the
#' dates (e.g. no rain gauge, but it still sends 0), its daily summaries for
#' the past 12 months are read (12 extra API calls, once per station): if
#' the monthly average is 0 in every month, the station has no such sensor
#' and that type counts as no data; if any month is above 0, the zeros are
#' kept (a dry spell). A NOTE gives the result. The average minutes between records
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
#' \strong{Survey weather conditions (log \code{$compliance.nights_*}).} A
#' night meets them when, from 30 minutes before sunset to 4.5 hours after
#' sunset (sunset at the site's latitude / longitude, as in
#' \code{\link{batz.generate_suntimes.arulist}}), the lowest temperature
#' is 10 C or higher, the highest wind speed is below 4 m/s and it rained
#' for no more than 30 minutes (a record with precipitation since the
#' station's previous record counts the time since that record, at most 60
#' minutes; with several stations, the one with most rain minutes). The
#' records of every station picked for the ARU are used; a night with no
#' temperature or wind record in that time does not count.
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
batz.generate_weatherunderground.arulist <- function(data = NULL,
                                                     project.name = batz.util_session.default("project.name", ""),
                                                     dir.load = getwd(),
                                                     dir.sub = FALSE,
                                                     load.pattern = c("*arulist.csv", "*arulist.xlsx"),
                                                     save.auto = TRUE,
                                                     dir.save = getwd(),
                                                     api.key = batz.util_session.default("api.weather", Sys.getenv("WU_API_KEY")),
                                                     data.check = TRUE,
                                                     date.end = NULL,
                                                     date.start = NULL,
                                                     day.check = 7,
                                                     distance.check = 5,
                                                     distance.max = 50,
                                                     flag.check = 0.5,
                                                     interval.check = c("random", "month", "season"),
                                                     plot.all = TRUE,
                                                     plot.compliance = TRUE,
                                                     precip.check = 5,
                                                     query.max = 60,
                                                     sample.check = c("random", "consecutive"),
                                                     sample.interval_min = 60,
                                                     skip.stations = TRUE,
                                                     station.check = 4,
                                                     station.max = 10,
                                                     station.type = c("pws", "airport"),
                                                     strip.special = TRUE,
                                                     sunregion = TRUE,
                                                     temp.check = 2,
                                                     units = c("metric", "imperial", "both"),
                                                     weather.patched = FALSE,
                                                     weather.type = c("Temperature", "Dew Point", "Humidity", "Wind", "Wind Speed",
                                                                      "Wind Gust", "Pressure", "Precip.", "UV", "Solar"),
                                                     wind.check = 2,
                                                     ...,
                                                     beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (util_is.layered(data)) data <- util_df.layer(data, "data", "batz.generate_weatherunderground.arulist")
  data <- util_headers.std(data)   # headings with "." or "_"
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
  dck <- wu.check.dc(data.check, temp.check, precip.check, wind.check, station.check, distance.check, day.check,
                     match.arg(interval.check), match.arg(sample.check), flag.check, skip.stations, weather.type, FN)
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
  jobs <- list(); obs <- list(); dc.rows <- list()
  for (jb in unique(al$job)) {
    r <- which(al$job == jb); i <- r[1]
    site <- al$site[i]; d0 <- al$date.start_weather[i]; d1 <- al$date.end_weather[i]
    tag <- sprintf("%s [%s] %s to %s", site, paste(unique(al$aru.name[r]), collapse = ";"), d0, d1)
    cand <- cand.cache[[al$xy[i]]]
    picked <- integer(0); skipped <- character(0); covered <- character(0); all.cells <- NULL; full <- FALSE
    dl <- list(); reused <- character(0); dc.log <- character(0)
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
      z <- wu.zero.sensor(d, weather.type, s, api.key, info.cache)  # always 0 over the dates: checked against the past 12 months
      d <- z$d
      if (nzchar(z$note)) cat(sprintf("NOTE: %s - %s: %s\n", tag, s$station.code, z$note))
      present <- weather.type[vapply(weather.type, function(t) t %in% names(d) && any(!is.na(d[[t]])), logical(1))]
      if (!isTRUE(weather.patched)) {
        if (length(present) < length(weather.type)) {
          skipped <- c(skipped, sprintf("%s (no %s for the dates%s)", s$station.code, paste(setdiff(weather.type, present), collapse = ", "),
                                        if (length(z$types)) sprintf("; %s 0 in every month of the past 12: no sensor", paste(z$types, collapse = ", ")) else ""))
          next
        }
      } else {
        if (is.null(all.cells)) {                           # every hour of the dates
          h <- as.vector(outer(sprintf("%02d", 0:23), format(seq(d0, d1, by = "day")), function(x, y) paste(y, x)))
          all.cells <- as.vector(outer(h, weather.type, paste))
        }
        new <- setdiff(wu.cells(d, weather.type), covered)
        if (length(new) == 0) { skipped <- c(skipped, sprintf("%s (adds no new hours)", s$station.code)); next }
      }
      if (dck$on) {                                              # step 2: the station's values against its neighbours
        cr <- wu.data.check(s, d0, d1, dck, api.key, info.cache, seed = paste(s$station.code, d0, d1))
        cr$rows <- if (nrow(cr$rows)) cbind(site = site, aru.name = paste(unique(al$aru.name[r]), collapse = ";"),
                                            date.start_weather = format(d0), date.end_weather = format(d1), cr$rows,
                                            stringsAsFactors = FALSE) else cr$rows
        dc.rows[[length(dc.rows) + 1]] <- cr$rows
        dc.log <- c(dc.log, sprintf("%s: %s", s$station.code, cr$summary))
        if (cr$flagged) {
          cat(sprintf("NOTE: %s - %s flagged by data.check: %s%s\n", tag, s$station.code, cr$summary,
                      if (dck$skip) " - skipped (skip.stations = TRUE)" else " - kept (skip.stations = FALSE)"))
        }
        if (nzchar(cr$note)) cat(sprintf("NOTE: %s - %s: data.check %s\n", tag, s$station.code, cr$note))
        if (cr$flagged && dck$skip) { skipped <- c(skipped, sprintf("%s (data.check: %s)", s$station.code, cr$summary)); next }
      }
      if (isTRUE(weather.patched)) covered <- c(covered, new)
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
                                        data.reused = paste(reused, collapse = "; "),
                                        data.check = if (dck$on) paste(dc.log, collapse = "; ") else "not run (data.check = FALSE)",
                                        stringsAsFactors = FALSE),
                       cover = wu.coverage.job(dl, weather.type, d0, d1),
                       comp = wu.compliance(dl, chk$lat[i], chk$lon[i], d0, d1),
                       tz = stats::setNames(if ("station.tz" %in% names(cand)) as.character(cand$station.tz[picked]) else rep(NA_character_, length(picked)),
                                            cand$station.code[picked]))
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
  ## nights of each ARU's own $date.start - $date.end (else the weather dates) that meet the survey weather conditions
  own <- function(col, alt) { v <- if (col %in% names(al)) wu.parse.date(al[[col]]) else alt; v[is.na(v)] <- alt[is.na(v)]; v }
  r0 <- own("date.start", al$date.start_weather); r1 <- own("date.end", al$date.end_weather)
  comp.rows <- lapply(seq_len(nrow(al)), function(q) { d <- jobs[[al$job[q]]]$comp$dates; d[d >= r0[q] & d <= r1[q]] })
  fn.rows <- lapply(seq_len(nrow(al)), function(q) {               # the ARU's nights that do not meet them, and why
    nt <- jobs[[al$job[q]]]$comp$nights
    nt <- nt[nt$night >= r0[q] & nt$night <= r1[q] & !nt$ok, , drop = FALSE]
    if (!nrow(nt)) return(NULL)
    tz <- if ("time.zone" %in% names(al) && !is.na(al$time.zone[q]) && nzchar(al$time.zone[q])) al$time.zone[q] else {
      z <- jobs[[al$job[q]]]$tz; z <- z[!is.na(z) & nzchar(z)]; if (length(z)) z[[1]] else "UTC" }
    why <- vapply(seq_len(nrow(nt)), function(k) {
      w <- c(if (is.na(nt$temperature.min_c[k])) "no temperature records" else if (nt$temperature.min_c[k] < 10) "temperature (below 10 C)",
             if (is.na(nt$wind.max_ms[k])) "no wind records" else if (nt$wind.max_ms[k] >= 4) "wind (4 m/s or more)",
             if (!is.na(nt$rain.minutes[k]) && nt$rain.minutes[k] > 30) "rain (over 30 min)")
      if (!length(w)) "no weather records" else paste(w, collapse = "; ")
    }, "")
    data.frame(night = format(nt$night), aru.label = al$aru.label[q], aru.name = al$aru.name[q],
               window = paste(format(nt$window.start, "%H:%M", tz = tz), format(nt$window.end, "%H:%M", tz = tz), sep = "-"),
               temperature.min_c = round(nt$temperature.min_c, 1), wind.max_ms = round(nt$wind.max_ms, 1),
               rain.minutes = round(nt$rain.minutes), failed.on = why, stringsAsFactors = FALSE)
  })
  fails <- do.call(rbind, fn.rows)
  if (is.null(fails)) fails <- data.frame(night = character(0), aru.label = character(0), aru.name = character(0), window = character(0),
                                          temperature.min_c = numeric(0), wind.max_ms = numeric(0), rain.minutes = numeric(0),
                                          failed.on = character(0), stringsAsFactors = FALSE)
  rownames(fails) <- NULL
  lg$compliance.nights_count <- vapply(comp.rows, length, integer(1))
  lg$compliance.nights_dates <- vapply(comp.rows, function(d) paste(format(d), collapse = "; "), "")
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
             "compliance.nights_count", "compliance.nights_dates", "status", "stations.picked", "stations.skipped", "stations.found", "stations.multiple", "stations.multiple_detail",
             "data.reused", "data.check", "observations", "record.first", "record.last", "days.no.data", "dates.no.data", hcols)]
  rownames(lg) <- NULL
  mm <- lg$stations.multiple == "yes"
  if (any(mm)) cat(sprintf("NOTE: %s - %d ARU(s) needed data from more than one station because of missing data (log $stations.multiple): %s\n",
                           FN, sum(mm), paste(unique(lg$aru.name[mm]), collapse = ", ")))

  dc <- if (length(dc.rows)) do.call(rbind, dc.rows) else wu.dc.empty()
  rownames(dc) <- NULL
  if (dck$on && nrow(dc)) {
    fl <- unique(dc$station.code[dc$result == "flagged"])
    if (length(fl)) cat(sprintf("NOTE: %s - data.check flagged %d station(s): %s (data.check tab / $data.check).\n",
                                FN, length(fl), paste(fl, collapse = ", ")))
  }

  ## ---- 5. settings: the ARU list as used, with the run's settings -------------------
  arulist <- al[setdiff(names(al), c("site", "site.latitude", "site.longitude", "date.start_weather", "date.end_weather", "xy", "job"))]
  st <- arulist
  extra <- list(sunregion = isTRUE(sunregion), distance.max = paste(distance.max, collapse = ";"), station.max = station.max,
                station.type = paste(chk$station.type, collapse = ";"), query.max = query.max, sample.interval_min = sample.interval_min,
                weather.type = paste(weather.type, collapse = ";"), weather.patched = isTRUE(weather.patched),
                data.check = dck$on,
                date.start_weather = format(al$date.start_weather), date.end_weather = format(al$date.end_weather))
  if ("sunregion" %in% names(st)) names(extra)[1] <- "sunregion_setting"    # the ARU list's own $sunregion is kept as is
  for (k in names(extra)) st[[k]] <- extra[[k]]

  print(wl[, setdiff(names(wl), c("station.type", "station.id"))], row.names = FALSE)
  cat(sprintf("weatherstation.data: %d observation(s) from %d station(s).\n", nrow(wd), length(unique(wd$station.code))))
  if (nrow(wd) == 0) cat("NOTE: ", FN, " - no weather data downloaded - see the log tab.\n", sep = "")
  print(lg[c("aru.name", "site", "status", "observations", "days.no.data", "stations.multiple", "compliance.nights_count")], row.names = FALSE)
  ## ---- 6. plots to check (printed, not saved): compliant nights / all nights, one set per station ----
  if (nrow(wd) && (isTRUE(plot.compliance) || isTRUE(plot.all)))
    tryCatch(wu.plot.compliance(wd, al, jobs, wl, isTRUE(plot.compliance), isTRUE(plot.all), FN),
             error = function(e) cat(sprintf("NOTE: %s - check plots not drawn (%s).\n", FN, conditionMessage(e))))
  pj <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1]) || !nzchar(trimws(project.name[1]))) "" else
    paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(project.name[1]))), "_")
  file <- NA_character_
  if (!is.null(dir.save)) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    file <- file.path(dir.save, sprintf("%sweatherdata_%sto%s_%s.xlsx", pj, format(d.all0, "%Y%m%d"), format(d.all1, "%Y%m%d"),
                                        format(Sys.time(), "%Y%m%d%H%M%S")))
    tabs <- list(Weatherdata = wd, settings = st)
    if (dck$on) tabs$data.check <- dc
    tabs$failed.nights <- fails
    file <- sv$xlsx(c(tabs, list(log = lg)), file)
  }
  invisible(list(weatherstation.list = wl, weatherstation.data = wd, arulist = arulist, settings = st, log = lg,
                 data.check = dc, failed.nights = fails, file = file))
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

#' Read and check the data.check inputs (internal)
#' @return list(on, tol (named: temp, precip, wind; NA = not checked), n.st,
#'   km, days (NA = all), interval, sample, flag, skip)
#' @noRd
wu.check.dc <- function(data.check, temp.check, precip.check, wind.check, station.check, distance.check, day.check,
                        interval.check, sample.check, flag.check, skip.stations, weather.type, FN) {
  lg1 <- function(x, nm) { if (!is.logical(x) || length(x) != 1 || is.na(x)) stop(FN, ": ", nm, " must be TRUE or FALSE.", call. = FALSE); x }
  num <- function(x, nm, min = 0, int = FALSE, null.ok = TRUE) {
    if (null.ok && (is.null(x) || !length(x) || (length(x) == 1 && (is.na(x) || identical(trimws(as.character(x)), ""))))) return(NA_real_)
    v <- suppressWarnings(as.numeric(x))
    if (length(v) != 1 || is.na(v) || v < min || (int && v != round(v)))
      stop(FN, ": ", nm, " must be one ", if (int) "whole " else "", "number >= ", min, if (null.ok) " (or \"\" / NULL)" else "", ".", call. = FALSE)
    v
  }
  on <- lg1(data.check, "data.check")
  tol <- c(temp = num(temp.check, "temp.check"), precip = num(precip.check, "precip.check"), wind = num(wind.check, "wind.check"))
  ## only the types asked for in weather.type are checked
  if (!"Temperature" %in% weather.type) tol[["temp"]] <- NA
  if (!"Precip." %in% weather.type) tol[["precip"]] <- NA
  if (!any(c("Wind", "Wind Speed") %in% weather.type)) tol[["wind"]] <- NA
  out <- list(on = on, tol = tol,
              n.st = num(station.check, "station.check", 3, TRUE, FALSE), km = num(distance.check, "distance.check", 0, FALSE, TRUE),
              days = num(day.check, "day.check", 1, TRUE), interval = interval.check, sample = sample.check,
              flag = num(flag.check, "flag.check", 0, FALSE, FALSE), skip = lg1(skip.stations, "skip.stations"))
  if (out$flag > 1) stop(FN, ": flag.check must be a proportion between 0 and 1.", call. = FALSE)
  if (on && all(is.na(tol))) {
    cat(sprintf("NOTE: %s - data.check: none of temp.check / precip.check / wind.check applies to weather.type - data.check not run.\n", FN))
    out$on <- FALSE
  }
  out
}

#' The dates data.check looks at (internal)
#'
#' \code{day.check} NA: every date. Otherwise the dates are cut into
#' windows (\code{interval}: "random" the whole range, "month" 30 days,
#' "season" 120 days, from the first date) and in each window
#' \code{day.check} days are taken: "random" at random, "consecutive" the
#' first \code{day.check} days (a window shorter than that: all its days).
#' Random picks are repeatable (\code{seed} text).
#' @noRd
wu.dc.days <- function(d0, d1, days, interval, sample, seed = "") {
  all <- seq(d0, d1, by = "day")
  if (is.na(days)) return(all)
  w <- c(random = length(all), month = 30, season = 120)[[interval]]
  win <- split(all, ceiling(seq_along(all) / w))
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", envir = globalenv()); on.exit(assign(".Random.seed", old, envir = globalenv()))
  } else on.exit(rm(".Random.seed", envir = globalenv()))
  set.seed(sum(utf8ToInt(seed)) %% 100000)
  out <- lapply(win, function(x) {
    if (length(x) <= days) return(x)
    if (sample == "consecutive") x[seq_len(days)] else sort(x[sample.int(length(x), days)])
  })
  sort(do.call(c, unname(out)))
}

#' A PWS's daily summaries (metric) for some dates (internal)
#'
#' One \code{/v2/pws/history/daily} call per calendar month (cached per
#' station and month). Returns one row per date: \code{$date},
#' \code{$temp.avg/max/min} (C), \code{$precip} (mm/day),
#' \code{$wind.avg/max/min} (m/s); \code{NULL} when nothing was read.
#' @noRd
wu.daily.metric <- function(id, dates, api.key, cache) {
  mon <- unique(format(dates, "%Y-%m"))
  num <- function(x) if (is.null(x)) NA_real_ else suppressWarnings(as.numeric(x))
  rows <- list()
  for (m in mon) {
    key <- paste0("dailym:", id, ":", m)
    if (!exists(key, envir = cache, inherits = FALSE)) {
      a <- as.Date(paste0(m, "-01")); b <- seq(a, by = "1 month", length.out = 2)[2] - 1
      j <- wu.fetch(sprintf("https://api.weather.com/v2/pws/history/daily?stationId=%s&format=json&units=m&numericPrecision=decimal&startDate=%s&endDate=%s&apiKey=%s",
                            utils::URLencode(id, reserved = TRUE), format(a, "%Y%m%d"), format(b, "%Y%m%d"), api.key))
      o <- j$observations; x <- NULL
      if (!is.null(o) && NROW(o)) {
        mt <- o$metric
        x <- data.frame(date = as.Date(substr(as.character(o$obsTimeLocal), 1, 10)),
                        temp.avg = num(mt$tempAvg), temp.max = num(mt$tempHigh), temp.min = num(mt$tempLow),
                        precip = num(mt$precipTotal),
                        wind.avg = num(mt$windspeedAvg) / 3.6, wind.max = num(mt$windspeedHigh) / 3.6,
                        wind.min = num(mt$windspeedLow) / 3.6, stringsAsFactors = FALSE)
        x <- x[!duplicated(x$date), , drop = FALSE]
      }
      assign(key, x, envir = cache)
    }
    x <- get(key, envir = cache)
    if (!is.null(x)) rows[[length(rows) + 1]] <- x[x$date %in% dates, , drop = FALSE]
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows); if (!nrow(out)) return(NULL)
  out
}

#' Empty data.check table (internal)
#' @noRd
wu.dc.empty <- function() data.frame(site = character(0), aru.name = character(0), date.start_weather = character(0),
                                     date.end_weather = character(0), station.code = character(0), value.checked = character(0),
                                     tolerance = numeric(0), days.checked = integer(0), days.outside = integer(0),
                                     proportion.outside = numeric(0), difference.mean = numeric(0),
                                     stations.compared = character(0), dates.checked = character(0), result = character(0),
                                     stringsAsFactors = FALSE)

#' data.check: a station's daily values against its neighbours (internal)
#'
#' The \code{dck$n.st} nearest other personal weather stations with daily
#' summaries within \code{dck$km} km of the station (\code{NA}: no limit)
#' are compared over the dates from \code{wu.dc.days()}. For each checked
#' day and value - temperature average / max / min (C, \code{temp.check}),
#' daily precipitation total (mm, \code{precip.check}), wind speed average /
#' max / min (m/s, \code{wind.check}) - the station's value is compared with
#' the median of the neighbours' values that day (days with fewer than 3
#' neighbour values are left out); a day is outside when the difference is
#' more than the tolerance. A value is flagged when it is outside on more
#' than \code{dck$flag} of the days checked; the station is flagged when
#' any value is. Not checked (note): airports, fewer than 3 neighbours with
#' daily summaries. 3 or more but fewer than \code{dck$n.st}: checked, note.
#' @return list(flagged, summary, note (\code{""} or the "only n of
#'   station.check" / "not run" text), rows = data.check rows)
#' @noRd
wu.data.check <- function(s, d0, d1, dck, api.key, cache, seed = "") {
  e <- wu.dc.empty()
  nr <- function(txt) list(flagged = FALSE, summary = paste("not checked -", txt), note = paste("not run -", txt),
                           rows = data.frame(station.code = s$station.code, value.checked = NA_character_, tolerance = NA_real_,
                                             days.checked = 0L, days.outside = 0L, proportion.outside = NA_real_,
                                             difference.mean = NA_real_, stations.compared = "", dates.checked = "",
                                             result = paste("not checked -", txt), stringsAsFactors = FALSE))
  if (!identical(s$station.type, "pws")) return(nr("airport"))
  days <- wu.dc.days(d0, d1, dck$days, dck$interval, dck$sample, seed)
  key <- paste0("near:", s$station.id)
  if (!exists(key, envir = cache, inherits = FALSE))
    assign(key, wu.near(s$station.latitude, s$station.longitude, "pws", api.key), envir = cache)
  nb <- get(key, envir = cache)
  if (NROW(nb)) {
    nb <- nb[nb$station.id != s$station.id, , drop = FALSE]
    nb$km <- wu.km(s$station.latitude, s$station.longitude, nb$station.latitude, nb$station.longitude)
    if (!is.na(dck$km)) nb <- nb[nb$km <= dck$km, , drop = FALSE]   # distance.check "": no distance limit
    nb <- nb[order(nb$km), , drop = FALSE]
  }
  within <- if (is.na(dck$km)) "" else sprintf(" within %s km", dck$km)
  if (NROW(nb) < 3) return(nr(sprintf("%d other station(s)%s, 3 needed", NROW(nb), within)))
  tg <- wu.daily.metric(s$station.id, days, api.key, cache)
  if (is.null(tg)) return(nr("no daily summaries for the station"))
  used <- character(0); nd <- list()
  for (q in seq_len(nrow(nb))) {
    if (length(used) >= dck$n.st) break
    x <- wu.daily.metric(nb$station.id[q], days, api.key, cache)
    if (is.null(x)) next
    used <- c(used, sprintf("%s (%.1f km)", nb$station.id[q], nb$km[q])); nd[[length(nd) + 1]] <- x
  }
  if (length(nd) < 3) return(nr(sprintf("%d other station(s)%s with daily summaries, 3 needed", length(nd), within)))
  few <- if (length(nd) < dck$n.st) sprintf("only %d of station.check = %d station(s) found%s", length(nd), dck$n.st, within) else ""
  vals <- c(temp.avg = "temp", temp.max = "temp", temp.min = "temp", precip = "precip",
            wind.avg = "wind", wind.max = "wind", wind.min = "wind")
  vals <- vals[!is.na(dck$tol[vals])]
  lab <- c(temp.avg = "temperature.c_avg", temp.max = "temperature.c_max", temp.min = "temperature.c_min",
           precip = "precipitation.mm_day", wind.avg = "wind.speed.ms_avg", wind.max = "wind.speed.ms_max", wind.min = "wind.speed.ms_min")
  rows <- list()
  for (v in names(vals)) {
    m <- sapply(nd, function(x) x[[v]][match(days, x$date)])
    m <- matrix(m, nrow = length(days))
    n.nb <- rowSums(!is.na(m))
    nbm <- apply(m, 1, stats::median, na.rm = TRUE)
    nbm[n.nb < 3] <- NA                                           # a day needs values from 3 or more stations
    tv <- tg[[v]][match(days, tg$date)]
    ok <- !is.na(tv) & !is.na(nbm)
    dif <- tv - nbm
    out <- ok & abs(dif) > dck$tol[[vals[[v]]]]
    n <- sum(ok); po <- if (n) sum(out) / n else NA_real_
    rows[[v]] <- data.frame(station.code = s$station.code, value.checked = lab[[v]], tolerance = dck$tol[[vals[[v]]]],
                            days.checked = n, days.outside = sum(out), proportion.outside = round(po, 3),
                            difference.mean = if (n) round(mean(dif[ok]), 2) else NA_real_,
                            stations.compared = paste(used, collapse = "; "),
                            dates.checked = paste(format(days[ok]), collapse = ";"),
                            result = if (!n) "not checked - no days with values" else if (po > dck$flag) "flagged" else "ok",
                            stringsAsFactors = FALSE)
  }
  rows <- do.call(rbind, rows); rownames(rows) <- NULL
  bad <- rows[rows$result == "flagged", , drop = FALSE]
  summ <- if (nrow(bad)) paste(sprintf("%s outside +/-%s on %d of %d days (mean difference %s)", bad$value.checked, bad$tolerance,
                                       bad$days.outside, bad$days.checked, format(bad$difference.mean)), collapse = "; ") else
    sprintf("ok (%d day(s), %d station(s))", max(rows$days.checked), length(used))
  list(flagged = nrow(bad) > 0, summary = if (nrow(bad)) paste0("flagged - ", summ, " vs ", length(used), " station(s)") else summ,
       note = few, rows = rows)
}

#' Weather types a station reports only as 0: no sensor (internal)
#'
#' A personal weather station without a rain gauge (or a solar / UV sensor,
#' or an anemometer) can still send 0 for it. For each of Precip., Solar,
#' UV, Wind Speed and Wind Gust in \code{weather.type} whose every value
#' over the dates is 0, the station's daily summaries for the past 12
#' months (\code{wu.monthly()}) are checked: when the monthly average is 0
#' (or missing) in every month, the station has no such sensor and the
#' column is set to \code{NA} (no data); when any month is above 0, the
#' zeros are real (e.g. a drought) and are kept. When the past 12 months
#' cannot be read, the zeros are kept (NOTE). Airports are not checked.
#' @return \code{list(d, types, note)}: the records (no-sensor columns set
#'   to \code{NA}), the types set to \code{NA}, and the NOTE text
#'   (\code{""} when nothing was checked).
#' @noRd
wu.zero.sensor <- function(d, weather.type, s, api.key, cache) {
  check <- intersect(intersect(weather.type, c("Precip.", "Solar", "UV", "Wind Speed", "Wind Gust")), names(d))
  zero <- check[vapply(check, function(t) { v <- suppressWarnings(as.numeric(d[[t]])); any(!is.na(v)) && all(v[!is.na(v)] == 0) }, logical(1))]
  if (!length(zero) || !identical(s$station.type, "pws")) return(list(d = d, types = character(0), note = ""))
  m <- wu.monthly(s$station.id, api.key, cache)
  if (is.null(m) || !nrow(m))
    return(list(d = d, types = character(0),
                note = sprintf("%s always 0 over the dates, and the past 12 months could not be read - kept.", paste(zero, collapse = ", "))))
  gone <- character(0); txt <- character(0)
  for (t in zero) {
    v <- m[[t]]; n.pos <- sum(!is.na(v) & v > 0)
    if (n.pos == 0) { d[[t]] <- NA; gone <- c(gone, t)
      txt <- c(txt, sprintf("%s always 0 over the dates and 0 in every month of the past 12 (%s to %s) - no sensor, not used",
                            t, m$month[1], m$month[nrow(m)]))
    } else txt <- c(txt, sprintf("%s always 0 over the dates but above 0 in %d of the past %d months (e.g. %s: %s a day) - kept (dry spell)",
                                 t, n.pos, nrow(m), m$month[which(v > 0)[1]], format(signif(v[which(v > 0)[1]], 3))))
  }
  list(d = d, types = gone, note = paste(txt, collapse = "; "))
}

#' A station's monthly averages over the past 12 months (internal)
#'
#' PWS daily summaries (\code{/v2/pws/history/daily}, up to 31 days per
#' call), one call per calendar month for the 12 months up to today,
#' averaged per month. Kept in \code{cache} (one look-up per station per
#' run).
#' @return Data frame: \code{$month} (\code{YYYY-MM}) and the daily
#'   average of \code{Precip.} (inches), \code{Solar}, \code{UV},
#'   \code{Wind Speed}, \code{Wind Gust}; \code{NULL} when nothing could
#'   be read.
#' @noRd
wu.monthly <- function(id, api.key, cache, today = Sys.Date()) {
  key <- paste0("monthly:", id)
  if (exists(key, envir = cache, inherits = FALSE)) return(get(key, envir = cache))
  first <- as.Date(format(today, "%Y-%m-01"))
  starts <- seq(first, by = "-1 month", length.out = 12)[12:1]
  num <- function(x) if (is.null(x)) NA_real_ else suppressWarnings(as.numeric(x))
  rows <- list()
  for (k in seq_along(starts)) {
    e <- min(today, seq(starts[k], by = "1 month", length.out = 2)[2] - 1)
    j <- wu.fetch(sprintf("https://api.weather.com/v2/pws/history/daily?stationId=%s&format=json&units=e&numericPrecision=decimal&startDate=%s&endDate=%s&apiKey=%s",
                          utils::URLencode(id, reserved = TRUE), format(starts[k], "%Y%m%d"), format(e, "%Y%m%d"), api.key))
    o <- j$observations
    if (is.null(o) || NROW(o) == 0) next
    im <- o$imperial
    mn <- function(x) { x <- num(x); if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE) }
    rows[[length(rows) + 1]] <- data.frame(month = format(starts[k], "%Y-%m"), `Precip.` = mn(im$precipTotal),
                                           Solar = mn(o$solarRadiationHigh), UV = mn(o$uvHigh),
                                           `Wind Speed` = mn(im$windspeedHigh), `Wind Gust` = mn(im$windgustHigh),
                                           check.names = FALSE, stringsAsFactors = FALSE)
  }
  m <- if (length(rows)) do.call(rbind, rows) else NULL
  assign(key, m, envir = cache)
  m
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


#' Sunrise and sunset (UTC) for dates at a latitude / longitude (internal)
#'
#' The NOAA / astronomy-answers algorithm of batz.generate_suntimes.arulist()
#' (-0.833 degrees, anchored at UTC noon of the date).
#' @noRd
wu.sun.utc <- function(date, lat, lon) {
  rad <- pi / 180; J1970 <- 2440588; J2000 <- 2451545; e <- rad * 23.4397; J0 <- 0.0009
  anchor <- as.POSIXct(paste(format(as.Date(date)), "12:00:00"), tz = "UTC")
  d <- as.numeric(anchor) / 86400 - 0.5 + J1970 - J2000
  lw <- rad * -lon; phi <- rad * lat
  n <- round(d - J0 - lw / (2 * pi))
  ds <- J0 + lw / (2 * pi) + n
  M <- rad * (357.5291 + 0.98560028 * ds)
  L <- M + rad * (1.9148 * sin(M) + 0.02 * sin(2 * M) + 0.0003 * sin(3 * M)) + rad * 102.9372 + pi
  dec <- asin(sin(e) * sin(L))
  Jnoon <- J2000 + ds + 0.0053 * sin(M) - 0.0069 * sin(2 * L)
  w <- suppressWarnings(acos((sin(-0.833 * rad) - sin(phi) * sin(dec)) / (cos(phi) * cos(dec))))
  a <- J0 + (w + lw) / (2 * pi) + n
  Jset <- J2000 + a + 0.0053 * sin(M) - 0.0069 * sin(2 * L)
  Jrise <- Jnoon - (Jset - Jnoon)
  tj <- function(j) as.POSIXct((j + 0.5 - J1970) * 86400, origin = "1970-01-01", tz = "UTC")
  data.frame(sunrise = tj(Jrise), sunset = tj(Jset))
}

#' Nights that meet the survey weather conditions (internal)
#'
#' For each night d0..d1, the window 30 minutes before sunset to 4.5 hours
#' after sunset (sunset at the site's latitude / longitude) must have: the
#' lowest temperature 10 C or higher, the highest wind speed below 4 m/s, and
#' rain for no more than 30 minutes (a record with precipitation since the
#' station's previous record counts the time since that record, at most 60
#' minutes; the station with the most rain minutes is used). The records of
#' every station picked for the job are used; a night with no temperature or
#' wind record in the window does not count.
#' @return list(dates = Date vector of the nights that meet them)
#' @noRd
wu.compliance <- function(dl, lat, lon, d0, d1) {
  nights <- seq(as.Date(d0), as.Date(d1), by = "day")
  out <- list(dates = as.Date(character(0)),
              nights = data.frame(night = nights, window.start = as.POSIXct(NA, tz = "UTC")[rep(1, length(nights))],
                                  window.end = as.POSIXct(NA, tz = "UTC")[rep(1, length(nights))], temperature.min_c = NA_real_,
                                  wind.max_ms = NA_real_, rain.minutes = NA_real_, ok = FALSE))
  if (!length(dl) || is.na(lat) || is.na(lon)) return(out)
  num <- function(x) suppressWarnings(as.numeric(x))
  recs <- do.call(rbind, lapply(dl, function(x) {
    t <- as.POSIXct(x$date.time_utc, tz = "UTC")
    o <- order(t); t <- t[o]
    gap <- c(NA, as.numeric(diff(t), units = "mins")); gap <- pmin(gap, 60); gap[is.na(gap)] <- 0
    p <- if ("Precip. interval" %in% names(x)) num(x[["Precip. interval"]])[o] else rep(NA_real_, length(o))
    data.frame(st = x$station.code[o], t = t,
               temp.c = (num(x$Temperature)[o] - 32) * 5 / 9,                         # downloaded in F
               wind.ms = if ("Wind Speed" %in% names(x)) num(x[["Wind Speed"]])[o] * 0.44704 else NA_real_,   # mph
               rain.min = ifelse(!is.na(p) & p > 0, gap, 0), stringsAsFactors = FALSE)
  }))
  sun <- wu.sun.utc(nights, lat, lon)
  nt <- out$nights
  nt$window.start <- sun$sunset - 30 * 60; nt$window.end <- sun$sunset + 4.5 * 3600
  for (k in seq_along(nights)) {
    if (is.na(sun$sunset[k])) next
    r <- recs[recs$t >= nt$window.start[k] & recs$t <= nt$window.end[k], , drop = FALSE]
    if (!nrow(r)) next
    if (any(!is.na(r$temp.c))) nt$temperature.min_c[k] <- min(r$temp.c, na.rm = TRUE)
    if (any(!is.na(r$wind.ms))) nt$wind.max_ms[k] <- max(r$wind.ms, na.rm = TRUE)
    nt$rain.minutes[k] <- max(tapply(r$rain.min, r$st, sum))
  }
  nt$ok <- !is.na(nt$temperature.min_c) & !is.na(nt$wind.max_ms) & nt$temperature.min_c >= 10 & nt$wind.max_ms < 4 &
    !is.na(nt$rain.minutes) & nt$rain.minutes <= 30
  out$nights <- nt
  out$dates <- nights[nt$ok]
  out
}

#' Check plots of compliant / all nights, one set per station (internal, printed only)
#' @noRd
wu.plot.compliance <- function(wd, al, jobs, wl, plot.compliance, plot.all, FN) {
  for (stc in unique(wd$station.code)) {
    rows <- which(vapply(al$job, function(j) any(jobs[[j]]$list$station.code == stc), logical(1)))
    if (!length(rows)) next
    title <- paste(unique(unlist(strsplit(al$aru.label[rows], ";"))), collapse = ", ")
    own <- function(col, alt) { v <- if (col %in% names(al)) wu.parse.date(al[[col]]) else alt; v[is.na(v)] <- alt[is.na(v)]; v }
    r0 <- own("date.start", al$date.start_weather); r1 <- own("date.end", al$date.end_weather)
    alln <- sort(unique(do.call(c, lapply(rows, function(r) seq(r0[r], r1[r], by = "day")))))      # the ARUs' own nights
    comp <- sort(unique(do.call(c, lapply(rows, function(r) { d <- jobs[[al$job[r]]]$comp$dates; d[d >= r0[r] & d <= r1[r]] }))))
    d <- wd[wd$station.code == stc, , drop = FALSE]
    tz <- unname(unlist(lapply(al$job[rows], function(j) jobs[[j]]$tz[stc]))); tz <- tz[!is.na(tz) & nzchar(tz)][1]
    if (is.na(tz)) tz <- Sys.timezone()
    lat <- suppressWarnings(as.numeric(d$station.latitude[1])); lon <- suppressWarnings(as.numeric(d$station.longitude[1]))
    days <- seq(min(alln) - 1, max(alln) + 1, by = "day")
    su <- wu.sun.utc(days, lat, lon)
    st <- data.frame(aru.name = stc, date = format(days), latitude = lat, longitude = lon,
                     sunset = format(su$sunset, "%Y-%m-%d %H:%M:%S", tz = tz),
                     sunrise = format(su$sunrise, "%Y-%m-%d %H:%M:%S", tz = tz), time.zone = tz, stringsAsFactors = FALSE)
    draw <- function(nights, what, mark) {
      if (!length(nights)) { cat(sprintf("NOTE: %s - %s: no %s to plot.\n", FN, stc, what)); return(invisible()) }
      r <- utils::capture.output(p <- batz.plot.line_weather.daily(data = d, suntimes = st, aes.plotopts = NULL, save.auto = FALSE,
                                                                     dir.save = NULL, nights.auto = FALSE, nights.manual = format(nights),
                                                                     panels = 8, time.start_monitoring = "-30 Sunset",
                                                                     time.end_monitoring = "300 minutes"))
      lab <- if (mark) function(v) ifelse(as.character(v) %in% format(comp), paste0("**** ", v, " ****"), as.character(v)) else function(v) as.character(v)
      for (g in unlist(p$plots, recursive = FALSE)) {
        g <- g + ggplot2::facet_wrap(~night.label, ncol = 2, drop = TRUE, labeller = ggplot2::as_labeller(lab)) +
          ggplot2::labs(title = title, subtitle = sprintf("%s - %s", stc, what))
        print(g)
      }
    }
    if (plot.compliance) draw(comp, "nights meeting the weather conditions", FALSE)
    if (plot.all) draw(alln, "all nights (**** = meets the weather conditions)", TRUE)
  }
  invisible()
}
