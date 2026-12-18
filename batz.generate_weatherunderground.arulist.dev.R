# =============================================================================
# batz.generate_weatherunderground.arulist.dev.R  -  dev/test script
# (was batz.generate_weatherstation.data.dev.R; renamed 2026-11-25, per Josh)
# Keep this file OUTSIDE the package's R/ folder.
#
# Reads an ARU list (*arulist.csv) the same way as batz.generate_suntimes.arulist(),
# picks the nearest Weather Underground stations for each ARU and downloads their
# data over the ARU's dates. Data already downloaded for a previous ARU (same
# station and days) is reused, and the ARU is added to $aru.name / $aru.label.
# Needs: jsonlite, openxlsx, and an API key set once per session (never saved in
# a script that goes to GitHub):  Sys.setenv(WU_API_KEY = "<key>")
# Every API call is spaced 2 s apart - keep the date ranges short while testing.
# =============================================================================
library(Batz)                    # install the current version first: pak::pak("jogui001/Batz")

dir.t <- file.path(tempdir(), "wu_arulist_test")
dir.create(file.path(dir.t, "al"), recursive = TRUE, showWarnings = FALSE)
## Clerk and SugarHill are ~0.5 km apart (sun region Bristol); bri is ~ 15 km away.
## Dates: $sunregion_date.start/end, else $date.start/end (as in batz.generate_suntimes.arulist)
al <- data.frame(aru.name = c("Clerk", "SugarHill", "bri"), aru.label = c("Clerk-N", "SugarHill-S", "BRI"),
                 longitude = c(-71.7364705, -71.73053717, -70.28145797545827),
                 latitude = c(43.59224283, 43.59525033, 43.687683883908406),
                 date.start = c("6/26/2026", "6/27/2026", "7/1/2026"), date.end = c("6/27/2026", "6/28/2026", "7/2/2026"),
                 aru.schedule = "USFWS.compliance", time.zone = "America/New_York",
                 sunregion = c("Bristol", "Bristol", "bri"),
                 sunregion.longitude = c(-71.7335, -71.7335, -70.28145797545827),
                 sunregion.latitude = c(43.5937, 43.5937, 43.687683883908406),
                 sunregion_date.start = "", sunregion_date.end = "")
write.csv(al, file.path(dir.t, "al", "test.arulist.csv"), row.names = FALSE)

## ---- TEST 0 (offline, no API key): mocked stations and downloads -----------------
## checks the unique-coordinate lookup, the reuse of downloaded days, the ";" ARU
## lists and the "more than one station" log columns.
local({
  ns <- asNamespace("Batz"); old <- mget(c("wu.cover", "wu.info", "wu.download"), envir = ns)
  on.exit(for (f in names(old)) assignInNamespace(f, old[[f]], ns))
  op <- options(batz.wu.pause = 0); on.exit(options(op), add = TRUE)
  got <- new.env(); got$calls <- character(0)
  st <- data.frame(station.id = c("S1", "S2"), station.type = "pws", station.country = "US", station.tz = "America/New_York",
                   station.name = c("one", "two"), station.area = "NH", station.latitude = c(43.60, 43.61),
                   station.longitude = c(-71.73, -71.74), stringsAsFactors = FALSE)
  assignInNamespace("wu.cover", function(lat, lon, p, r.max, ...) list(stations = st, covered = r.max), ns)
  assignInNamespace("wu.info", function(id, ...) list(name = id, code = id, datatypes = "Temperature; Solar", sample.interval = 5), ns)
  assignInNamespace("wu.download", function(id, type, country, tz, d0, d1, api.key) {
    got$calls <- c(got$calls, sprintf("%s %s to %s", id, d0, d1))
    g <- expand.grid(h = sprintf("%02d:00:00", 0:23), d = format(seq(d0, d1, by = "day")), stringsAsFactors = FALSE)
    x <- data.frame(date.time = paste(g$d, g$h), date.time_utc = paste(g$d, g$h), Temperature = 70, `Dew Point` = NA,
                    Humidity = NA, Wind = NA, `Wind Speed` = NA, `Wind Gust` = NA, Pressure = NA, `Precip.` = 0, UV = NA,
                    Solar = 100, Condition = NA, Visibility = NA, check.names = FALSE, stringsAsFactors = FALSE)
    if (id == "S1") x$Solar[substr(x$date.time, 1, 10) == "2026-06-27"] <- NA          # S1 has no Solar on 6/27
    x
  }, ns)
  w0 <- batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), sunregion = TRUE, api.key = "offline",
                                                 weather.type = c("Temperature", "Solar"), weather.patched = TRUE,
                                                 station.max = 2, save.auto = FALSE, data.check = FALSE)
  print(got$calls)
  print(w0$log[, c("aru.name", "site", "stations.picked", "stations.multiple", "stations.multiple_detail", "data.reused")])
  stopifnot(sum(grepl("^S1 2026-06-26", got$calls)) == 1,                # 6/26-6/27 downloaded once ...
            any(got$calls == "S1 2026-06-28 to 2026-06-28"),               # ... SugarHill only adds 6/28
            w0$log$stations.multiple[1:2] == "yes",                          # S2 filled Solar on 6/27
            grepl("S1 \\(1 of 2 day", w0$log$data.reused[2]),
            any(w0$weatherstation.data$aru.name == "Clerk;SugarHill"),
            any(w0$weatherstation.data$aru.label == "Clerk-N;SugarHill-S"),
            !anyDuplicated(w0$weatherstation.data[, c("station.code", "date.time_utc")]))
  cat("TEST 0 passed\n")
})

## ---- TEST 0b (offline): a station that sends 0 for a sensor it does not have ----------
## S1 (nearest) reports Precip. = 0 at every reading over the dates. Its past 12 months of
## daily summaries decide: 0 in every month = no rain gauge (S1 skipped, S2 picked);
## rain in some month = a dry spell (S1 kept).
local({
  ns <- asNamespace("Batz"); old <- mget(c("wu.cover", "wu.info", "wu.download", "wu.fetch"), envir = ns)
  on.exit(for (f in names(old)) assignInNamespace(f, old[[f]], ns))
  op <- options(batz.wu.pause = 0); on.exit(options(op), add = TRUE)
  got <- new.env(); got$gauge <- FALSE; got$monthly <- character(0)
  st <- data.frame(station.id = c("S1", "S2"), station.type = "pws", station.country = "US", station.tz = "America/New_York",
                   station.name = c("one", "two"), station.area = "NH", station.latitude = c(43.60, 43.61),
                   station.longitude = c(-71.73, -71.74), stringsAsFactors = FALSE)
  assignInNamespace("wu.cover", function(lat, lon, p, r.max, ...) list(stations = st, covered = r.max), ns)
  assignInNamespace("wu.info", function(id, ...) list(name = id, code = id, datatypes = "Temperature; Precip.", sample.interval = 5), ns)
  assignInNamespace("wu.download", function(id, type, country, tz, d0, d1, api.key) {
    g <- expand.grid(h = sprintf("%02d:00:00", 0:23), d = format(seq(d0, d1, by = "day")), stringsAsFactors = FALSE)
    x <- data.frame(date.time = paste(g$d, g$h), date.time_utc = paste(g$d, g$h), Temperature = 70, `Dew Point` = NA,
                    Humidity = NA, Wind = NA, `Wind Speed` = NA, `Wind Gust` = NA, Pressure = NA, `Precip.` = 0, UV = NA,
                    Solar = NA, Condition = NA, Visibility = NA, check.names = FALSE, stringsAsFactors = FALSE)
    if (id == "S2") x$`Precip.`[x$date.time >= "2026-06-10 18:00:00" & x$date.time <= "2026-06-10 20:00:00"] <- 0.1
    x
  }, ns)
  assignInNamespace("wu.fetch", function(url) {                   # daily summaries: 30 days a month
    stopifnot(grepl("/v2/pws/history/daily", url))
    id <- sub(".*stationId=([^&]+).*", "\\1", url); got$monthly <- c(got$monthly, id)
    pr <- rep(0, 30); if (got$gauge) pr[5] <- 0.3
    list(observations = data.frame(solarRadiationHigh = NA, uvHigh = NA,
                                   imperial = I(data.frame(precipTotal = pr, windspeedHigh = NA, windgustHigh = NA))))
  }, ns)
  run <- function() capture.output(w <<- batz.generate_weatherunderground.arulist(data = al[1, ], sunregion = FALSE, api.key = "offline",
                       weather.type = c("Temperature", "Precip."), station.max = 1,
                       date.start = "2026-06-01", date.end = "2026-06-30", save.auto = FALSE, data.check = FALSE))
  w <- NULL
  out <- run()                                                     # no rain gauge
  print(w$log[, c("aru.name", "stations.picked", "stations.skipped")])
  stopifnot(grepl("^S2", w$log$stations.picked[1]),
            grepl("S1 \\(no Precip\\. for the dates; Precip\\. 0 in every month of the past 12: no sensor\\)", w$log$stations.skipped[1]),
            any(grepl("S1: Precip\\. always 0 over the dates and 0 in every month of the past 12", out)),
            sum(got$monthly == "S1") == 12, !any(got$monthly == "S2"))      # 12 calls, only for the all-0 station
  got$gauge <- TRUE; got$monthly <- character(0)
  out <- run()                                                     # a dry month, but the gauge works
  stopifnot(grepl("^S1", w$log$stations.picked[1]),
            any(grepl("S1: Precip\\. always 0 over the dates but above 0 in 12 of the past 12 months .* kept \\(dry spell\\)", out)))
  cat("TEST 0b passed\n")
})

## ---- TEST 0c (offline): data.check - a station's values against its neighbours ------
## S1 (nearest) reads 30 C too warm every day; S2 is fine. The neighbours N1-N5 are within
## 5 km of each. data.check = TRUE, skip.stations = TRUE: S1 is flagged and skipped, S2 picked.
local({
  ns <- asNamespace("Batz"); old <- mget(c("wu.cover", "wu.info", "wu.download", "wu.fetch", "wu.near"), envir = ns)
  on.exit(for (f in names(old)) assignInNamespace(f, old[[f]], ns))
  op <- options(batz.wu.pause = 0); on.exit(options(op), add = TRUE)
  got <- new.env(); got$calls <- character(0); got$faulty <- character(0)
  st <- data.frame(station.id = c("S1", "S2"), station.type = "pws", station.country = "US", station.tz = "America/New_York",
                   station.name = c("one", "two"), station.area = "NH", station.latitude = c(43.60, 43.61),
                   station.longitude = c(-71.73, -71.74), stringsAsFactors = FALSE)
  nb <- data.frame(station.id = c("S1", "S2", paste0("N", 1:5)), station.name = NA, station.area = "NH", station.type = "pws",
                   station.country = "US", station.tz = "America/New_York",
                   station.latitude = c(43.60, 43.61, 43.601, 43.602, 43.603, 43.604, 43.70), station.longitude = -71.735,
                   stringsAsFactors = FALSE)                                      # N5 is ~11 km away: never used
  assignInNamespace("wu.cover", function(lat, lon, p, r.max, ...) list(stations = st, covered = r.max), ns)
  assignInNamespace("wu.near", function(lat, lon, product, api.key) nb, ns)
  assignInNamespace("wu.info", function(id, ...) list(name = id, code = id, datatypes = "Temperature; Precip.", sample.interval = 5), ns)
  assignInNamespace("wu.download", function(id, type, country, tz, d0, d1, api.key) {
    g <- expand.grid(h = sprintf("%02d:00:00", 0:23), d = format(seq(d0, d1, by = "day")), stringsAsFactors = FALSE)
    data.frame(date.time = paste(g$d, g$h), date.time_utc = paste(g$d, g$h), Temperature = 70, `Dew Point` = NA,
               Humidity = NA, Wind = NA, `Wind Speed` = NA, `Wind Gust` = NA, Pressure = NA, `Precip.` = 0.1, UV = NA,
               Solar = NA, Condition = NA, Visibility = NA, check.names = FALSE, stringsAsFactors = FALSE)
  }, ns)
  assignInNamespace("wu.fetch", function(url) {                        # daily summaries, metric
    stopifnot(grepl("/v2/pws/history/daily", url), grepl("units=m", url))
    id <- sub(".*stationId=([^&]+).*", "\\1", url); got$calls <- c(got$calls, id)
    a <- as.Date(sub(".*startDate=(\\d{8}).*", "\\1", url), "%Y%m%d"); b <- as.Date(sub(".*endDate=(\\d{8}).*", "\\1", url), "%Y%m%d")
    dd <- seq(a, b, by = "day"); n <- length(dd)
    hot <- if (id %in% c("S1", got$faulty)) 30 else 0
    list(observations = data.frame(obsTimeLocal = paste(dd, "23:59:59"),
                                   metric = I(data.frame(tempAvg = rep(20 + hot, n), tempHigh = 26 + hot, tempLow = 14 + hot,
                                                         precipTotal = 2, windspeedAvg = 5, windspeedHigh = 20, windspeedLow = 0))))
  }, ns)
  run <- function(...) capture.output(w <<- batz.generate_weatherunderground.arulist(data = al[1, ], sunregion = FALSE, api.key = "offline",
                       weather.type = c("Temperature", "Precip."), station.max = 1,
                       date.start = "2026-06-01", date.end = "2026-06-30", save.auto = FALSE, ...))
  w <- NULL
  out <- run()
  print(w$data.check[, c("station.code", "value.checked", "days.checked", "days.outside", "difference.mean", "result")])
  stopifnot(grepl("^S2", w$log$stations.picked[1]),
            grepl("S1 \\(data.check: flagged - temperature.c_avg outside \\+/-2 on 7 of 7 days", w$log$stations.skipped[1]),
            grepl("^S1: flagged", w$log$data.check[1]), grepl("S2: ok \\(7 day\\(s\\), 4 station\\(s\\)\\)", w$log$data.check[1]),
            !any(grepl("N5", w$data.check$stations.compared)),                    # beyond distance.check
            all(w$data.check$days.checked == 7),                                 # day.check = 7, interval.check = "random"
            setequal(w$data.check$value.checked, c("temperature.c_avg", "temperature.c_max", "temperature.c_min", "precipitation.mm_day")),
            any(grepl("flagged by data.check", out)))
  ## skip.stations = FALSE: S1 flagged but kept
  run(skip.stations = FALSE)
  stopifnot(grepl("^S1", w$log$stations.picked[1]), grepl("^S1: flagged", w$log$data.check[1]))
  ## flag.check = 1: never flagged (outside on 7 of 7 days is not more than 100%)
  run(flag.check = 1)
  stopifnot(grepl("^S1", w$log$stations.picked[1]), all(w$data.check$result == "ok"))
  ## month / consecutive: 7 days from each 30-day window (30 days -> 1 window); day.check = "" = all 30 days
  run(interval.check = "month", sample.check = "consecutive")
  stopifnot(all(w$data.check$days.checked == 7), grepl("^2026-06-01;2026-06-02", w$data.check$dates.checked[1]))
  run(day.check = "")
  stopifnot(all(w$data.check$days.checked == 30))
  ## distance.check too small: fewer than 3 stations, not checked (NOTE), S1 kept
  out <- run(distance.check = 0.01)
  stopifnot(grepl("^S1", w$log$stations.picked[1]), grepl("not checked - 0 other station\\(s\\) within 0.01 km, 3 needed", w$log$data.check[1]),
            any(grepl("S1: data.check not run - 0 other station\\(s\\) within 0.01 km, 3 needed", out)))
  ## median: one faulty neighbour (N1, +30 C) does not move it - S1 still flagged, S2 ok
  got$faulty <- "N1"; run()
  stopifnot(grepl("^S2", w$log$stations.picked[1]), grepl("S2: ok", w$log$data.check[1]),
            all(w$data.check$result[w$data.check$station.code == "S2"] == "ok"))
  got$faulty <- character(0)
  ## station.check = 6: only 5 other stations within 5 km - checked against those, NOTE
  out <- run(station.check = 6)
  stopifnot(any(grepl("only 5 of station.check = 6 station\\(s\\) found within 5 km", out)),
            !any(grepl("N5", w$data.check$stations.compared)))
  ## distance.check = "": no distance limit - N5 (~11 km) is used
  run(station.check = 6, distance.check = "")
  stopifnot(any(grepl("N5", w$data.check$stations.compared)))
  e <- try(run(station.check = 2), silent = TRUE); stopifnot(grepl("station.check must be one whole number >= 3", e))
  ## data.check = FALSE: no daily-summary calls
  got$calls <- character(0); run(data.check = FALSE)
  stopifnot(!length(got$calls), grepl("^S1", w$log$stations.picked[1]), w$log$data.check[1] == "not run (data.check = FALSE)")
  e <- try(run(flag.check = 2), silent = TRUE); stopifnot(grepl("flag.check must be a proportion", e))
  cat("TEST 0c passed\n")
})

## ---- TEST 1: sunregion = TRUE (default) - stations found from $sunregion ----------
w1 <- batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), station.max = 2, dir.save = dir.t, project.name = "Bristol NH")
w1$weatherstation.list
w1$log[, c("aru.name", "site", "date.start_weather", "date.end_weather", "status", "stations.picked",
           "stations.multiple", "stations.multiple_detail", "data.reused")]
table(w1$weatherstation.data$aru.name)       # 6/27 records: "Clerk;SugarHill"
stopifnot(identical(names(w1$weatherstation.data)[1:8],
                    c("project.name", "aru.name", "aru.label", "station.name", "station.code", "station.area", "station.latitude", "station.longitude")),
          identical(w1$log$site, c("Bristol", "Bristol", "bri")),
          identical(openxlsx::getSheetNames(w1$file), c("data", "settings", "data.check", "function.inputs", "log")),
          grepl("^Bristol-NH_weatherdata_20260626to20260702_\\d{14}\\.xlsx$", basename(w1$file)))

## ---- TEST 2: sunregion = FALSE - stations found from $aru.name / $latitude / $longitude ----
w2 <- batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), sunregion = FALSE, station.max = 1, save.auto = FALSE)
stopifnot(identical(w2$log$site, c("Clerk", "SugarHill", "bri")))
w2$log[, c("aru.name", "site.latitude", "site.longitude", "stations.picked", "data.reused")]

## ---- TEST 3: patched from several stations - the log says which ARUs needed more than one ----
w3 <- batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), station.max = 5, weather.patched = TRUE,
                                               weather.type = c("Temperature", "Solar", "UV"), save.auto = FALSE)
w3$log[, c("aru.name", "stations.multiple", "stations.multiple_detail")]

## ---- TEST 4: date.start / date.end replace the ARU list's dates; airports; units ----
w4 <- batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), station.max = 1, station.type = "airport",
                                               weather.type = c("Temperature", "Wind Speed", "Condition"), units = "both",
                                               date.start = "2026-07-01", date.end = "2026-07-01", save.auto = FALSE)
stopifnot(all(w4$log$date.start_weather == "2026-07-01"))
names(w4$weatherstation.data)

## ---- TEST 5: errors (no API calls) -------------------------------------------------
try(batz.generate_weatherunderground.arulist(dir.load = dir.t, load.pattern = "*nothing.csv", api.key = "x"))      # no files
try(batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), date.start = "2026-07-01", api.key = "x"))   # date.end missing
try(batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), weather.type = "Rain", api.key = "x"))
write.csv(al[c("aru.name", "date.start", "date.end")], file.path(dir.t, "no.coords.arulist.csv"), row.names = FALSE)
try(batz.generate_weatherunderground.arulist(dir.load = dir.t, load.pattern = "no.coords.arulist.csv", api.key = "x"))   # missing headers
e <- try(batz.generate_weatherunderground.arulist(dir.load = file.path(dir.t, "al"), api.key = "x", plot = TRUE), silent = TRUE)
stopifnot(grepl("unknown argument\\(s\\): plot", e))

## ---- TEST 6: data = an ARU list already in R; date.start / date.end rules (2026-11-30) ----
aru.list <- read.csv(file.path(dir.t, "al", "test.arulist.csv"), colClasses = "character")
w6 <- batz.generate_weatherunderground.arulist(data = aru.list, station.max = 1, save.auto = FALSE)     # same as reading the file
stopifnot(identical(w6$log$aru.name, c("Clerk", "SugarHill", "bri")))
## only date.start given: date.end still comes from the ARU list
w6b <- batz.generate_weatherunderground.arulist(data = aru.list, station.max = 1, date.start = "2026-06-27", save.auto = FALSE)
stopifnot(all(w6b$log$date.start_weather == "2026-06-27"), identical(w6b$log$date.end_weather, c("2026-06-27", "2026-06-28", "2026-07-02")))
## date.end in the future: today is used -> "date.end (...) are still in the future. Used current date for date.end (...)"
w6c <- batz.generate_weatherunderground.arulist(data = aru.list, station.max = 1, date.start = format(Sys.Date() - 1),
                                                date.end = format(Sys.Date() + 30), save.auto = FALSE)
stopifnot(all(w6c$log$date.end_weather == format(Sys.Date())))
## both in the future: stops (no API call) -> "date.end (...) and date.start (...) are still in the future, can't run code."
e <- try(batz.generate_weatherunderground.arulist(data = aru.list, date.start = format(Sys.Date() + 10),
                                                  date.end = format(Sys.Date() + 20), api.key = "x"), silent = TRUE)
stopifnot(grepl("are still in the future, can't run code", e))

## ---- survey weather conditions (log $compliance.nights_count / _dates) - no API call ----
## 30 min before sunset to 4.5 h after: min temperature >= 10 C, max wind < 4 m/s, rain <= 30 min
lat <- 42.07; lon <- -72.35
mk <- function(day, tempF, windmph, rainmin) {
  ss <- Batz:::wu.sun.utc(as.Date(day), lat, lon)$sunset
  t <- seq(ss - 3600, ss + 6 * 3600, by = 300)
  p <- rep(0, length(t)); if (rainmin > 0) p[which(t > ss)[seq_len(rainmin / 5)]] <- 0.01
  data.frame(station.code = "S1", date.time_utc = format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC"), Temperature = tempF,
             `Wind Speed` = windmph, `Precip. interval` = p, check.names = FALSE)
}
dl <- list(rbind(mk("2026-06-01", 60, 2, 0),    # meets them
                 mk("2026-06-02", 45, 2, 0),    # 7 C: too cold
                 mk("2026-06-03", 60, 2, 40),   # 40 min of rain
                 mk("2026-06-04", 60, 12, 0),   # 5.4 m/s: too windy
                 mk("2026-06-05", 60, 2, 25)))  # 25 min of rain: meets them
cmp <- Batz:::wu.compliance(dl, lat, lon, as.Date("2026-06-01"), as.Date("2026-06-06"))   # 06-06: no records
stopifnot(identical(format(cmp$dates), c("2026-06-01", "2026-06-05")))
stopifnot(abs(as.numeric(difftime(as.POSIXct("2026-06-01 20:19:44", tz = "America/New_York"),
                                  Batz:::wu.sun.utc(as.Date("2026-06-01"), lat, lon)$sunset, units = "mins"))) < 2)
stopifnot(all(c("plot.all", "plot.compliance") %in% names(formals(batz.generate_weatherunderground.arulist))))
cat("compliance tests passed\n")
## failed nights: why each night failed (failed.nights tab)
nt <- cmp$nights[!cmp$nights$ok, ]
stopifnot(identical(format(nt$night), c("2026-06-02", "2026-06-03", "2026-06-04", "2026-06-06")),
          round(nt$temperature.min_c[1], 1) == 7.2, nt$rain.minutes[2] > 30, nt$wind.max_ms[3] >= 4, is.na(nt$temperature.min_c[4]))
cat("failed-night tests passed\n")
