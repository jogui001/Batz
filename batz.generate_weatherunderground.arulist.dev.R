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
  w0 <- batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), sunregion = TRUE, api.key = "offline",
                                                 weather.type = c("Temperature", "Solar"), weather.patched = TRUE,
                                                 station.max = 2, save.auto = FALSE)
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

## ---- TEST 1: sunregion = TRUE (default) - stations found from $sunregion ----------
w1 <- batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), station.max = 2, dir.save = dir.t, project.name = "Bristol NH")
w1$weatherstation.list
w1$log[, c("aru.name", "site", "date.start_weather", "date.end_weather", "status", "stations.picked",
           "stations.multiple", "stations.multiple_detail", "data.reused")]
table(w1$weatherstation.data$aru.name)       # 6/27 records: "Clerk;SugarHill"
stopifnot(identical(names(w1$weatherstation.data)[1:8],
                    c("project.name", "aru.name", "aru.label", "station.name", "station.code", "station.area", "station.latitude", "station.longitude")),
          identical(w1$log$site, c("Bristol", "Bristol", "bri")),
          identical(openxlsx::getSheetNames(w1$file), c("Weatherdata", "settings", "log")),
          grepl("^Bristol-NH_weatherdata_20260626to20260702_\\d{14}\\.xlsx$", basename(w1$file)))

## ---- TEST 2: sunregion = FALSE - stations found from $aru.name / $latitude / $longitude ----
w2 <- batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), sunregion = FALSE, station.max = 1, save.auto = FALSE)
stopifnot(identical(w2$log$site, c("Clerk", "SugarHill", "bri")))
w2$log[, c("aru.name", "site.latitude", "site.longitude", "stations.picked", "data.reused")]

## ---- TEST 3: patched from several stations - the log says which ARUs needed more than one ----
w3 <- batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), station.max = 5, weather.patched = TRUE,
                                               weather.type = c("Temperature", "Solar", "UV"), save.auto = FALSE)
w3$log[, c("aru.name", "stations.multiple", "stations.multiple_detail")]

## ---- TEST 4: date.start / date.end replace the ARU list's dates; airports; units ----
w4 <- batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), station.max = 1, station.type = "airport",
                                               weather.type = c("Temperature", "Wind Speed", "Condition"), units = "both",
                                               date.start = "2026-07-01", date.end = "2026-07-01", save.auto = FALSE)
stopifnot(all(w4$log$date.start_weather == "2026-07-01"))
names(w4$weatherstation.data)

## ---- TEST 5: errors (no API calls) -------------------------------------------------
try(batz.generate_weatherunderground.arulist(dir.t, load.pattern = "*nothing.csv", api.key = "x"))      # no files
try(batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), date.start = "2026-07-01", api.key = "x"))   # date.end missing
try(batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), weather.type = "Rain", api.key = "x"))
write.csv(al[c("aru.name", "date.start", "date.end")], file.path(dir.t, "no.coords.arulist.csv"), row.names = FALSE)
try(batz.generate_weatherunderground.arulist(dir.t, load.pattern = "no.coords.arulist.csv", api.key = "x"))   # missing headers
e <- try(batz.generate_weatherunderground.arulist(file.path(dir.t, "al"), api.key = "x", plot = TRUE), silent = TRUE)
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
