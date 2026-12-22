## batz.generate.aru.list_log.vettsheets.dev.R
## Checks batz.generate.aru.list_log.vettsheets(): the ARU list worked out from
## log files and vetting sheets when there are no Survey123 forms.
## Made-up files are written to tempdir(); nothing of yours is changed.
library(Batz)

dir.t <- file.path(tempdir(), "aru.list_log.vettsheets"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)
new.dir <- function(x) { d <- file.path(dir.t, x); dir.create(d, recursive = TRUE, showWarnings = FALSE); d }
## an SM4 log: 3 records per monitoring night (20:00, 23:00, 05:00 next day)
w.log <- function(dir, aru, nights, lat = 45.9, lon = 68.6, card = "A") {
  nights <- as.Date(nights)
  d <- do.call(rbind, lapply(seq_along(nights), function(i) data.frame(
    DATE = format(nights[i] + c(0, 0, 1), "%Y-%b-%d"), TIME = c("20:00:00", "23:00:00", "05:00:00"), LAT = lat, NS = "N", LON = lon, EW = "W",
    `POWER(V)` = 5.5, `TEMP(C)` = 20, `#FILES` = 0, `#SCRUBBED` = 0, `MIC0 TYPE` = "U2", check.names = FALSE)))
  write.csv(d, file.path(dir, paste0(aru, "_", card, "_Summary.txt")), row.names = FALSE, quote = FALSE)
}
## a vetting sheet: one recording at 22:00 per aru / night
w.vet <- function(dir, name, aru, nights, lat = 45.9, lon = -68.6) {
  nights <- as.Date(nights)
  write.csv(data.frame(Filename = paste0(aru, "_", format(nights, "%Y%m%d"), "_220000_000.wav"), Lat = paste(lat, lon),
                       MonitoringNight = format(nights, "%m/%d/%Y"), `Species Manual ID` = "Epfu", SppAccp = "Epfu",
                       `WA|Kaleidoscope|Auto ID` = "EPTFUS", check.names = FALSE), file.path(dir, paste0(name, "_FinalVetted.csv")), row.names = FALSE)
}
dd <- function(from, n) as.Date(from) + seq_len(n) - 1
run <- function(d, ...) { out <- capture.output(r <- batz.generate.aru.list_log.vettsheets(project.name = "acme", dir.load = d, save.auto = FALSE, ...)); r$out <- out; r }

## ---- TEST 1: headers, dates, coordinates, the saved file -------------------
d1 <- new.dir("t1"); w.log(d1, "A1", dd("2026-06-05", 5)); w.vet(d1, "x", "A1", dd("2026-06-06", 2))
o1 <- new.dir("t1/out")
r <- batz.generate.aru.list_log.vettsheets(project.name = "acme test", dir.load = d1, dir.save = o1)
x <- as.data.frame(readxl::read_excel(r$file.arulist, "data"))
hdr <- c("aru.name", "aru.label", "aru.site", "longitude", "latitude", "date.start", "date.end", "aru.schedule", "time.zone", "sunregion",
         "sunregion.longitude", "sunregion.latitude", "sunregion_date.start", "sunregion_date.end")
stopifnot(identical(names(x), hdr), nrow(x) == 1, x$aru.name == "A1", x$aru.label == "A1", x$aru.site == "A1", x$sunregion == "A1",
          x$longitude == -68.6, x$latitude == 45.9, x$date.start == "6/5/2026", x$date.end == "6/10/2026",   # last record 05:00 on 6/10
          x$sunregion_date.start == "6/1/2026", x$sunregion_date.end == "6/30/2026", x$time.zone == "America/New_York",
          grepl("^acme-test_[0-9]{14}\\.arulist\\.xlsx$", basename(r$file.arulist)),
          identical(readxl::excel_sheets(r$file.arulist), c("data", "function.inputs", "log")))

## ---- TEST 2: same name, two deployments = two rows, one sun region point ----
d2 <- new.dir("t2"); w.log(new.dir("t2/first"), "B1", dd("2026-07-20", 2)); w.log(new.dir("t2/second"), "B1", dd("2026-07-24", 2), lat = 45.9002)
r <- run(d2)
stopifnot(nrow(r$arulist) == 2, identical(r$arulist$date.start, c("7/20/2026", "7/24/2026")), identical(r$arulist$date.end, c("7/22/2026", "7/26/2026")),
          length(unique(r$arulist$latitude)) == 2, length(unique(r$arulist$sunregion.latitude)) == 1, any(grepl("several deployments", r$out)))

## ---- TEST 3: A and B card / card change with no night missing = one deployment
d3 <- new.dir("t3"); w.log(d3, "C1", dd("2026-06-01", 5), card = "A"); w.log(d3, "C1", dd("2026-06-06", 5), card = "B")
r <- run(d3); stopifnot(nrow(r$arulist) == 1, r$arulist$date.start == "6/1/2026", r$arulist$date.end == "6/11/2026", r$log$nights.count == 10)

## ---- TEST 4: moved over 100 m the next night = a new deployment; over 1 km = NOTE
d4 <- new.dir("t4"); w.log(new.dir("t4/a"), "D1", dd("2026-06-01", 3)); w.log(new.dir("t4/b"), "D1", dd("2026-06-04", 3), lat = 45.95)
r <- run(d4); stopifnot(nrow(r$arulist) == 2, any(grepl("over 1 km", r$out)))

## ---- TEST 5: gaps inside one log file: 3 nights = same deployment, 10 nights = new
d5 <- new.dir("t5"); w.log(d5, "E1", c(dd("2026-06-01", 3), dd("2026-06-07", 3))); w.log(d5, "E2", c(dd("2026-06-01", 3), dd("2026-06-14", 3)))
r <- run(d5); stopifnot(sum(r$arulist$aru.name == "E1") == 1, sum(r$arulist$aru.name == "E2") == 2)

## ---- TEST 6: vetting sheet only (no log): quiet nights do not split, > 7 do -----
d6 <- new.dir("t6"); w.vet(d6, "v", "F1", as.Date(c("2026-06-01", "2026-06-06", "2026-06-20", "2026-06-21")))
r <- run(d6); stopifnot(nrow(r$arulist) == 2, identical(r$arulist$date.end, c("6/6/2026", "6/21/2026")), all(r$log$data.source == "vetting sheet"),
                        any(grepl("no log file for 2", r$out)), all(r$arulist$longitude == -68.6))

## ---- TEST 7: a second deployment whose log file is missing comes from the vetting sheet;
##              vetted recordings the night after the log lengthen the deployment
d7 <- new.dir("t7"); w.log(d7, "G1", dd("2026-06-01", 3)); w.vet(d7, "v", "g1", c(dd("2026-06-02", 3), dd("2026-06-20", 2)))
r <- run(d7); stopifnot(nrow(r$arulist) == 2, all(r$arulist$aru.name == "G1"), r$log$nights.count[1] == 4, r$log$data.source[2] == "vetting sheet")

## ---- TEST 8: header line repeated in the log, 0 / 0 coordinates -> not used -------
d8 <- new.dir("t8"); w.log(d8, "H1", dd("2026-06-01", 3)); f <- file.path(d8, "H1_A_Summary.txt"); l <- readLines(f)
l[3] <- sub("45.9,N,68.6", "0,N,0", l[3], fixed = TRUE); writeLines(c(l[1:4], l[1], l[5:length(l)]), f)
r <- run(d8); stopifnot(nrow(r$arulist) == 1, r$arulist$latitude == 45.9, r$log$log.records == 9)

## ---- TEST 9: date.buffer, pooled, blank project.name, stops --------------------------
r <- run(d2, date.buffer = "none"); stopifnot(identical(r$arulist$sunregion_date.start, r$arulist$date.start), identical(r$arulist$sunregion_date.end, r$arulist$date.end))
r <- run(d2, date.buffer = "2 month"); stopifnot(all(r$arulist$sunregion_date.start == "6/1/2026"), all(r$arulist$sunregion_date.end == "8/31/2026"))
r <- run(d2, date.buffer = "year"); stopifnot(all(r$arulist$sunregion_date.start == "1/1/2026"), all(r$arulist$sunregion_date.end == "12/31/2026"))
d9 <- new.dir("t9"); w.log(d9, "P1", dd("2026-06-01", 2), lat = 45); w.log(d9, "P2", dd("2026-06-01", 2), lat = 47)
r <- run(d9, sunregion = "pooled"); stopifnot(all(r$arulist$sunregion == "acme"), all(r$arulist$sunregion.latitude == 46))
out <- capture.output(r <- batz.generate.aru.list_log.vettsheets(project.name = "", dir.load = d2, save.auto = FALSE))
stopifnot(all(r$arulist$project.name == "unknown.check"), any(grepl("no project.name given", out)))
stops <- function(e, txt) stopifnot(inherits(e, "try-error"), grepl(txt, e))
stops(try(run(d2, load.pattern = "*nothing*.txt"), silent = TRUE), "no usable log file")
stops(try(run(d2, load.pattern = "*Summary*"), silent = TRUE), "must end in .txt")
stops(try(run(d2, sunregion = "x"), silent = TRUE), "discrete")
stops(try(run(d2, date.buffer = "x"), silent = TRUE), "date.buffer")

## ---- TEST 10: the next functions read the file ------------------------------------------
o10 <- new.dir("t10"); f <- batz.generate.aru.list_log.vettsheets(project.name = "acme", dir.load = d2, dir.save = o10)
st <- batz.generate_suntimes.arulist(dir.load = o10, save.auto = FALSE)
st <- st$aru.suntimes                                                  # both deployments, the same sun times each night
stopifnot(nrow(st) == 2 * 31, nrow(unique(st[c("sunregion", "date")])) == 31, nrow(unique(st[c("sunregion", "date", "sunset", "sunrise")])) == 31)
w.vet(o10, "b1", "B1", as.Date(c("2026-07-20", "2026-07-24", "2026-07-25")))
al <- f$arulist; al$aru.label <- c("first", "second")                      # each deployment's nights get its own label
v <- batz.merge_vetted.acoustics(aru.list = al, dir.load = o10, save.auto = FALSE, vetting.summary = FALSE)
stopifnot(identical(as.character(v$vetted.merged$aru.label), c("first", "second", "second")))

## ---- TEST 11: $aru.schedule from the log files, net ARUs ---------------------------------
## a log with a check every minute between two clock times (minutes from noon) each night
w.min <- function(dir, aru, nights, on, off, lat = 45.9, lon = 68.6) {
  nights <- as.Date(nights); off <- rep(off, length.out = length(nights))
  t <- do.call(c, lapply(seq_along(nights), function(i) as.POSIXct(paste(nights[i], "12:00:00"), tz = "UTC") + 60 * seq(on, off[i])))
  write.csv(data.frame(DATE = format(t, "%Y-%b-%d"), TIME = format(t, "%H:%M:%S"), LAT = lat, NS = "N", LON = lon, EW = "W", `POWER(V)` = 5.5, `TEMP(C)` = 20,
                       `#FILES` = 0, `#SCRUBBED` = 0, `MIC0 TYPE` = "U2", check.names = FALSE), file.path(dir, paste0(aru, "_A_Summary.txt")), row.names = FALSE, quote = FALSE)
}
d11 <- new.dir("t11"); n6 <- dd("2026-06-10", 6)                               # sunset about 20:25, sunrise about 04:45 (EDT)
w.min(d11, "S1", n6, 475, 1034)                                                # 19:55 to 05:14 = sunset-30 to sunrise+30
w.min(d11, "S2", n6, 475, c(rep(1034, 5), 700))                                # batteries run down on the last night
w.min(d11, "S3", n6, 0, 1439)                                                  # day and night
w.min(d11, "S4", n6, 600, 800)                                                 # fits no schedule
w.min(d11, "net1", dd("2026-06-10", 2), 475, 700); w.min(d11, "NET2", dd("2026-06-10", 1), 490, 720)
w.vet(d11, "x_Acoustics_Net_1", "NET2", dd("2026-06-10", 1)); w.vet(d11, "x_Batch", c("S1", "V1"), dd("2026-06-12", 2))
sc <- function(r) stats::setNames(r$arulist$aru.schedule, r$arulist$aru.name)
r <- run(d11, netting_aru.names = c(" NET1", "NOPE"), netting_sheets = "*Acoustics_Net_*"); s <- sc(r)
stopifnot(s[["S1"]] == "USFWS.compliance", s[["S2"]] == "USFWS.compliance", s[["S3"]] == "continuous", s[["S4"]] == "", s[["V1"]] == "",
          s[["net1"]] == "net.monitoring", s[["NET2"]] == "net.monitoring", r$log$schedule.nights[r$log$aru.name == "S1"] == "4 of 4",
          any(grepl("not found in the files: NOPE", r$out)), any(grepl("without a log file", r$out)), any(grepl("fits no schedule", r$out)))
s <- sc(run(d11)); stopifnot(s[["net1"]] == "", s[["NET2"]] == "", s[["S1"]] == "USFWS.compliance")   # net ARUs not named: blank, never USFWS.compliance
r <- run(d11, netting_sheets = "*nothing*"); stopifnot(any(grepl("no vetting sheet read matches netting_sheets", r$out)))

## ---- TEST 12: $aru.site shared by ARU names at the same place at different times --------------
st <- function(r) stats::setNames(r$arulist$aru.site, r$arulist$aru.name)
d12 <- new.dir("t12")
w.log(d12, "VIEW003", dd("2026-05-20", 5)); w.log(d12, "VIEW013", dd("2026-09-01", 5), lat = 45.90005)     # same place, later: VIEW
w.log(d12, "BILF014", dd("2026-09-01", 5), lat = 46.1); w.log(d12, "BILLF010", dd("2026-07-01", 5), lat = 46.1)   # first deployment's name: BILLF
w.log(d12, "PAIR1", dd("2026-07-01", 5), lat = 46.3); w.log(d12, "PAIR2", dd("2026-07-01", 5), lat = 46.3)       # at the same time: not shared
w.log(d12, "NWS01", dd("2026-06-01", 5), lat = 46.5); w.log(d12, "NWS02", dd("2026-08-01", 5), lat = 46.5); w.log(d12, "NWS03", dd("2026-08-01", 5), lat = 46.9)
w.log(d12, "NETV", dd("2026-07-20", 1))                                                                         # other name start: not shared
r <- run(d12); s <- st(r)
stopifnot(all(s[c("VIEW003", "VIEW013")] == "VIEW"), all(s[c("BILF014", "BILLF010")] == "BILLF"), s[["PAIR1"]] == "PAIR1", s[["PAIR2"]] == "PAIR2",
          all(s[c("NWS01", "NWS02")] == "NWS01"), s[["NWS03"]] == "NWS03", s[["NETV"]] == "NETV",               # "NWS" would also be NWS03's
          identical(r$arulist$aru.label, r$arulist$aru.name), any(grepl("share an \\$aru.site", r$out)))
stopifnot(st(run(d12, netting_aru.names = "VIEW013"))[["VIEW013"]] == "VIEW013")                                # net ARUs are left out

cat("batz.generate.aru.list_log.vettsheets.dev.R: all tests passed\n")
