## batz.prep_survey123.aru.list.dev.R
## Checks batz.prep_survey123.aru.list(): Survey123 forms, log files and vetting
## sheets -> one ARU list, updating the list of an earlier session.
##   PART A  log files and vetting sheets only (made-up files)
##   PART B  forms, and updating an earlier ARU list (made-up files)
##   PART C  the FY26 Survey123 exports: set dir.data, skipped when not found
## Made-up files are written to tempdir(); nothing of yours is changed.
## Keep this file OUTSIDE the package's R/ folder.
library(Batz)

## =============================== PART A ======================================
dir.t <- file.path(tempdir(), "prep_survey123.aru.list"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)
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
run <- function(d, ...) { out <- capture.output(r <- batz.prep_survey123.aru.list(aru.list = FALSE, project.name = "acme", dir.load = d, load.pattern = NULL, save.auto = FALSE, ...))
  r$out <- out; r$log <- r$records.log; r }

## ---- TEST 1: headers, dates, coordinates, the saved file -------------------
d1 <- new.dir("t1"); w.log(d1, "A1", dd("2026-06-05", 5)); w.vet(d1, "x", "A1", dd("2026-06-06", 2))
o1 <- new.dir("t1/out")
r <- batz.prep_survey123.aru.list(aru.list = FALSE, load.pattern = NULL, project.name = "acme test", dir.load = d1, dir.save = o1)
x <- as.data.frame(readxl::read_excel(r$file.arulist, "data"))
hdr <- c("aru.name", "aru.label", "aru.site", "longitude", "latitude", "date.start", "date.end", "aru.schedule", "time.zone", "sunregion",
         "sunregion.longitude", "sunregion.latitude", "sunregion_date.start", "sunregion_date.end")
stopifnot(identical(names(x), hdr), nrow(x) == 1, x$aru.name == "A1", x$aru.label == "A1", x$aru.site == "A1", x$sunregion == "A1",
          x$longitude == -68.6, x$latitude == 45.9, x$date.start == "6/5/2026", x$date.end == "6/10/2026",   # last record 05:00 on 6/10
          x$sunregion_date.start == "6/1/2026", x$sunregion_date.end == "6/30/2026", x$time.zone == "America/New_York",
          grepl("^acme-test_[0-9]{14}\\.arulist\\.xlsx$", basename(r$file.arulist)),
          identical(readxl::excel_sheets(r$file.arulist), c("data", "deployment.check", "function.inputs", "log")))

## ---- TEST 2: same name, two deployments = two rows, one sun region point ----
d2 <- new.dir("t2"); w.log(new.dir("t2/first"), "B1", dd("2026-07-20", 2)); w.log(new.dir("t2/second"), "B1", dd("2026-07-24", 2), lat = 45.9002)
r <- run(d2)
stopifnot(nrow(r$arulist) == 2, identical(r$arulist$date.start, c("7/20/2026", "7/24/2026")), identical(r$arulist$date.end, c("7/22/2026", "7/26/2026")),
          length(unique(r$arulist$latitude)) == 2, length(unique(r$arulist$sunregion.latitude)) == 1, identical(r$log$deployment, 1:2))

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
                        any(grepl("first and last vetted recording", r$out)), all(r$arulist$longitude == -68.6))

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
out <- capture.output(r <- batz.prep_survey123.aru.list(aru.list = FALSE, load.pattern = NULL, project.name = "", dir.load = d2, save.auto = FALSE))
stopifnot(all(r$arulist$project.name == "unknown.check"), any(grepl("no project.name given", out)))
stops <- function(e, txt) stopifnot(inherits(e, "try-error"), grepl(txt, e))
stops(try(run(d2, load.pattern_sm.logs = "*nothing*.txt"), silent = TRUE), "no usable Survey123 form")
stops(try(run(d2, load.pattern_sm.logs = "*Summary*"), silent = TRUE), "must end in .txt")
stops(try(run(d2, sunregion = "x"), silent = TRUE), "discrete")
stops(try(run(d2, date.buffer = "x"), silent = TRUE), "date.buffer")

## ---- TEST 10: the next functions read the file ------------------------------------------
o10 <- new.dir("t10"); f <- batz.prep_survey123.aru.list(aru.list = FALSE, load.pattern = NULL, project.name = "acme", dir.load = d2, dir.save = o10)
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
          any(grepl("not found in the files: NOPE", r$out)), any(grepl("no \\$aru.schedule .left blank. for", r$out)))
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

cat("PART A passed\n")

## =============================== PART B ======================================
fdb <- Batz:::survey123.forms()
## made-up Survey123 exports: v = data frame of Survey123 headers
w.form <- function(dir, tab, version, v, file) {
  hd <- unique(fdb[[tab]][[version]]); hd <- hd[!is.na(hd) & nzchar(hd)]
  d <- as.data.frame(setNames(replicate(length(hd), rep(NA_character_, nrow(v)), simplify = FALSE), hd), check.names = FALSE)
  s <- function(b) { i <- which(tolower(fdb[[tab]]$batz.headers) == b & !is.na(fdb[[tab]][[version]]) & nzchar(fdb[[tab]][[version]])); fdb[[tab]][[version]][i[1]] }
  for (b in names(v)) { h <- s(b); stopifnot(!is.na(h)); d[[h]] <- as.character(v[[b]]) }
  openxlsx::write.xlsx(list(f = d), file.path(dir, file), overwrite = TRUE)
}
hab <- function(dir, aru, date, lat = 45.9, lon = -68.6, project = "acme", file = "x_aruHabitat.xlsx")
  w.form(dir, "habitat", "inland_2026", data.frame(project.name = project, aru.name = aru, date.habitat.assessment = date, date.deployment = date, latitude = lat, longitude = lon,
                                                   globalid = paste0("h", seq_along(aru), project[1])), file)
ret <- function(dir, aru, date, project = "acme", file = "x_aruRetrieval.xlsx")
  w.form(dir, "service", "service_2026", data.frame(project.name = project, aru.name = aru, date = date, visit.reason = "retrieval", globalid = paste0("s", seq_along(aru), project[1])), file)
go <- function(d, ..., project.name = "acme", dir.save = file.path(d, "out"), save.auto = FALSE) {
  out <- capture.output(r <- batz.prep_survey123.aru.list(project.name = project.name, dir.load = d, dir.save = dir.save, save.auto = save.auto, ...)); r$out <- out; r }
row.of <- function(r, a) r$arulist[r$arulist$aru.name == a, , drop = FALSE]
chk <- function(r, a) r$deployment.check[r$deployment.check$aru.name == a, , drop = FALSE]

## ---- TEST 13: forms only: new list, two deployments of one ARU, one still out -----------------
b1 <- new.dir("b1")
hab(b1, c("K1", "K1", "K1", "K2"), c("2026-05-10", "2026-05-20", "2026-08-01", "2026-05-12"), lat = c(45.9, 45.9, 45.95, 46)); ret(b1, c("K1", "K1"), c("2026-06-10", "2026-09-01"))
r <- go(b1)
stopifnot(identical(r$arulist$aru.name, c("K1", "K1", "K2")), identical(r$arulist$date.start, c("5/10/2026", "8/1/2026", "5/12/2026")),   # 5/20: still out, same deployment
          identical(r$arulist$date.end, c("6/10/2026", "9/1/2026", "")), identical(r$arulist$latitude, c(45.9, 45.95, 46)), all(names(r$arulist)[-1] == hdr),
          identical(r$deployment.check$form.retrieval, c("yes", "yes", "MISSING")), all(r$deployment.check$log.file == "not checked"),
          is.data.frame(r$habitat), is.data.frame(r$deployment.history), any(grepl("no Survey123 retrieval form .* K2", r$out)))

## ---- TEST 14: update: nothing in the list is replaced; new dates and new ARUs are added --------
b2 <- new.dir("b2"); hab(b2, c("K1", "K2"), c("2026-05-10", "2026-05-12"), lat = c(45.9, 46)); ret(b2, "K1", "2026-06-10")
s1 <- go(b2, save.auto = TRUE, sunregion = "pooled")
f1 <- s1$file.arulist[["acme"]]
stopifnot(identical(readxl::excel_sheets(f1), c("data", "deployment.check", "function.inputs", "log")))
## edited by hand: labels, site, sun region, coordinates, a trimmed date and a column of your own
e <- as.data.frame(readxl::read_excel(f1, "data")); e$aru.label <- c("North Pond", "South Pond"); e$aru.site <- "Ponds"; e$sunregion <- "MyRegion"; e$latitude[1] <- 45.9001
e$date.start[1] <- "5/11/2026"; e$my.note <- c("n1", "n2")
openxlsx::write.xlsx(list(data = e), file.path(b2, "out", "acme_20991231000000.arulist.xlsx"))
hab(b2, c("K1", "K1", "K2", "K9"), c("2026-05-10", "2026-08-01", "2026-05-12", "2026-08-02"), lat = c(45.9, 45.9, 46, 47)); ret(b2, c("K1", "K2", "K1"), c("2026-06-10", "2026-06-15", "2026-10-05"))
s2 <- go(b2, save.auto = TRUE)
x <- s2$arulist
stopifnot(any(grepl("newest is used: acme_20991231", s2$out)), identical(x$aru.name, c("K1", "K1", "K2", "K9")),
          identical(x$aru.label, c("North Pond", "North Pond", "South Pond", "K9")), identical(x$aru.site, c("Ponds", "Ponds", "Ponds", "K9")),
          all(x$sunregion == "MyRegion"), length(unique(x$sunregion.latitude)) == 1, x$latitude[1] == 45.9001, x$my.note[c(1, 3)] == c("n1", "n2"), is.na(x$my.note[4]),
          x$date.start[1] == "5/11/2026", x$date.end[3] == "6/15/2026",                              # kept; blank end filled from the retrieval form
          grepl("starts 5/10/2026, before", chk(s2, "K1")$check[1]), grepl("date.end filled", chk(s2, "K2")$changes),
          any(grepl("dates outside \\$sunregion_date.start .* K1 \\(8/1/2026 to 10/5/2026\\)", s2$out)),
          identical(readxl::excel_sheets(s2$file.arulist[["acme"]]), c("data", "deployment.check", "previous.list", "function.inputs", "log")))
## the same run on its own result changes nothing
z <- go(b2, aru.list = s2$file.arulist[["acme"]])
stopifnot(isTRUE(all.equal(z$arulist, s2$arulist)), all(z$deployment.check$status == "in aru.list"), all(z$deployment.check$changes == ""))
z <- go(b2, aru.list = s2$arulist); stopifnot(isTRUE(all.equal(z$arulist, s2$arulist)))       # a data frame
z <- go(b2, aru.list = FALSE); stopifnot(identical(row.of(z, "K1")$aru.label, c("K1", "K1")), any(grepl("a new list is made", z$out)))
## the next functions read the saved file (its previous.list tab is not mistaken for the list)
al <- Batz:::vetted.read.arulist(s2$file.arulist[["acme"]], "test"); stopifnot(nrow(al) == 4)

## ---- TEST 15: forms + log files + vetting sheets: what is missing ------------------------------
b3 <- new.dir("b3"); hab(b3, c("L1", "L2", "L3"), rep("2026-06-01", 3), lat = c(45.9, 46.1, 46.3)); ret(b3, c("L1", "L3"), c("2026-06-15", "2026-06-15"))
w.log(b3, "L1", dd("2026-06-01", 14)); w.log(b3, "L2", dd("2026-06-01", 10), lat = 46.1); w.vet(b3, "v", "L1", dd("2026-06-03", 2)); w.vet(b3, "w", "V7", dd("2026-06-03", 2), lat = 47)
w.log(b3, "L33", dd("2026-06-02", 5), lat = 46.3)                                              # L3 misspelled on the ARU
r <- go(b3)
stopifnot(identical(r$arulist$aru.name, c("L1", "L2", "L3", "L33", "V7")), row.of(r, "L1")$date.end == "6/15/2026", row.of(r, "L2")$date.end == "",   # recordings are not a retrieval
          chk(r, "L1")[c("form.deployment", "form.retrieval", "log.file", "vetting.sheet")] == "yes", chk(r, "L2")$form.retrieval == "MISSING", chk(r, "L2")$vetting.sheet == "MISSING",
          chk(r, "L2")$record.end == "6/11/2026", chk(r, "L3")$log.file == "MISSING", grepl("same place and dates as L33", chk(r, "L3")$check), grepl("same place and dates as L3,", chk(r, "L33")$check),
          chk(r, "V7")$form.deployment == "MISSING", chk(r, "V7")$log.file == "MISSING", chk(r, "V7")$status == "new from log file / vetting sheet",
          any(grepl("no Survey123 deployment form for 2", r$out)))

## ---- TEST 16: recordings past the listed end: within 50 m the date moves, farther is a new record; both logged
near <- 45.9002; away <- 45.901                                                                # 22 m and 111 m from 45.9
al4 <- function(end = "6/30/2026", lat = 45.9) data.frame(aru.name = "M1", aru.label = "Mill", aru.site = "Mill Site", latitude = lat, longitude = -68.6, date.start = "6/1/2026", date.end = end)
has <- function(r, x) any(grepl(x, r$out))
b4 <- new.dir("b4"); w.log(b4, "M1", dd("2026-06-20", 21), lat = near)                        # 6/20 to 7/11, only the new card
r <- go(b4, aru.list = al4(), save.auto = TRUE)
lg4 <- as.data.frame(readxl::read_excel(r$file.arulist[["acme"]], "log"))
stopifnot(nrow(r$arulist) == 1, r$arulist$date.end == "7/11/2026", r$arulist$latitude == 45.9, r$arulist$aru.label == "Mill",
          has(r, "^DATE MOVED: M1 .*6/30/2026 -> 7/11/2026, same place \\(22 m"), grepl("6/30/2026 -> 7/11/2026", r$deployment.check$changes),
          any(grepl("DATE MOVED: M1", unlist(lg4))))                                                   # in the log tab
b4m <- new.dir("b4m"); w.log(b4m, "M1", dd("2026-06-20", 21), lat = away)                      # moved
r <- go(b4m, aru.list = al4(), save.auto = TRUE); x <- r$arulist
stopifnot(identical(x$date.start, c("6/1/2026", "6/30/2026")), identical(x$date.end, c("6/30/2026", "7/11/2026")), identical(x$latitude, c(45.9, away)),
          identical(x$aru.label, c("Mill", "M1")), has(r, "^NEW RECORD: M1 .*moved: 111 m"), any(grepl("NEW RECORD: M1", unlist(as.data.frame(readxl::read_excel(r$file.arulist[["acme"]], "log"))))))
z <- go(b4m, aru.list = x); stopifnot(isTRUE(all.equal(z$arulist, x)))                                    # run again: nothing changes
r <- go(b4m, aru.list = al4(end = "")); stopifnot(identical(r$arulist$date.end, c("6/20/2026", "7/11/2026")), has(r, "^DATE FILLED: M1"))   # still out in the list, now elsewhere
r <- go(b4, aru.list = al4(end = "")); stopifnot(nrow(r$arulist) == 1, r$arulist$date.end == "")                                                # same place: may still be out
b4n <- new.dir("b4n"); w.log(b4n, "M1", dd("2026-06-30", 5)); w.log(b4n, "M2", dd("2026-06-30", 5))
r <- go(b4n, aru.list = al4()); stopifnot(identical(r$arulist$aru.name, c("M1", "M2")), r$arulist$date.end[1] == "7/5/2026")                      # carries on, no night missing
b4o <- new.dir("b4o"); w.log(b4o, "M1", dd("2026-08-01", 5), lat = near); r <- go(b4o, aru.list = al4())
stopifnot(nrow(r$arulist) == 2, r$arulist$aru.label == "Mill", r$arulist$aru.site == "Mill Site", has(r, "^NEW RECORD: M1 .*same place, 22 m"))      # later deployment, same place
b4p <- new.dir("b4p"); w.log(b4p, "M1", dd("2026-08-01", 5), lat = away); r <- go(b4p, aru.list = al4())
stopifnot(identical(r$arulist$aru.label, c("Mill", "M1")), has(r, "^NEW RECORD: M1 .*moved over 50 m"))
b4q <- new.dir("b4q"); w.log(b4q, "M1", dd("2026-06-01", 40), lat = away); r <- go(b4q, aru.list = al4())                                            # away the whole time: not a move
stopifnot(nrow(r$arulist) == 1, r$arulist$date.end == "7/11/2026", grepl("111 m from the listed coordinates", r$deployment.check$check))
r <- go(b4, aru.list = data.frame(aru.name = "M1", aru.label = "Mill", date.start = as.Date("2026-06-01"), date.end = as.Date("2026-06-30")))          # no coordinates
stopifnot(r$arulist$date.end == "7/11/2026", has(r, "no coordinates to compare"), r$arulist$latitude == near)
a5 <- data.frame(aru.name = "M1", aru.label = c("a", "b"), date.start = c("6/1/2026", "6/25/2026"), date.end = c("6/24/2026", "7/11/2026"))   # one run listed as two rows
r <- go(b4, aru.list = a5); stopifnot(nrow(r$arulist) == 2, r$deployment.check$check == "", r$deployment.check$log.file == "yes")
## a second deployment form at another place while still out
b4r <- new.dir("b4r"); hab(b4r, c("M1", "M1"), c("2026-06-01", "2026-07-01"), lat = c(45.9, away)); r <- go(b4r)
stopifnot(identical(r$arulist$date.end, c("7/1/2026", "")), grepl("no retrieval form", r$deployment.check$changes[1]))
a4 <- al4()

## ---- TEST 17: several projects; whose recordings; which file; stops ------------------------------
b5 <- new.dir("b5"); hab(b5, c("P1", "Q1"), rep("2026-06-01", 2), lat = c(45, 47), project = c("Proj One", "Two")); w.log(b5, "P1", dd("2026-06-01", 5), lat = 45); w.log(b5, "ZZ", dd("2026-06-01", 5))
r <- go(b5, project.name = "", project.merged = "BOTH", save.auto = TRUE)
stopifnot(identical(r$arulist$project.name, c("Proj One", "Two")), any(grepl("not added .* ZZ", r$out)), setequal(names(r$file.arulist), c("Proj One", "Two", "Multipleprojects")))
r2 <- go(b5, project.name = ""); stopifnot(any(grepl("Proj One: 1 row\\(s\\) loaded", r2$out)), all(r2$deployment.check$status == "in aru.list"))
r3 <- go(b5, project.name = "", aru.list = r$file.arulist[["Multipleprojects"]]); stopifnot(isTRUE(all.equal(r3$arulist, r$arulist)))
stops(try(go(b5, project.name = "nope"), silent = TRUE), "not in the files")
stops(try(go(b5, project.name = "", aru.list = a4), silent = TRUE), "no \\$project.name")
stops(try(go(b5, aru.list = "no_such.xlsx", project.name = "two"), silent = TRUE), "not found")
stops(try(go(b4, aru.list = data.frame(aru.name = "M1", date.start = "soon")), silent = TRUE), "not read as dates")
r <- go(b5, project.name = "two", generate.arulist = FALSE); stopifnot(is.null(r$arulist), nrow(r$habitat) == 1)

## ---- TEST 18: the two old names still work --------------------------------------------------------
o <- capture.output(m <- batz.merge_sitevisit.acoustics("acme", b3, save.auto = FALSE)); stopifnot(grepl("WARNING", o[1]), is.null(m$arulist), nrow(m$habitat) == 3)
o <- capture.output(m <- batz.merge_sitevisit.acoustics("acme", b3, save.auto = FALSE, generate.arulist = TRUE)); stopifnot(identical(m$arulist$aru.name, c("L1", "L2", "L3")))
o <- capture.output(m <- batz.generate.aru.list_log.vettsheets("acme", b3, load.pattern = c("*A_Summary.txt", "*_FinalVetted.csv"), save.auto = FALSE))
stopifnot(grepl("WARNING", o[1]), identical(m$arulist$aru.name, c("L1", "L2", "L33", "V7")), "schedule.nights" %in% names(m$log), is.null(m$habitat))
cat("PART B passed\n")

## =============================== PART C ======================================
## the FY26 exports (needs readxl, openxlsx): edit the paths
## ---- paths: edit these ------------------------------------------------------
dir.data <- "C:/Users/josh.guilbert/OneDrive - Biodiversity Research Institute/Documents/ActiveProjects/MAMM-Batz Package/3 All test data/NABAT Test Data"
dir.out  <- file.path(tempdir(), "merge_sitevisit.test")


if (dir.exists(dir.data)) {
## The FY26 test exports have the earlier file names (..._HabitatAssessments_Final.xlsx,
## ..._SiteMaintenanceRetrieval_Final.xlsx), which the default load.pattern
## (*aruHabitat*, *aruRetrieval*, *aruDeployment*, *aruMaintenance*; .xlsx and .csv)
## does not match - so the tests below give these patterns.
old.pattern <- c("*SiteMaintenance*Retrieval*.xlsx", "*HabitatAssessment*.xlsx", "*deployments*.xlsx")

## ---- TEST C1: the two FY26 exports ------------------------------------------
m <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.sub = TRUE, dir.save = dir.out)
print(m$log)
stopifnot(nrow(m$habitat) == 19, nrow(m$quad) == 80, nrow(m$service) == 24,
          names(m$habitat)[1] == "form.version",
          all(m$habitat$form.version == "inland_2026"),
          all(m$quad$form.version == "forest_2026"),
          all(m$service$form.version == "service_2026"),
          is.na(m$log$tab[m$log$sheet == "repeat_photo_1"]),       # photo repeat sheet skipped
          "measurement.units" %in% names(m$quad),                   # 2026-10-29 spelling
          "microphone.calibration_value" %in% names(m$service))
str(Batz:::survey123.forms(), 1)                          # the database: quad, habitat, service, Choices

## ---- TEST C1b: a sheet with Batz headers in the earlier spellings ------------
q.old <- m$quad; names(q.old)[names(q.old) == "measurement.units"] <- "measurment.units"
openxlsx::write.xlsx(list(quad = q.old), file.path(dir.out, "old.spelling_deployments.xlsx"), overwrite = TRUE)
m1b <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = dir.out, load.pattern = "old.spelling*", dir.save = file.path(dir.out, "1b"))
stopifnot(all(m1b$quad$measurement.units == m$quad$measurement.units, na.rm = TRUE))
openxlsx::getSheetNames(m$file[1])                                   # quad, habitat, service

## ---- TEST C2: survey123.forms_new.headers adds a form version and a new tab -------------------
h <- Batz:::survey123.forms()$habitat
newver <- data.frame(`aru.habitat_batz.headers` = h$`aru.habitat_batz.headers`, batz.headers = h$batz.headers,
                     coastal_2027 = paste0(h$inland_2026, " (2027)"), check.names = FALSE)
newtab <- data.frame(`aru.mobile_batz.headers` = c("aru.mobile$aru.name", "aru.mobile$date", "aru.mobile$route"),
                     batz.headers = c("aru.name", "date", "route.name"), mobile_2027 = c("Site", "Date", "Route"),
                     check.names = FALSE)
d3 <- file.path(dir.out, "data3"); dir.create(d3, recursive = TRUE, showWarnings = FALSE)
openxlsx::write.xlsx(list(mob = data.frame(Site = c("A1", "A2"), Date = "2027-07-01", Route = "R1")),
                     file.path(d3, "mobile_deployments.xlsx"), overwrite = TRUE)
m2 <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = d3, survey123.forms_new.headers = list(habitat = newver, newtab), dir.save = d3)
stopifnot("mobile" %in% names(m2), nrow(m2$mobile) == 2, m2$mobile$route.name[1] == "R1",
          "coastal_2027" %in% names(m2$headers.db$habitat),            # version added as a column
          all(c("inland_2026", "coastal_2027") %in% names(m2$headers.db$habitat)),
          "mobile" %in% names(m2$headers.db))

## TEST C2b: project.name is the first argument, survey123.forms_new.headers sits with the
## optional settings (after sunregion); the old name form.list is no longer accepted
an <- names(formals(batz.merge_sitevisit.acoustics))
stopifnot(identical(an[1:2], c("project.name", "dir.load")),
          match("survey123.forms_new.headers", an) == match("sunregion", an) + 1, !"form.list" %in% an)
e <- try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = d3, form.list = NA), silent = TRUE)
stopifnot(inherits(e, "try-error"), grepl("unused argument", e))

## ---- TEST C3: errors ---------------------------------------------------------
try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = dir.data, load.pattern = "*nothing*.xlsx"))          # no files
try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = d3, survey123.forms_new.headers = list(bad = data.frame(a = 1, b = 2)))) # bad tab

## ---- TEST C4: workbooks that can't be opened (2026-10-30) --------------------
## 4a: open the FY26 SiteMaintenance & Retrieval workbook in Excel, then run:
try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.save = dir.out))   # "<file> is open in another program ..."
## 4b-4d: simulated bad files
d4 <- file.path(dir.out, "data4"); dir.create(d4, showWarnings = FALSE)
bad <- file.path(d4, "x_deployments.xlsx")
file.create(bad)                                  ; try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = d4, dir.save = d4)) # 0 bytes
writeLines("hello", bad)                          ; try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = d4, dir.save = d4)) # not an .xlsx
writeBin(as.raw(c(0xd0, 0xcf, 0x11, 0xe0)), bad) ; try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = d4, dir.save = d4)) # password / old .xls

## ---- TEST C5: consolidated GlobalID (2026-10-30) -----------------------------
stopifnot(names(m$habitat)[match("globalid", names(m$habitat)) + 1] == "globalid_consolidate",
          "globalid_consolidate" %in% names(m$service),
          "globalid_consolidate" %in% names(m$quad))                        # quad gets project.name from its habitat record (2026-10-30)
## one ID per site across habitat + service
s.all <- rbind(m$habitat[, c("project.name", "aru.name", "globalid_consolidate")],
               m$service[, c("project.name", "aru.name", "globalid_consolidate")])
stopifnot(all(tapply(s.all$globalid_consolidate, paste(s.all$project.name, s.all$aru.name),
                     function(v) length(unique(v)) == 1)))
m5 <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.save = dir.out, header.combo = "aru.name")  # sites by aru.name only

## ---- TEST C6: project.name from the other tabs of the same file (2026-10-30) -
q <- m$quad; h <- m$habitat
stopifnot("project.name" %in% names(q),                                        # quad now has project.name
          all(q$project.name == h$project.name[match(q$parentglobalid, h$globalid)], na.rm = TRUE))
table(q$project.name, useNA = "ifany")
## quad sheet with no habitat sheet in its file -> "unknown.check" + message
f.ha <- list.files(dir.data, "HabitatAssessment.*xlsx$", full.names = TRUE, recursive = TRUE)[1]
d6 <- file.path(dir.out, "data6"); dir.create(d6, showWarnings = FALSE)
openxlsx::write.xlsx(list(q = readxl::read_excel(f.ha, 2)[1:6, ]), file.path(d6, "quadonly_deployments.xlsx"), overwrite = TRUE)
m6 <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = d6, dir.save = d6)   # prints: 6 have no associated project name, the value  "unknown.check"
stopifnot(all(m6$quad$project.name == "unknown.check"))

## ---- TEST C7: DBH - extra trunks merged with ";" + .overall --------------------
q <- m$quad
dbh <- grep("dbh", names(q), value = TRUE); print(dbh)
stopifnot(!any(grepl("\\.dbh(\\d+|_other|_average)$", names(q))),              # dbh2 / dbh_other / dbh_average columns removed
          names(q)[match("vegetation.tree_tree1.dbh", names(q)) + 1] == "vegetation.tree_tree1.dbh.overall",
          names(q)[match("vegetation.snag_snag3.dbh", names(q)) + 1] == "vegetation.snag_snag3.dbh.overall")
print(head(q[!is.na(q$vegetation.tree_tree1.dbh), c("vegetation.tree_tree1.dbh", "vegetation.tree_tree1.dbh.overall")], 10))
## the helper on its own: 6, 8, 10 -> sqrt(6^2 + 8^2 + 10^2) = 14.142
x <- data.frame(vegetation.tree_tree1.dbh = c("6", "12", NA), vegetation.tree_tree1.dbh2 = c("8", NA, "5"),
                vegetation.tree_tree1.dbh_other = c("10", NA, NA))
y <- Batz:::sitevisit.dbh.merge(x); print(y)
stopifnot(identical(y$vegetation.tree_tree1.dbh, c("6;8;10", "12", "5")),
          isTRUE(all.equal(y$vegetation.tree_tree1.dbh.overall, c(14.142, 12, 5))),
          identical(names(y), c("vegetation.tree_tree1.dbh", "vegetation.tree_tree1.dbh.overall")))

## ---- TEST C8: date.deployment filled from date.habitat.assessment -------------
## only when date.deployment is blank and no other record of that project/ARU is earlier
h <- data.frame(project.name = c("P", "P", "P", "Q"), aru.name = c("A1", "A2", "A3", "A1"),
                date.habitat.assessment = as.POSIXct(c("2026-05-10", "2026-05-10", "2026-05-10", "2026-05-12"), tz = "UTC"),
                date.deployment = as.POSIXct(c(NA, NA, "2026-05-11", NA), tz = "UTC"))
sv <- data.frame(project.name = c("P", "P"), aru.name = c("A2", "A1"),
                 date = as.POSIXct(c("2026-05-01", "2026-06-01"), tz = "UTC"))   # A2 has an earlier service visit
r8 <- Batz:::sitevisit.deploy.date(list(habitat = h, service = sv))                     # NOTE: 2 record(s) ...
print(r8$habitat)
stopifnot(format(r8$habitat$date.deployment[1]) == "2026-05-10",   # P/A1: copied (service visit is later)
          is.na(r8$habitat$date.deployment[2]),                     # P/A2: earlier service record -> not copied
          format(r8$habitat$date.deployment[3]) == "2026-05-11",   # already had a deployment date
          format(r8$habitat$date.deployment[4]) == "2026-05-12")   # Q/A1: its own site -> copied
## on the real exports: habitat records where the two dates are now the same
print(m$habitat[which(format(m$habitat$date.habitat.assessment) == format(m$habitat$date.deployment)),
                c("project.name", "aru.name", "date.habitat.assessment", "date.deployment")])

## ---- TEST C9: habitat $date = earlier of the two dates, as "YYYY-MM-DD" -------
h9 <- data.frame(date.habitat.assessment = as.POSIXct(c("2026-05-10 14:32", "2026-05-12 09:00", NA, NA), tz = "UTC"),
                 date.deployment         = as.POSIXct(c("2026-05-11 08:00", "2026-05-11 17:45", "2026-05-20 10:00", NA), tz = "UTC"),
                 date = c("20260101", "x", NA, "20260505"))
r9 <- Batz:::sitevisit.habitat.date(h9); print(r9)
stopifnot(identical(r9$date, c("2026-05-10", "2026-05-11", "2026-05-20", NA)))   # earlier date, time removed; old values replaced
## on the real exports
print(head(m$habitat[, c("aru.name", "date.habitat.assessment", "date.deployment", "date")], 10))
stopifnot(all(is.na(m$habitat$date) | grepl("^\\d{4}-\\d{2}-\\d{2}$", m$habitat$date)))

## ---- TEST C10: project.name - keep some projects; automatic file names -------
## blank project.name: every project; project.merged = FALSE (default): one file per project,
## "<project.name>_aru.site.metadata_<timestamp>.xlsx"
print(basename(m$file))
projects <- sort(unique(m$habitat$project.name)); print(projects)
stopifnot(all(grepl("^.+_aru\\.site\\.metadata_\\d{14}\\.xlsx$", basename(m$file))))
m10 <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.sub = TRUE, dir.save = dir.out,
                                      project.name = tolower(projects[1]))   # case / spaces ignored
print(basename(m10$file))                                                   # <project>_aru.site.metadata_<timestamp>.xlsx
stopifnot(all(unlist(lapply(m10[c("quad", "habitat", "service")], function(d) d$project.name)) == projects[1]),
          length(m10$file) == 1,
          startsWith(basename(m10$file), paste0(gsub("\\s+", "-", projects[1]), "_aru.site.metadata_")))
try(batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.save = dir.out, project.name = "no such project"))  # stops, lists projects
m10b <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.save = dir.out,
                                       project.name = projects[1], save.name = "mergedsurvey123")   # own name
stopifnot(basename(m10b$file) == paste0(gsub("\\s+", "-", projects[1]), "_mergedsurvey123.xlsx"))

## ---- TEST C11: default load.pattern - .xlsx and .csv exports (2026-11-06) ----
## Copies of the FY26 exports named like the new exports (aruHabitat / aruRetrieval);
## the retrieval form also as CSV files, one per sheet, dates as m/d/Y h:m:s AM/PM.
d11 <- file.path(dir.out, "11"); dir.create(file.path(d11, "xlsx"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(d11, "csv"), showWarnings = FALSE); dir.create(file.path(d11, "mix"), showWarnings = FALSE)
f.ha <- list.files(dir.data, "HabitatAssessment.*xlsx$", full.names = TRUE, recursive = TRUE)[1]
f.sr <- list.files(dir.data, "SiteMaintenance.*xlsx$", full.names = TRUE, recursive = TRUE)[1]
file.copy(f.ha, file.path(d11, "xlsx", "FY26_test_aruHabitat.xlsx"), overwrite = TRUE)
file.copy(f.sr, file.path(d11, "xlsx", "FY26_test_aruRetrieval.xlsx"), overwrite = TRUE)
for (f in list.files(file.path(d11, "xlsx"), full.names = TRUE)) for (s in readxl::excel_sheets(f)) {
  d <- as.data.frame(readxl::read_excel(f, s, .name_repair = "minimal"), check.names = FALSE)
  for (j in seq_along(d)) if (inherits(d[[j]], "POSIXct")) d[[j]] <- format(d[[j]], "%m/%d/%Y %I:%M:%S %p")
  write.csv(d, file.path(d11, "csv", paste0(sub("\\.xlsx$", "", basename(f)), "_", s, ".csv")), row.names = FALSE, na = "")
}
file.copy(file.path(d11, "xlsx", "FY26_test_aruHabitat.xlsx"), file.path(d11, "mix"), overwrite = TRUE)
file.copy(list.files(file.path(d11, "csv"), "aruRetrieval", full.names = TRUE), file.path(d11, "mix"), overwrite = TRUE)

m11x <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = file.path(d11, "xlsx"), dir.save = d11)     # workbooks
m11c <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = file.path(d11, "csv"), dir.save = d11)      # CSV files only
m11m <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = file.path(d11, "mix"), dir.save = d11)      # both
print(m11c$log[, c("file", "sheet", "tab", "form.version", "rows")])
for (t in c("quad", "habitat", "service")) {
  stopifnot(nrow(m11c[[t]]) == nrow(m11x[[t]]), nrow(m11m[[t]]) == nrow(m11x[[t]]),
            identical(names(m11c[[t]]), names(m11x[[t]])))
}
stopifnot(inherits(m11c$service$date, "POSIXct"),                          # CSV date-times read as date-times
          format(m11c$service$date) == format(m11x$service$date),
          !any(m11c$quad$project.name == "unknown.check"),                 # quadrant CSV finds the habitat CSV's project
          is.na(m11c$log$tab[grepl("repeat_photo", m11c$log$file)]))       # photo repeat CSV skipped
cat("TEST C11 passed\n")

## ---- TEST C12: project.merged = FALSE / TRUE / "BOTH" (2026-11-06) ------------
## Two projects: the TEST C11 CSV exports, with the retrieval records renamed to a second project
d12 <- file.path(dir.out, "12"); dir.create(d12, showWarnings = FALSE)
for (f in list.files(file.path(d11, "csv"), full.names = TRUE)) {
  d <- read.csv(f, check.names = FALSE, colClasses = "character")
  if (grepl("aruRetrieval", basename(f)) && "Project" %in% names(d)) d$Project <- "Second Project"
  write.csv(d, file.path(d12, basename(f)), row.names = FALSE, na = "")
}
p12 <- function(pm, ...) batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = d12, dir.save = file.path(d12, "out"), project.merged = pm, ...)
r.f <- p12(FALSE); r.t <- p12(TRUE); r.b <- p12("BOTH")
n.pj <- length(unique(unlist(lapply(r.f[c("quad", "habitat", "service")], function(d) d$project.name))))
print(basename(r.b$file))
stopifnot(n.pj >= 2, length(r.f$file) == n.pj, !"Multipleprojects" %in% names(r.f$file),
          length(r.t$file) == 1, grepl("^Multipleprojects_aru\\.site\\.metadata_\\d{14}\\.xlsx$", basename(r.t$file)),
          length(r.b$file) == n.pj + 1,
          sum(sapply(names(r.f$file), function(p) nrow(openxlsx::read.xlsx(r.f$file[[p]], "service")))) ==
            nrow(openxlsx::read.xlsx(r.t$file[[1]], "service")))
r.2 <- p12("both", project.name = "second project")                       # one project kept: its file + Multipleprojects
stopifnot(identical(names(r.2$file), c("Second Project", "Multipleprojects")))
try(p12("yes"))                                                            # project.merged must be FALSE, TRUE or "BOTH"
cat("TEST C12 passed\n")

## ---- TEST C13: generate.arulist / sunregion / date.buffer (2026-11-06) --------
AL.HEADERS <- c("aru.name", "aru.label", "aru.site", "longitude", "latitude", "date.start", "date.end", "aru.schedule", "time.zone", "sunregion",
                "sunregion.longitude", "sunregion.latitude", "sunregion_date.start", "sunregion_date.end")
a13 <- function(...) batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = d12, dir.save = file.path(d12, "out13"), generate.arulist = TRUE, ...)
r13 <- a13(project.merged = "BOTH")                                     # discrete, "1 month"
print(basename(r13$file.arulist)); print(r13$arulist)
f13 <- as.data.frame(readxl::read_excel(r13$file.arulist[["Multipleprojects"]], "data"))
stopifnot(identical(names(f13), c("project.name", AL.HEADERS)),
          length(r13$file.arulist) == length(r13$file),
          all(grepl("\\.arulist\\.xlsx$", r13$file.arulist)),
          identical(r13$arulist$sunregion, r13$arulist$aru.name),                    # discrete: the site itself
          all(grepl("^\\d{1,2}/1/\\d{4}$", r13$arulist$sunregion_date.start[nzchar(r13$arulist$sunregion_date.start)])))
p13 <- a13(project.merged = TRUE, sunregion = "pooled", date.buffer = "year")$arulist
one <- p13[p13$project.name == p13$project.name[1], ]
stopifnot(all(one$sunregion == one$project.name),                                  # pooled: project name
          isTRUE(all.equal(one$sunregion.longitude[1], round(mean(one$longitude, na.rm = TRUE), 8))),
          all(grepl("^1/1/\\d{4}$", one$sunregion_date.start[nzchar(one$sunregion_date.start)])),
          all(grepl("^12/31/\\d{4}$", one$sunregion_date.end[nzchar(one$sunregion_date.end)])))
n13 <- a13(project.merged = TRUE, date.buffer = "none")$arulist
stopifnot(identical(n13$sunregion_date.start, n13$date.start), identical(n13$sunregion_date.end, n13$date.end))
m13 <- a13(project.merged = TRUE, date.buffer = "2 month")$arulist
print(unique(m13[, c("date.start", "date.end", "sunregion_date.start", "sunregion_date.end")]))   # one more month at each end
try(a13(date.buffer = "week"))                                                   # stops: must be "none", "<N> month" or "year"
try(a13(sunregion = "mixed"))                                                    # stops: must be "discrete" or "pooled"
## $aru.schedule (2026-11-09): the deployment history's schedule(s), "; " between a change
print(r13$arulist[, c("project.name", "aru.name", "aru.schedule")])
dh13 <- r13$deployment.history
for (i in seq_len(nrow(r13$arulist))) {
  k <- tolower(dh13$project.name) == tolower(r13$arulist$project.name[i]) &
       tolower(ifelse(nzchar(dh13$aru.name), dh13$aru.name, dh13$site)) == tolower(r13$arulist$aru.name[i])
  v <- unique(c(dh13$aru.schedule[k], dh13$aru.schedule_new[k])); v <- v[!is.na(v) & nzchar(v)]
  stopifnot(setequal(trimws(strsplit(r13$arulist$aru.schedule[i], ";")[[1]]), v) || (!length(v) && !nzchar(r13$arulist$aru.schedule[i])))
}
cat("TEST C13 passed\n")

## ---- TEST C14: "_other" headers, deployment history, aru.scheduals (2026-11-07) ----
r14 <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, load.pattern = old.pattern, dir.load = dir.data, dir.sub = TRUE,
                                      dir.save = file.path(dir.out, "14"), project.merged = TRUE)
dh <- r14$deployment.history
print(dh[, c("date", "site", "visit.reason", "aru.schedule", "aru.schedule_new", "actions.performed")])
print(r14$aru.scheduals)
DH.HEADERS <- c("form.version", "objectid", "globalid", "globalid_consolidate", "date", "time", "project.name",
                "aru.name", "site", "longitude", "latitude", "state", "visit.reason", "personnel.bri", "notes",
                "aru.serial", "microphone.serial", "aru.schedule", "power.serial", "hobo.serial", "actions.performed",
                "equipment.replace", "aru.serial_new", "microphone.serial_new", "aru.schedule_new", "aru.moved",
                "hobo.serial_new", "microphone.calibration_value", "power.serial_new", "personnel.other",
                "creationdate", "creator", "editdate", "editor")
stopifnot(identical(names(dh), DH.HEADERS),
          nrow(dh) == nrow(r14$habitat) + nrow(r14$service),                      # one row per deployment and visit
          sum(dh$visit.reason == "deployment") == nrow(r14$habitat),
          !any(grepl("_other$", unlist(lapply(r14[c("quad", "habitat", "service")], names)))),   # merged and removed
          all(c("deployment history", "aru.scheduals") %in% openxlsx::getSheetNames(r14$file[[1]])),
          all(r14$aru.scheduals$aru.schedule %in% c(dh$aru.schedule, dh$aru.schedule_new)))
## "_other" rules on a small table
x <- data.frame(actions.performed = c("retrieval,other", "", "battery_swap"),
                action.performed_other = c("mic cleaned", "reset clock", "reset clock"),
                equipment.replace = "other", equipment.replace_other = c("mic", "", ""))
y <- Batz:::sitevisit.other.merge(x, "service")
print(y)
stopifnot(y$actions.performed == c("retrieval,mic cleaned", "reset clock", "battery_swap; reset clock"),
          y$equipment.replace == c("mic", "other", "other"), !any(grepl("_other$", names(y))))
## schedule from a form value: "Summer - Acoustic" (any dash) -> USFWS.compliance
h <- data.frame(form.version = "inland_2026", survey.type = c("Summer – Acoustic", "Cave/Mine - Acoustic", "Winter"))
s14 <- Batz:::sitevisit.schedule.of(h, "habitat", Batz:::sitevisit.schedules())
print(s14)                                                  # USFWS.compliance USFWS.compliance NA
stopifnot(s14[2] == "USFWS.compliance", is.na(s14[3]))
cat("TEST C14 passed\n")

## ---- TEST C15: dates like 7/1/2026 are July 1 (not year 7) (2026-11-07) ---------
td <- Batz:::sitevisit.to.date(c("6/30/2026", "7/1/2026", "2026-07-01 12:00:00", "2026/7/1", "20260701", "7-1-2026"))
print(td)
stopifnot(all(td[-1] == as.Date("2026-07-01")), td[1] == as.Date("2026-06-30"))
cat("TEST C15 passed\n")

## ---- TEST C16: input with both $aru.name and $site keeps both (2026-11-25) -------
d16 <- file.path(dir.out, "data16"); dir.create(d16, recursive = TRUE, showWarnings = FALSE)
f16 <- Batz:::survey123.forms()
mk16 <- function(hd, n) { hd <- unique(hd[!is.na(hd) & nzchar(hd)])
  as.data.frame(setNames(replicate(length(hd), rep(NA_character_, n), simplify = FALSE), hd), check.names = FALSE) }
h16 <- mk16(f16$habitat$inland_2026, 2)
h16$Project <- "P1"; h16$Site <- c("S-A", "S-B"); h16$GlobalID <- c("g1", "g2"); h16$aru.name <- c("ARU1", "ARU2")
s16 <- mk16(f16$service$service_2026, 1)
s16$Project <- "P1"; s16$`Site Name` <- "ARU1"; s16$GlobalID <- "g3"
openxlsx::write.xlsx(list(h = h16), file.path(d16, "t16_aruHabitat.xlsx"), overwrite = TRUE)
openxlsx::write.xlsx(list(s = s16), file.path(d16, "t16_aruMaintenance.xlsx"), overwrite = TRUE)
m16 <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = d16, dir.save = file.path(d16, "out"))
print(m16$habitat[, c("project.name", "aru.name", "site")])
stopifnot(m16$habitat$aru.name == c("ARU1", "ARU2"), m16$habitat$site == c("S-A", "S-B"),
          match("site", names(m16$habitat)) == match("aru.name", names(m16$habitat)) + 1,
          !"site" %in% names(m16$service),                                   # service input had no $site
          "site" %in% names(openxlsx::read.xlsx(m16$file[1], "habitat")))
## the same sheet without aru.name: Site still becomes $aru.name, no $site column
h16b <- h16; h16b$aru.name <- NULL
openxlsx::write.xlsx(list(h = h16b), file.path(d16, "t16_aruHabitat.xlsx"), overwrite = TRUE)
m16b <- batz.prep_survey123.aru.list(load.pattern_sm.logs = NULL, load.pattern_vett.sheets = NULL, aru.list = FALSE, dir.load = d16, save.auto = FALSE)
stopifnot(!"site" %in% names(m16b$habitat), m16b$habitat$aru.name == c("S-A", "S-B"))
cat("TEST C16 passed\n")
cat("PART C passed\n")
} else cat("PART C skipped: dir.data not found\n")
