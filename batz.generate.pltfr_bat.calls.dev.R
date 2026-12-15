# =============================================================================
# batz.generate.pltfr_bat.calls.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate.pltfr_bat.calls() (was
# batz.generate.pltfr_bat, renamed and rebuilt 2026-12-14): ARU labels from the
# aru.list (groupby.heading / groupby.variables, "a; b" values, unmatched
# records in the log tab), groupby.interval (minutes, days, weeks, month,
# year) and groupby.datestart, the output columns ($aru.deployed_count,
# $aru.active_count, $aru.monitoringnights_count, $aru.detected_count,
# $passes.total, 24-hour $mins2.noon.min / .max), multi-ARU aru.list rows
# ("All ARUs"),
# the saved workbook (data, function.inputs, log, aru.list) and the plot
# functions reading the new frame. Made-up data; the aru.list is the Bristol NH
# layout (aru.name ... habitat).
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
FN <- batz.generate.pltfr_bat.calls
dir.t <- file.path(tempdir(), "pltfr_bat.calls_test"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)
d.al <- file.path(dir.t, "al"); dir.create(d.al)
al <- data.frame(aru.name = c("Clerk", "SugarHill", "Cemetery", "Ayers"), longitude = -71.73, latitude = 43.59,
                 date.start = "6/26/2026", date.end = "7/2/2026", time.zone = "America/New_York", sunregion = "Bristol NH",
                 habitat = c("water", "water", "mine; water", "mine"), check.names = FALSE)
write.csv(al, file.path(d.al, "Bristol-NH_20261109125049.arulist.csv"), row.names = FALSE)

## one vetted record: ARU, monitoring night (m/d/Y), species, call time HHMM (before noon = next calendar day)
mk <- function(aru, night, spp, hhmm) {
  nd <- as.Date(night, "%m/%d/%Y"); h <- as.integer(substr(hhmm, 1, 2)); d <- if (h < 12) nd + 1 else nd
  data.frame(filename = paste0(aru, "_", format(d, "%Y%m%d"), "_", hhmm, "00.wav"), date.monitoringnight = night, manid = spp,
             autoid.kp = "", autoid.sb = "", manid.sb = spp, lat = 43.6, aru.serial = paste0("S-", aru), longitude = -71.7,
             aru.name = aru, date = format(d, "%m/%d/%Y"), time = paste0(hhmm, "00"),
             call.datetime = paste0(format(d, "%Y-%m-%d"), " ", substr(hhmm, 1, 2), ":", substr(hhmm, 3, 4), ":00"), stringsAsFactors = FALSE)
}
v <- rbind(mk("Clerk", "6/27/2026", "EPFU", "2130"), mk("Clerk", "6/27/2026", "EPFU", "0300"), mk("Clerk", "6/28/2026", "LABO", "2200"),
           mk("SugarHill", "6/27/2026", "EPFU", "2215"), mk("Cemetery", "6/27/2026", "MYLU", "2300"), mk("Cemetery", "6/27/2026", "Noise", "2301"),
           mk("Ayers", "6/27/2026", "EPFU", "2045"), mk("Ayers", "7/5/2026", "EPFU", "2045"), mk("Unknown", "6/27/2026", "EPFU", "2100"))

## ---- TEST 1: defaults - aru.list has no $aru.label: $aru.label = $aru.name ---------------
r <- FN(v, dir.load = d.al, save.auto = FALSE)
print(r)
ok(identical(names(r), c("date", "species", "aru.label", "aru.name", "aru.serial", "aru.deployed_count", "aru.active_count",
                         "aru.monitoringnights_count", "aru.detected_count", "passes.total", "mins2.noon.min", "mins2.noon.max")), "columns in Josh's order (no $period.start for 1-day periods)")
ok(all(r$aru.label == r$aru.name), "no $aru.label in the aru.list: $aru.label = $aru.name")
x <- r[r$aru.label == "Clerk" & r$date == "6/27/2026" & r$species == "EPFU", ]
ok(x$passes.total == 2 && x$mins2.noon.min == 570 && x$mins2.noon.max == 900, "Clerk 6/27 EPFU: 2 passes, 21:30 = 570, 03:00 = 900 min from noon")
x <- r[r$aru.label == "Cemetery" & r$species == "All Detections", ]
ok(x$passes.total == 1, "All Detections leaves noise out (trim.noise = TRUE)")
ok(any(r$species == "Noise"), "noise still has its own species row")

## ---- TEST 2: groupby.heading = "habitat", groupby.variables = c("water", "mine") --------
r2 <- FN(v, dir.load = d.al, groupby.heading = "habitat", groupby.variables = c("water", "mine"), save.auto = FALSE)
print(r2)
w <- r2[r2$aru.label == "water" & r2$date == "6/27/2026" & r2$species == "All Detections", ]
m <- r2[r2$aru.label == "mine" & r2$date == "6/27/2026" & r2$species == "All Detections", ]
ok(w$aru.name == "Cemetery; Clerk; SugarHill" && w$aru.active_count == 3, "water: the three ARUs with water in $habitat (Cemetery is 'mine; water')")
ok(m$aru.name == "Ayers; Cemetery" && m$aru.active_count == 2, "mine: the two ARUs with mine in $habitat")
ok(w$aru.serial == "S-Cemetery; S-Clerk; S-SugarHill", "$aru.serial listed for the label")
e <- r2[r2$aru.label == "water" & r2$date == "6/27/2026" & r2$species == "EPFU", ]
ok(e$passes.total == 3 && e$aru.detected_count == 2 && e$mins2.noon.min == 570 && e$mins2.noon.max == 900,
   "water EPFU 6/27: 3 passes, detected at 2 of 3 ARUs, first/last call over both ARUs")
ok(!any(r2$aru.label %in% c("Unknown", "Ayers")), "records not in groupby.variables left out (Unknown, Ayers 7/5 outside its dates)")

## ---- TEST 3: a heading not in the aru.list stops -----------------------------------------
e3 <- tryCatch(FN(v, dir.load = d.al, groupby.heading = "site", save.auto = FALSE), error = function(e) conditionMessage(e))
ok(grepl("^aru.list does not have the heading called by groupby.heading , check file and function settings", e3), "groupby.heading = 'site': stop with Josh's message")
dir.create(file.path(dir.t, "none"))
e3b <- tryCatch(FN(v, dir.load = file.path(dir.t, "none"), groupby.heading = "habitat", save.auto = FALSE), error = function(e) conditionMessage(e))
ok(grepl("does not have the heading", e3b) && grepl("no aru.list file found", e3b), "no aru.list + another heading: same stop")

## ---- TEST 4: aru.list with $aru.label; unmatched records go to the log tab ----------------
d.al2 <- file.path(dir.t, "al2"); dir.create(d.al2)
al2 <- al; al2$aru.label <- c("North Pond", "Sugar Hill", "Cemetery Rd", "Ayers Mine")
write.csv(al2, file.path(d.al2, "Bristol-NH_20261201120000.arulist.csv"), row.names = FALSE)
d.out <- file.path(dir.t, "out"); dir.create(d.out)
r4 <- FN(v, dir.load = d.al2, dir.save = d.out, project.name = "Bristol NH")
ok(setequal(unique(r4$aru.label), c("North Pond", "Sugar Hill", "Cemetery Rd", "Ayers Mine", "Ayers", "Unknown")),
   "labels from the aru.list by $aru.name and date; Ayers 7/5 (outside its dates) and Unknown (not listed) keep $aru.name")
f4 <- list.files(d.out, full.names = TRUE)
ok(length(f4) == 1 && grepl("^Bristol NH_bat\\.calls_20260627to20260705_[0-9]{14}\\.xlsx$", basename(f4)),
   "saved as <project.name>_bat.calls_<first>to<last night>_<timestamp>.xlsx")
ok(identical(readxl::excel_sheets(f4), c("data", "function.inputs", "log", "aru.list")), "tabs: data, function.inputs, log, aru.list")
lg <- as.data.frame(readxl::read_excel(f4, "log")); print(lg)
fl <- lg[lg$source == "function log", ]
ok(all(c("aru.name", "date.start", "date.end", "number.records", "problem") %in% names(lg)) &&
     setequal(fl$aru.name, c("Ayers", "Unknown")) && all(fl$problem == "no matching aru.name in aru.list by date/time") &&
     fl$date.start[fl$aru.name == "Ayers"] == "2026-07-05" && fl$number.records[fl$aru.name == "Unknown"] == 1,
   "log tab: $aru.name, $date.start, $date.end, $number.records, $problem for each unmatched ARU")
ok(nrow(readxl::read_excel(f4, "aru.list")) == 4 && "habitat" %in% names(readxl::read_excel(f4, "aru.list")), "aru.list tab: the file as read")
fi <- as.data.frame(readxl::read_excel(f4, "function.inputs"))
ok(fi$value.used[fi$input == "function"] == "batz.generate.pltfr_bat.calls" && "groupby.heading" %in% fi$input, "function.inputs tab")

## ---- TEST 5: no aru.list - data's own $aru.label kept, else $aru.name ---------------------
v5 <- v; v5$aru.label <- ifelse(v5$aru.name == "Clerk", "Clerk Pond", "")
r5 <- FN(v5, dir.load = file.path(dir.t, "none"), save.auto = FALSE)
ok(setequal(unique(r5$aru.label), c("Clerk Pond", "SugarHill", "Cemetery", "Ayers", "Unknown")), "no aru.list: data's $aru.label kept, blanks take $aru.name")
r5b <- FN(v, dir.load = file.path(dir.t, "none"), save.auto = FALSE)
ok(all(r5b$aru.label == r5b$aru.name), "no aru.list, no $aru.label in data: $aru.label = $aru.name")

## ---- TEST 6: groupby.interval - week ($aru.monitoringnights_count = ARU-nights), month, year, hour ------------
v6 <- rbind(do.call(rbind, lapply(sprintf("6/%d/2026", 26:30), function(n) rbind(mk("Clerk", n, "EPFU", "2200"), mk("SugarHill", n, "Noise", "2300")))),
            mk("Clerk", "7/1/2026", "EPFU", "2200"), mk("Clerk", "7/2/2026", "LABO", "2200"), mk("SugarHill", "7/1/2026", "Noise", "2300"))
r6 <- FN(v6, dir.load = d.al, groupby.heading = "habitat", groupby.interval = "1 week", save.auto = FALSE)
print(r6)
a6 <- r6[r6$species == "All Detections", ]
ok(nrow(a6) == 1 && a6$date == "2026-06-26" && a6$aru.monitoringnights_count == 13 && a6$aru.active_count == 2,
   "1 week: one period from the first night; $aru.monitoringnights_count = 13 ARU-nights (Clerk 7 + SugarHill 6), $aru.active_count = 2")
ok(r6$aru.detected_count[r6$species == "EPFU"] == 1 && r6$passes.total[r6$species == "EPFU"] == 6, "1 week EPFU: 6 passes at 1 ARU")
r6m <- FN(v6, dir.load = d.al, groupby.interval = "month", save.auto = FALSE)
ok(setequal(unique(r6m$date), c("2026-06-01", "2026-07-01")) &&
     r6m$passes.total[r6m$aru.label == "Clerk" & r6m$species == "EPFU" & r6m$date == "2026-06-01"] == 5, "month: monthly totals from the 1st of each month")
r6y <- FN(v6, dir.load = d.al, groupby.interval = "year", save.auto = FALSE)
ok(all(r6y$date == "2026-01-01") && r6y$passes.total[r6y$aru.label == "Clerk" & r6y$species == "EPFU"] == 6, "year: yearly totals from January 1st")
r6s <- FN(v6, dir.load = d.al, groupby.interval = "1 week", groupby.datestart = "2026-06-29", save.auto = FALSE)
ok(setequal(unique(r6s$date), c("2026-06-22", "2026-06-29")), "groupby.datestart = '2026-06-29': weeks counted from that date")
r6h <- FN(v, dir.load = d.al, groupby.interval = "1 hour", save.auto = FALSE)
ok("period.start" %in% names(r6h) && identical(names(r6h)[1:3], c("date", "period.start", "species")), "under a day: $period.start after $date")
h <- r6h[r6h$aru.label == "Clerk" & r6h$date == "6/27/2026" & r6h$species == "EPFU", ]
ok(nrow(h) == 2 && setequal(h$period.start, c("21:00", "03:00")) && all(h$mins2.noon.min == 570) && all(h$mins2.noon.max == 900),
   "1 hour: one row per hour; first/last call over the whole night (24 hours)")
ok(all(h$aru.monitoringnights_count == 1 & h$aru.active_count == 1), "1 hour: counts are for the whole night")
e6 <- tryCatch(FN(v, dir.load = d.al, groupby.interval = "fortnight", save.auto = FALSE), error = function(e) conditionMessage(e))
ok(grepl("groupby.interval", e6), "unreadable groupby.interval stops, naming groupby.interval")
e6b <- tryCatch(FN(v, dir.load = d.al, pool.interval = "1 day", save.auto = FALSE), error = function(e) conditionMessage(e))
ok(grepl("unused argument", e6b), "old pool.interval input is gone")

## ---- TEST 7: alldetections / trim.noid / snake_case -----------------------------------------
v7 <- rbind(v, mk("Clerk", "6/27/2026", "NoID", "2131"))
r7 <- FN(v7, dir.load = d.al, alldetections = FALSE, save.auto = FALSE)
ok(!any(r7$species == "All Detections"), "alldetections = FALSE: no All Detections rows")
r7b <- FN(v7, dir.load = d.al, trim.noid = TRUE, save.auto = FALSE)
ok(r7b$passes.total[r7b$aru.label == "Clerk" & r7b$date == "6/27/2026" & r7b$species == "All Detections"] == 2, "trim.noid = TRUE: NoID left out of All Detections")
r7c <- FN(v, dir.load = d.al, snake_case = TRUE, save.auto = FALSE)
ok(all(c("aru_label", "passes_total", "mins2_noon_min") %in% names(r7c)), "snake_case = TRUE")

## ---- TEST 8: the plot functions read the new frame ------------------------------------------
pin <- Batz:::util_pltfr.calls_in(r6h, "test")
ok(all(c("spp.id", "group", "observation.count", "pool.start", "groupby.date") %in% names(pin)) && !"period.start" %in% names(pin) &&
     identical(pin$observation.count, r6h$passes.total) && identical(pin$group, r6h$aru.label),
   "util_pltfr.calls_in: $species -> $spp.id, $aru.label -> $group, $passes.total -> $observation.count, $period.start -> $pool.start")
cp <- capture.output(col <- Batz:::plotutil_collapse_pools(pin, "test"))
cc <- col[col$group == "Clerk" & col$date == "6/27/2026" & col$spp.id == "EPFU", ]
ok(nrow(cc) == 1 && cc$observation.count == 2 && cc$mins2.noon.min == 570, "hourly rows combined to one row per night for the bar plots")

## ---- TEST 9: aru.list row for several ARUs ("All ARUs"), deployed / active / monitoring nights ----
## Norcross layout: NWS03 moves between sites; one row lists all three ARUs as "All ARUs"
d.al9 <- file.path(dir.t, "al9"); dir.create(d.al9)
al9 <- data.frame(aru.name = c("NWS01", "NWS02", "NWS03", "NWS03", "NWS03;NWS01;NWS02"),
                  aru.label = c("Times Square", "Vinica Vale", "Gulf Dam", "Childs Road", "All ARUs"),
                  date.start = c("5/28/2026", "5/28/2026", "6/3/2026", "6/17/2026", "5/28/2026"),
                  date.end = c("7/12/2026", "7/12/2026", "6/16/2026", "6/28/2026", "7/12/2026"))
write.csv(al9, file.path(d.al9, "Norcross_20261125155329.aru.list.csv"), row.names = FALSE)   # .aru.list file name: default load.pattern
nights <- c(sprintf("6/%d/2026", 1:9))
v9 <- do.call(rbind, lapply(nights, function(n) rbind(mk("NWS01", n, "EPFU", "2100"), mk("NWS02", n, "EPFU", "2200"), mk("NWS02", n, "LABO", "2300"),
                                                    if (as.Date(n, "%m/%d/%Y") >= as.Date("2026-06-03") && n != "6/5/2026") mk("NWS03", n, "EPFU", "2130"))))
v9 <- rbind(v9, mk("NWS01", "6/13/2026", "EPFU", "2100"))      # a day over 12, so m/d/Y is not ambiguous
r9 <- FN(v9, dir.load = d.al9, save.auto = FALSE)
a9 <- r9[r9$aru.label == "All ARUs", ]
s9 <- aggregate(passes.total ~ date + species, r9[r9$aru.label != "All ARUs", ], sum)
m9 <- merge(a9, s9, by = c("date", "species"), suffixes = c("", ".sum"))
ok(nrow(m9) == nrow(a9) && all(m9$passes.total == m9$passes.total.sum), "All ARUs: passes = the three ARUs added up, per species and night")
g <- function(n, col) a9[a9$date == n & a9$species == "All Detections", col]
ok(g("6/2/2026", "aru.deployed_count") == 2 && g("6/2/2026", "aru.active_count") == 2, "6/2: NWS03 not deployed yet (its own rows start 6/3): 2 deployed, 2 active")
ok(g("6/4/2026", "aru.deployed_count") == 3 && g("6/4/2026", "aru.active_count") == 3, "6/4: all three deployed and active")
ok(g("6/5/2026", "aru.deployed_count") == 3 && g("6/5/2026", "aru.active_count") == 2 && g("6/5/2026", "aru.name") == "NWS01; NWS02",
   "6/5: NWS03 deployed but no records: active = deployed - 1")
ok(a9$aru.detected_count[a9$date == "6/4/2026" & a9$species == "EPFU"] == 3 && a9$aru.detected_count[a9$date == "6/4/2026" & a9$species == "LABO"] == 1,
   "$aru.detected_count: ARUs with the species")
w9 <- FN(v9, dir.load = d.al9, groupby.interval = "7 days", save.auto = FALSE)
x9 <- w9[w9$aru.label == "All ARUs" & w9$species == "All Detections", ]
ok(x9$aru.monitoringnights_count[x9$date == "2026-06-01"] == 18 && x9$aru.deployed_count[x9$date == "2026-06-01"] == 3 &&
     x9$aru.active_count[x9$date == "2026-06-01"] == 3, "7 days: 2 ARUs x 7 nights + NWS03 4 nights (6/3-6/7, no 6/5) = 18 ARU-nights")

cat("\nALL TESTS PASSED\n")
