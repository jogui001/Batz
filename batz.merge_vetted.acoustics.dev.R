# =============================================================================
# batz.merge_vetted.acoustics.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.merge_vetted.acoustics() (Batz package).
# Section 1: made-up vetted files, run the whole script. Section 2
# (commented): real files.
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
dir.t <- file.path(tempdir(), "merge_vetted"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)
wr <- function(d, f) write.csv(d, file.path(dir.t, f), row.names = FALSE)

## ---- 1. made-up vetted files ------------------------------------------------------
## A: stationary SM4 file with Serial and a sunregion column
wr(data.frame(Filename = c("SYN-B_20260601_010101_000.wav", "SYN-B_20260601_020202_000.wav", "SYN-B_20260601_010101_000.wav"),
              MonitoringNight = "6/1/2026", `Species Manual ID` = c("Epfu", "", "Epfu"),  # rows 1 and 3 identical
              `WA|Kaleidoscope|Auto ID` = c("EPTFUS", "LASNOC", "EPTFUS"), SppAccp = c("Epfu", "Laci", "Epfu"),
              Lat = "44.00000 -68.00000", Serial = "S4U00002", sunregion = "penobscotbay",
              check.names = FALSE), "a_vetted.csv")
## B: mobile file, no Serial column
wr(data.frame(Filename = "105059-MOB_20260716_220211_000.wav", MonitoringNight = "7/16/2026",
              Lat = "44.76230 -70.89998", `Species Manual ID` = "Lano", `WA|Kaleidoscope|Auto ID` = "LASNOC",
              SppAccp = "Lano", check.names = FALSE), "b_vetted.csv")
## C: wav named by serial number, with a site column
wr(data.frame(Filename = "656346_20230506_180008_000.wav", MonitoringNight = "5/6/2023", Lat = "45.1 -69.1",
              `Species Manual ID` = "Mylu", SppAccp = "Mylu", Serial = "656346", site = "Clerk",
              check.names = FALSE), "c_vetted.csv")
## D: missing Lat -> skipped
wr(data.frame(Filename = "X_20260601_010101_000.wav", MonitoringNight = "6/1/2026", `Species Manual ID` = "Epfu",
              SppAccp = "Epfu", check.names = FALSE), "d_vetted.csv")

r <- batz.merge_vetted.acoustics(dir.load = dir.t, log.file = TRUE, save.auto = FALSE)
v <- r$vetted.merged
print(v)
ok(!"sunregion" %in% names(v), "no $sunregion in the output (even when a file has one)")
ok(identical(names(v)[1:12], c("filename", "date.monitoringnight", "aru.name", "aru.label", "aru.model", "aru.serial", "lat", "longitude",
                               "manid", "autoid.kp", "autoid.sb", "date")), "column order ($aru.label after $aru.name)")
ok(identical(v$aru.label, v$aru.name), "no aru.list: $aru.label = $aru.name")
ok(nrow(v) == 4, "duplicate row removed (A has one exact duplicate), D skipped")
ok(is.na(v$aru.serial[v$aru.name == "105059-MOB"]), "no Serial column: $aru.serial NA, file kept")
ok(v$aru.name[v$filename == "656346_20230506_180008_000.wav"] == "Clerk", "wav named by serial: $aru.name from $site")
ok(all(c("manid.kp", "manid.sb") %in% names(v)) && isTRUE(v$manid.kp[v$filename == "SYN-B_20260601_020202_000.wav"] == "lano"),
   "blank $manid filled from the auto IDs in $manid.kp / $manid.sb")
ok(isTRUE(all.equal(v$longitude[v$aru.name == "SYN-B"][1], -68)), "$lat split into $lat / $longitude")
ok(nrow(r$vetted.merged_log.file) == 1 && grepl("lat", r$vetted.merged_log.file$headers.missing), "log: D skipped for mismatched headers")

r2 <- batz.merge_vetted.acoustics(dir.load = dir.t, snake_case = TRUE, manid.kp = FALSE, manid.sb = FALSE, save.auto = FALSE)
ok("date_monitoringnight" %in% names(r2$vetted.merged) && !any(c("manid_kp", "manid_sb") %in% names(r2$vetted.merged)),
   "snake_case = TRUE; manid.kp / manid.sb = FALSE")

## ---- 2. real files -------------------------------------------------------------------
# r <- batz.merge_vetted.acoustics(dir.load = "C:/.../vetted", dir.sub = TRUE, log.file = TRUE,
#                                  dir.save = "C:/.../out", project.name = "<project>")
# head(r$vetted.merged_summary)
# head(r$vetted.merged)

## ---- input headers printed as required / optional (2026-11-30, per Josh) ----------
hl <- capture.output(hd <- Batz:::vetted.input.headers.print(c("autoid", "auto.arbimon")))
cat(hl, sep = "\n")
stopifnot(identical(hd$status[hd$header %in% c("Filename", "MonitoringNight", "Species Manual ID", "Lat")], rep("required", 4)),
          all(hd$status[hd$header %in% c("Longitude", "Serial", "aru.name")] == "optional"),
          any(grepl("auto.arbimon", hd$header)))
e.dir <- file.path(tempdir(), "vetted_empty"); dir.create(e.dir, showWarnings = FALSE)
stopifnot(any(grepl("^Input file headers", capture.output(batz.merge_vetted.acoustics(dir.load = e.dir, save.auto = FALSE)))))

## ---- 3. vetting summary and saving (2026-12-07, per Josh) ----------------------------
## one row per $aru.name and $species; species from every ID column (blanks, NOISE, NoID left out);
## $autoid.kp_count only with manid.kp = TRUE, $autoid.sb_count only with manid.sb = TRUE
s.dir <- file.path(tempdir(), "vetted_summary"); unlink(s.dir, recursive = TRUE); dir.create(s.dir)
write.csv(data.frame(Filename = sprintf("SUM-1_20260601_0%d0000_000.wav", 1:6), MonitoringNight = "6/1/2026",
              `Species Manual ID` = c("Epfu", "Epfu", "", "Lano", "NoID", "Mylu"),
              `WA|Kaleidoscope|Auto ID` = c("EPTFUS", "LASNOC", "EPTFUS", "LASNOC", "NOISE", "MYOLUC"),
              SppAccp = c("Epfu", "Epfu", "Laci", "", "Epfu", ""),
              Lat = "44.0 -68.0", check.names = FALSE), file.path(s.dir, "sum_vetted.csv"), row.names = FALSE)
out.dir <- file.path(s.dir, "out")
r3 <- batz.merge_vetted.acoustics(dir.load = s.dir, dir.save = out.dir, project.name = "Test Proj")
sm <- r3$vetted.merged_summary
print(sm)
ok(identical(names(sm), c("aru.name", "species", "autoid.kp_count", "manid_count", "autoid.sb_count")), "summary columns, in order")
ok(!any(tolower(sm$species) %in% c("noise", "noid", "")), "blanks, NOISE and NoID are not species")
row <- function(sp) sm[sm$aru.name == "SUM-1" & sm$species == sp, ]
ok(row("epfu")$autoid.kp_count == 2 && row("epfu")$manid_count == 2 && row("epfu")$autoid.sb_count == 3,
   "epfu: 2 k-Pro, 2 manual, 3 SonoBat")
ok(row("laci")$autoid.kp_count == 0 && row("laci")$manid_count == 0 && row("laci")$autoid.sb_count == 1,
   "species found in one ID column only: 0 in the others")
ok(identical(sm, r3$vetted.merged_summary) && exists("vetted.merged_summary"), "summary also assigned in the calling environment")
f <- list.files(out.dir)
ok(length(f) == 2 && any(grepl("^Test-Proj_vetted\\.merged_[0-9]{14}\\.xlsx$", f)) &&
     any(grepl("^Test-Proj_vetted\\.merged_summary_[0-9]{14}\\.xlsx$", f)), "save.auto = TRUE: both .xlsx files saved in dir.save")
fm <- file.path(out.dir, f[grepl("merged_[0-9]", f)])
ok(identical(readxl::excel_sheets(fm), c("data", "function.inputs", "log")), "tabs: data, function.inputs, log")
fs <- as.data.frame(readxl::read_excel(fm, "function.inputs"))
ok(identical(fs$input[1:3], c("function", "date.run", "Batz.version")) && fs$value.used[1] == "batz.merge_vetted.acoustics" &&
     "dir.load" %in% fs$input, "function.inputs: function, date.run, Batz.version, then every argument")
## manid.kp / manid.sb = FALSE: no auto-ID counts for that program
r4 <- batz.merge_vetted.acoustics(dir.load = s.dir, manid.kp = FALSE, manid.sb = FALSE, save.auto = FALSE)
ok(identical(names(r4$vetted.merged_summary), c("aru.name", "species", "manid_count")), "manid.kp / manid.sb = FALSE: only $manid_count")
## vetting.summary = FALSE: no summary; save.auto = FALSE: nothing saved
o2 <- file.path(s.dir, "out2")
r5 <- batz.merge_vetted.acoustics(dir.load = s.dir, vetting.summary = FALSE, save.auto = FALSE, dir.save = o2)
ok(is.null(r5$vetted.merged_summary) && !dir.exists(o2), "vetting.summary = FALSE / save.auto = FALSE")
## snake_case also applies to the summary
r6 <- batz.merge_vetted.acoustics(dir.load = s.dir, snake_case = TRUE, save.auto = FALSE)
ok("autoid_kp_count" %in% names(r6$vetted.merged_summary), "snake_case: $autoid_kp_count")

cat("\nALL TESTS PASSED\n")

## ---- 4. aru.list -> $aru.label (2026-12-14, per Josh) --------------------------------
## $aru.label from aru.list when $aru.name matches and the night is within $date.start - $date.end; else $aru.name
l.dir <- file.path(tempdir(), "vetted_arulist"); unlink(l.dir, recursive = TRUE); dir.create(l.dir)
write.csv(data.frame(Filename = c("ARU1_20260601_210000_000.wav", "ARU1_20260702_010000_000.wav", "ARU1_20260801_210000_000.wav",
                                  "ARU2_20260601_210000_000.wav", "ARU3_20260601_210000_000.wav"),
                     MonitoringNight = c("6/1/2026", "7/1/2026", "8/1/2026", "6/1/2026", "6/1/2026"),
                     `Species Manual ID` = "Epfu", SppAccp = "Epfu", Lat = "44.0 -68.0", check.names = FALSE),
          file.path(l.dir, "l_vetted.csv"), row.names = FALSE)
al <- data.frame(ARU.Name = c("aru1", "ARU1", "ARU2"), aru_label = c("North Pond", "South Pond", "Barn"),
                 date.start = c("5/15/2026", "2026-06-20", ""), date.end = c("6/19/2026", "7/31/2026", ""))
r4 <- batz.merge_vetted.acoustics(aru.list = al, dir.load = l.dir, save.auto = FALSE, vetting.summary = FALSE)
v4 <- r4$vetted.merged
print(v4[, c("aru.name", "date.monitoringnight", "aru.label")])
lab <- function(f) v4$aru.label[v4$filename == f]
ok(lab("ARU1_20260601_210000_000.wav") == "North Pond", "ARU1 6/1 in the first window (case and \".\"/\"_\" in headers ignored)")
ok(lab("ARU1_20260702_010000_000.wav") == "South Pond", "ARU1 night 7/1 (call after midnight) in the second window")
ok(lab("ARU1_20260801_210000_000.wav") == "ARU1", "ARU1 8/1 outside both windows: $aru.name")
ok(lab("ARU2_20260601_210000_000.wav") == "Barn", "blank $date.start / $date.end: open")
ok(lab("ARU3_20260601_210000_000.wav") == "ARU3", "ARU3 not in aru.list: $aru.name")
## from a CSV path and from a list
f.al <- file.path(l.dir, "test.arulist.csv"); write.csv(al, f.al, row.names = FALSE)
r5 <- batz.merge_vetted.acoustics(aru.list = f.al, dir.load = l.dir, load.pattern = "*vetted.csv", save.auto = FALSE, vetting.summary = FALSE)
ok(identical(r5$vetted.merged$aru.label, v4$aru.label), "aru.list as a CSV path")
r6 <- batz.merge_vetted.acoustics(aru.list = list(aru.list = al, log = data.frame(x = 1)), dir.load = l.dir, save.auto = FALSE, vetting.summary = FALSE)
ok(identical(r6$vetted.merged$aru.label, v4$aru.label), "aru.list inside a list")
## errors
e <- try(batz.merge_vetted.acoustics(aru.list = data.frame(aru.name = "ARU1"), dir.load = l.dir, save.auto = FALSE), silent = TRUE)
ok(inherits(e, "try-error") && grepl("aru.list \\$aru.label", e), "no $aru.label in aru.list: stops")
e <- try(batz.merge_vetted.acoustics(aru.list = transform(al, date.end = "not a date"), dir.load = l.dir, save.auto = FALSE), silent = TRUE)
ok(inherits(e, "try-error") && grepl("not read as dates", e), "unreadable aru.list date: stops")
## snake_case
r7 <- batz.merge_vetted.acoustics(aru.list = al, dir.load = l.dir, save.auto = FALSE, vetting.summary = FALSE, snake_case = TRUE)
ok("aru_label" %in% names(r7$vetted.merged), "snake_case: $aru_label")
