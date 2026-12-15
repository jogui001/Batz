# =============================================================================
# batz.util_files.list.dev.R  -  dev/test script (2026-11-30, per Josh)
# Keep this file OUTSIDE the package's R/ folder.
#
# util_files.list() is the shared helper every Batz function with a dir.load input
# uses to find its files, so dir.load can be one folder or several, e.g.
#   dir.load = c(wd.in, wd.out), dir.sub = TRUE
# - every folder must exist (else the run stops, naming the missing ones);
# - a file found more than once (a folder inside another, or given twice) is read once (NOTE);
# - messages list the folders separated by "; ".
# Functions: batz.datawrangler_load.files, batz.generate_arumeta.eventlog,
# batz.generate.pltfr_bat.calls, batz.generate_suntimes.arulist,
# batz.generate_weatherunderground.arulist, batz.merge_aru.meta,
# batz.merge_sitevisit.acoustics, batz.merge_sm.logfiles, batz.merge_sm4.logfiles,
# batz.merge_sm5.logfiles, batz.merge_temp.logger, batz.merge_vetted.acoustics,
# batz.treeusa_recode.names.
# =============================================================================
library(Batz)

wd.in  <- file.path(tempdir(), "files_in");  wd.out <- file.path(wd.in, "out")
dir.create(wd.out, recursive = TRUE, showWarnings = FALSE)
al <- data.frame(aru.name = c("A1", "A2"), longitude = -70.1, latitude = 43.1, date.start = "7/1/2026", date.end = "7/3/2026",
                 time.zone = "America/New_York", sunregion = "SR1", sunregion.longitude = -70.1, sunregion.latitude = 43.1)
write.csv(al, file.path(wd.in, "in.arulist.csv"), row.names = FALSE)
al2 <- al; al2$aru.name <- c("B1", "B2")
write.csv(al2, file.path(wd.out, "out.arulist.csv"), row.names = FALSE)

## ---- TEST 1: the helper ----------------------------------------------------------
f <- Batz:::util_files.list(c(wd.in, wd.out), pattern = "arulist", dir.sub = TRUE, FN = "test")   # NOTE: 1 file found more than once
stopifnot(length(f) == 2)
e <- try(Batz:::util_files.list(c(wd.in, file.path(tempdir(), "no_such_folder")), FN = "test"), silent = TRUE)
stopifnot(grepl("dir.load folder\\(s\\) not found: .*no_such_folder", e))
stopifnot(Batz:::util_dir.label(c("a", "b")) == "a; b")
## file date stamp: YYYYMMDDHHMMSS (or YYYYMMDD) in the name, else when it was saved
s <- Batz:::util_file.stamp(c("x_20261118173904.arulist.csv", "x_20261101.arulist.csv"))
stopifnot(format(s[1], "%Y%m%d%H%M%S") == "20261118173904", format(s[2], "%Y%m%d") == "20261101")

## ---- TEST 2: two folders, one inside the other, dir.sub = TRUE -----------------------
st <- batz.generate_suntimes.arulist(dir.load = c(wd.in, wd.out), dir.sub = TRUE, write.output = FALSE)
stopifnot(identical(sort(st$arulist$aru.name), c("A1", "A2", "B1", "B2")))           # each file read once

## ---- TEST 3: a missing folder stops every function (no more "condition has length > 1") ----
e <- try(batz.merge_sitevisit.acoustics(dir.load = c(wd.in, file.path(tempdir(), "no_such_folder"))), silent = TRUE)
stopifnot(grepl("not found", e))

## ---- TEST 4: batz.generate.pltfr_bat.calls - aru.lists from several folders ------------
## exact duplicate rows kept once; an $aru.name listed in more than one file for the same dates
## keeps the rows of the newest file (date stamp in the name, else when saved)
pf1 <- file.path(tempdir(), "pf1"); pf2 <- file.path(tempdir(), "pf2")
dir.create(pf1, showWarnings = FALSE); dir.create(pf2, showWarnings = FALSE)
write.csv(data.frame(aru.name = c("A1", "A3"), sunregion = c("R1", "R3"), date.start = "6/1/2026", date.end = c("7/31/2026", "8/31/2026")),
          file.path(pf1, "p_20261101120000.arulist.csv"), row.names = FALSE)
write.csv(data.frame(aru.name = c("A1", "A2", "A2", "A3"), sunregion = c("R9", "R2", "R22", "R3"),
                     date.start = c("7/1/2026", "6/1/2026", "7/1/2026", "6/1/2026"), date.end = c("8/31/2026", "6/30/2026", "7/31/2026", "8/31/2026")),
          file.path(pf2, "p_20261115120000.arulist.csv"), row.names = FALSE)
d <- data.frame(aru.name = c("A1", "A2", "A2", "A3"), date.monitoringnight = c("2026-06-15", "2026-06-15", "2026-07-15", "2026-07-01"),
                manid.sb = "EPFU", manid = "EPFU", autoid.kp = "EPFU", autoid.sb = "EPFU", lat = 43, longitude = -70, filename = "f.wav",
                date = c("20260615", "20260615", "20260715", "20260701"), time = "220000",
                call.datetime = c("2026-06-15 22:00:00", "2026-06-15 22:00:00", "2026-07-15 22:00:00", "2026-07-01 22:00:00"), aru.serial = "x")
pf <- suppressWarnings(batz.generate.pltfr_bat.calls(d, dir.load = c(pf1, pf2), groupby.heading = "sunregion", save.auto = FALSE))
## NOTE: 1 duplicate aru.list row(s) removed.
## NOTE: ... listed in more than one aru.list file for the same dates - the most recent file is used; not used: A1 (p_20261101120000.arulist.csv)
## A1 on 6/15 then has no aru.list row for that night: $aru.label = A1 (log tab)
u <- unique(pf[c("aru.name", "aru.label", "date")]); u <- u[order(u$aru.name, u$date), ]; print(u)
stopifnot(identical(u$aru.label, c("A1", "R2", "R22", "R3")))     # A2: the row whose dates hold the night

cat("\nALL TESTS PASSED\n")
