# =============================================================================
# batz.merge_sm.logfiles.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.merge_sm.logfiles() (Batz package).
# Merges Song Meter summary logs into SM4, SM5_1.5 and SM5_1.6, detected from
# each file's headers. A version with no data is not created.
# The tests write small SM4 and SM5 (firmware 1.6) summary files to a temp
# folder, so no real data is needed. To run on real data, set test.dir below.
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }

## ---- test files: one SM4, one SM5 firmware 1.6, no SM5 firmware 1.5 ---------
test.dir <- file.path(tempdir(), "sm_logs_test"); dir.create(test.dir, showWarnings = FALSE)
writeLines(c("DATE,TIME,LAT,NS,LON,EW,POWER(V),TEMP(C),#FILES,#SCRUBBED,MIC0 TYPE",
             "2026-Jun-05,20:00:00,44.5,N,70.6,W,12.1,18.5,10,0,U2",
             "2026-Jun-06,20:00:00,44.5,N,70.6,W,12.0,17.0,12,1,U2"),
           file.path(test.dir, "AYERS_A_Summary.txt"))
writeLines(c("DATE,TIME,LAT,NS,LON,EW,POWER(V),TEMP(C),#ACFILES,#ACL,#ACR",
             "2026-Jun-05,20:00:00,43.6,N,71.7,W,5.1,19.0,30,15,15",
             "2026-Jun-06,20:00:00,43.6,N,71.7,W,5.0,18.0,28,14,14"),
           file.path(test.dir, "NEW16_A_Summary.txt"))

## ---- 1. no SM5.1.5 files: SM5_1.5 is not created --------------------------
rm(list = intersect(c("SM4", "SM5_1.5", "SM5_1.6", "log.file_sm"), ls()))
r1 <- batz.merge_sm.logfiles(dir.load = test.dir, log.file = TRUE)       # NOTE names SM5_1.5
print(names(r1))
ok(setequal(names(r1), c("SM4", "SM5_1.6", "log.file_sm")), "returns SM4, SM5_1.6, log.file_sm only")
ok(!exists("SM5_1.5", inherits = FALSE), "SM5_1.5 not created in the workspace")
ok(nrow(SM4) == 2 && nrow(SM5_1.6) == 2, "SM4 and SM5_1.6 have 2 rows each")
print(log.file_sm[, c("aru.name", "version", "records", "load.status", "reason")])

## ---- 2. only SM4 files: both SM5 data frames left out -----------------------
d2 <- file.path(tempdir(), "sm_logs_sm4only"); dir.create(d2, showWarnings = FALSE)
invisible(file.copy(file.path(test.dir, "AYERS_A_Summary.txt"), d2, overwrite = TRUE))
r2 <- batz.merge_sm.logfiles(dir.load = d2)
ok(identical(names(r2), "SM4"), "only SM4 returned")

## ---- 3. empty folder: nothing returned except the log -----------------------
d3 <- file.path(tempdir(), "sm_logs_empty"); dir.create(d3, showWarnings = FALSE)
r3 <- batz.merge_sm.logfiles(dir.load = d3, log.file = TRUE)
ok(identical(names(r3), "log.file_sm"), "empty folder: only log.file_sm")

## ---- 4. output columns: $latitude / $longitude signed, no $X/$Y (2026-11-06) ----
print(names(SM4))      # aru.name, date, time, latitude, ns, longitude, ew, power.v, temperature.c, files, scrubbed, mic0.type
print(names(SM5_1.6))  # aru.name, date, time, latitude, ns, longitude, ew, power.v, temperature.c, acfiles, acl, acr
ok(identical(names(SM4), c("aru.name", "date", "time", "latitude", "ns", "longitude", "ew", "power.v",
                           "temperature.c", "files", "scrubbed", "mic0.type")), "SM4 headers")
ok(!any(c("X", "Y", "lat") %in% c(names(SM4), names(SM5_1.6))), "no $X, $Y or $lat")
ok(all(SM4$longitude == -70.6) && all(SM4$latitude == 44.5), "EW = W -> negative longitude; NS = N -> positive latitude")
ok(all(grepl("^\\d{4}-\\d{2}-\\d{2}$", SM4$date)), "dates YYYY-MM-DD")

## ---- 5. south / east coordinates -------------------------------------------
d5 <- file.path(tempdir(), "sm_logs_se"); dir.create(d5, showWarnings = FALSE)
writeLines(c("DATE,TIME,LAT,NS,LON,EW,POWER(V),TEMP(C),#FILES,#SCRUBBED,MIC0 TYPE",
             "2026-Jun-05,20:00:00,33.9,S,151.2,E,12.1,18.5,10,0,U2"),
           file.path(d5, "SYD_A_Summary.txt"))
r5 <- batz.merge_sm.logfiles(dir.load = d5)
ok(r5$SM4$latitude == -33.9 && r5$SM4$longitude == 151.2, "NS = S -> negative latitude; EW = E -> positive longitude")
## the merged logs go straight into batz.summarize_aruloc.coordinates() (needs $latitude/$longitude)

## ---- ARU files: one workbook per aru.list $aru.name / $aru.label (2026-12-17) ----
## Self-contained: needs the installed Batz package and readxl.
okA <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
da <- file.path(tempdir(), "sm_arufiles"); unlink(da, recursive = TRUE); dir.create(da)
writeLines(c("DATE,TIME,LAT,NS,LON,EW,POWER(V),TEMP(C),#FILES,#SCRUBBED,MIC0 TYPE",
             "2026-Jun-05,20:00:00,44.5,N,70.6,W,12.1,18.5,10,0,U2",
             "2026-Jun-06,20:00:00,44.5,N,70.6,W,12.0,17.0,12,1,U2",
             "2026-Jun-20,20:00:00,44.5,N,70.6,W,12.0,17.0,12,1,U2"), file.path(da, "AYERS_A_Summary.txt"))
writeLines(c("DATE,TIME,LAT,NS,LON,EW,POWER(V),TEMP(C),#ACFILES,#ACL,#ACR",
             "2026-Jun-05,20:00:00,43.6,N,71.7,W,5.1,19.0,30,15,15",
             "2026-Jun-06,20:00:00,43.6,N,71.7,W,5.0,18.0,28,14,14"), file.path(da, "NWS01_A_Summary.txt"))
al <- data.frame(aru.name   = c("AYERS", "AYERS", "NWS01", "AYERS;NWS01", "GHOST"),
                 aru.label  = c("Gulf Dam", "Childs Road", "Times Square", "All ARUs", "Nowhere"),
                 date.start = c("6/1/2026", "6/15/2026", "6/1/2026", "6/1/2026", "6/1/2026"),
                 date.end   = c("6/10/2026", "6/30/2026", "6/30/2026", "6/30/2026", "6/30/2026"))
oa <- file.path(tempdir(), "sm_arufiles_out"); unlink(oa, recursive = TRUE)
batz.merge_sm.logfiles(aru.list = al, dir.load = da, dir.save = oa)
fa <- list.files(oa)
print(fa)
okA(length(fa) == 4, "one workbook per aru.list $aru.name / $aru.label with data")
okA(all(grepl("^ARU\\.name.+_site.+_[0-9]{8}to[0-9]{8}_[0-9]{14}\\.xlsx$", fa)), "names ARU.name<aru.name>_site<aru.label>_<min>to<max>_<timestamp>.xlsx")
okA(!any(grepl("GHOST", fa)), "aru.list row with no data: no file")
f1 <- file.path(oa, fa[1])
okA(identical(readxl::excel_sheets(f1)[1:2], c("data", "log")), "tab 1 = data, tab 2 = log")
okA(all(c("function.inputs", "aru.list") %in% readxl::excel_sheets(f1)), "function.inputs and aru.list tabs")
d1 <- as.data.frame(readxl::read_excel(f1, "data"))
okA(identical(names(d1)[1:2], c("aru.name", "aru.label")), "$aru.label right after $aru.name")
if (any(grepl("siteGulf Dam_20260605to20260606", fa)))
  okA(nrow(as.data.frame(readxl::read_excel(file.path(oa, grep("siteGulf Dam", fa, value = TRUE)), "data"))) == 2,
      "Gulf Dam: only the rows in its $date.start - $date.end (6/5, 6/6)")
## no aru.list: no files
ob <- file.path(tempdir(), "sm_arufiles_none"); unlink(ob, recursive = TRUE)
batz.merge_sm.logfiles(dir.load = da, dir.save = ob)
okA(!dir.exists(ob) || !length(list.files(ob)), "no aru.list: no files saved")
## save.auto = FALSE: no files
oc <- file.path(tempdir(), "sm_arufiles_false"); unlink(oc, recursive = TRUE)
batz.merge_sm.logfiles(aru.list = al, dir.load = da, save.auto = FALSE, dir.save = oc)
okA(!dir.exists(oc), "save.auto = FALSE: nothing saved")
## unreadable aru.list date stops
e <- try(batz.merge_sm.logfiles(aru.list = transform(al, date.start = "not a date"), dir.load = da, dir.save = oc), silent = TRUE)
okA(inherits(e, "try-error") && grepl("not read as dates", e), "unreadable aru.list date stops")
cat("\nARU FILES TESTS PASSED\n")

cat("\nALL TESTS PASSED\n")

## ---- real data (edit the path) ----------------------------------------------
# dir.logs <- "C:/path/to/SM summary files"
# batz.merge_sm.logfiles(aru.list = "C:/path/to/project.arulist.csv", dir.load = dir.logs, dir.sub = TRUE,
#                        dir.save = "C:/path/to/out", log.file = TRUE)
# table(log.file_sm$version, log.file_sm$load.status)
