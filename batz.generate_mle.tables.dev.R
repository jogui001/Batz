# =============================================================================
# batz.generate_mle.tables.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate_mle.tables() (Batz package).
# Section 1: two made-up Kaleidoscope by-site-by-night files, run the whole
# script. Section 2 (commented): real files.
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
dir.t <- file.path(tempdir(), "mle_tables"); unlink(dir.t, recursive = TRUE); dir.create(file.path(dir.t, "in", "sub"), recursive = TRUE)

## ---- 1. made-up inputs ---------------------------------------------------------------
hdr <- "Site,Date,HiF passes,LoF passes,total passes,__,Myle,Myse,Mylu,Epfu,__,#Myle,#Myse,#Mylu,#Epfu,__,#Files,#IDs,#wBats,#noIDs"
f1 <- c(hdr,
        "Pond,5/28/2026,10,0,10,,1,0.05,0.0049,0.0567,,0,3,4,3,,12,10,10,2",
        "Pond,5/29/2026,0,2,2,,1,1,0.01,0.0123,,0,0,1,1,,4,2,2,2",
        ",,,,,,,,,,,,,,,,,,,",
        "Pond,All Nights,10,2,12,,1,0.04,0.002,0.051,,0,3,5,4,,16,12,12,4",
        ",all sites and nights,10,2,12,,1,0.04,0.002,0.051,,0,3,5,4,,16,12,12,4")
f2 <- c(hdr,
        "Road,20260601,5,5,10,,0.98,1,1,0.5,,1,0,0,9,,20,10,10,10",
        "Road,all nights,5,5,10,,0.98,1,1,0.5,,1,0,0,9,,20,10,10,10")
writeLines(f1, file.path(dir.t, "in", "A_ProjectSummary_bySite_byNight.csv"))
writeLines(f2, file.path(dir.t, "in", "sub", "B_ProjectSummary_bySite_byNight.MLE.csv"))
writeLines(c("Site,Date,foo", "x,1,2"), file.path(dir.t, "in", "C_bySite_byNight.csv"))   # wrong headers -> skipped

## defaults: table1, zero.symbol "0", 3 dp, cuts 0.05 / 0.01
r <- batz.generate_mle.tables(dir.load = file.path(dir.t, "in"), dir.save = file.path(dir.t, "out"), project.name = "Test Proj")
m <- r$mle.merged; print(m[, 1:9])
ok(file.exists(r$file) && grepl("^Test-Proj_mle\\.tables_[0-9]{14}\\.xlsx$", basename(r$file)), "saved as <project.name>_mle.tables_<stamp>.xlsx")
ok(nrow(m) == 5 && sum(m$row.type == "all nights") == 2, "3 nights + 2 site summaries; blank and 'all sites and nights' rows dropped")
ok(identical(m, mle.merged), "mle.merged made in the calling environment")
ok(all(m$date[m$row.type == "night"] == as.Date(c("2026-05-28", "2026-05-29", "2026-06-01"))), "m/d/Y and YYYYMMDD dates read")
ok(all(c("pvalue.myle", "passes.epfu", "files.noid") %in% names(m)), "species columns in code4 (lower case) in mle.merged")
ok(nrow(r$mle.merged_log.file) == 1 && r$mle.merged_log.file$reason == "mismatched headers", "wrong-header file skipped and logged")
pv <- r$tables[["P-values"]]; print(pv)
ok(identical(names(pv), c("Site", "Date", "HiF", "LoF", "Total", "MYLE", "MYSE", "MYLU", "EPFU")), "P-values headers (codes in capitals)")
ok(identical(pv$Date[m$row.type == "all nights"], c("All 2 Nights", "All 1 Nights")), "summary row: All <n> Nights")
ok(pv$MYLE[1] == "1" && pv$MYLE[4] == "0.98", "1 shown as 1, 0.980 as 0.98")
ok(pv$MYSE[1] == "*" && pv$MYLU[1] == "**" && pv$MYLU[2] == "*" && pv$EPFU[2] == "*" && pv$EPFU[1] == "0.057",
   "0.05 -> *, 0.0049 -> **, 0.01 -> *, 0.0123 -> *, 0.0567 -> 0.057")
ok(pv$LoF[1] == 0, "zero.symbol = '0': zeros unchanged")

## zero.symbol, pvalue.dp, pvalue.symbol, table2, nothing saved
r2 <- batz.generate_mle.tables(dir.load = file.path(dir.t, "in"), save.auto = FALSE, log.file = FALSE,
                               table.style = "table2", zero.symbol = "-", pvalue.dp = 2, pvalue.symbol = c("a", "b"))
pv2 <- r2$tables[["P-values"]]; nb2 <- r2$tables$Numbers
ok(is.na(r2$file) && is.null(r2$mle.merged_log.file), "save.auto = FALSE: nothing saved; log.file = FALSE: no log")
ok(pv2$LoF[1] == "-" && pv2$HiF[1] == "10" && nb2$MYLE[1] == "-", "zero.symbol = '-': only exact zeros replaced (10 stays 10)")
ok(pv2$MYSE[1] == "a" && pv2$MYLU[1] == "b" && pv2$EPFU[1] == "0.06" && pv2$MYLU[2] == "a", "pvalue.dp = 2 and own symbols")
r3 <- batz.generate_mle.tables(dir.load = file.path(dir.t, "in"), save.auto = FALSE, zero.symbol = "")
ok(r3$tables$Numbers$MYLE[1] == "" && r3$tables$Numbers$Files[1] == "12", "zero.symbol = '': zeros blank")
r4 <- batz.generate_mle.tables(dir.load = file.path(dir.t, "in"), save.auto = FALSE, table.style = "table3")
ok(nrow(r4$tables[["P-values"]]) == 2 && nrow(r4$tables$Numbers) == 2 && all(grepl("^All [0-9]+ Nights$", r4$tables$Numbers$Date)),
   "table3: only the All <n> Nights row of each site")
ok(nrow(r4$tables$Raw) == 5, "table3: Raw keeps every row")
r5 <- batz.generate_mle.tables(dir.load = file.path(dir.t, "in"), save.auto = FALSE, table.style = "table4")
n5 <- r5$tables$Numbers; print(n5)
ok(identical(names(n5)[1:4], c("Site", "Date Start", "Date End", "Total Nights")), "table4: Date replaced by Date Start, Date End, Total Nights")
ok(n5$`Date Start`[1] == as.Date("2026-05-28") && n5$`Date End`[1] == as.Date("2026-05-29") && n5$`Total Nights`[1] == 2 &&
   n5$`Total Nights`[2] == 1, "table4: first / last night and number of nights per detector")
ok(identical(names(r$tables$Raw)[1:5], c("Site", "Date", "HiF", "LoF", "Total")), "Raw sheet: values as read")

cat("\nAll batz.generate_mle.tables() checks passed.\n")

## ---- 2. real files (edit paths) ------------------------------------------------------------
# r <- batz.generate_mle.tables(dir.load = "C:/path/to/MLE", dir.save = "C:/path/to/out",
#                               project.name = "NWS", table.style = "table2",
#                               zero.symbol = "-", date.format = "%m-%d-%y")
# View(mle.merged)
