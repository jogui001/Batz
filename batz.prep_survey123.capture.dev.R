# =============================================================================
# batz.prep_survey123.capture.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.prep_survey123.capture() (Batz package).
# Makes its own small forms in a temporary folder; needs readxl and openxlsx
# (and officer, xml2 for the appendix check). The KAWW call is at the end.
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
stops <- function(expr, txt) { e <- try(expr, silent = TRUE); inherits(e, "try-error") && grepl(txt, e) }
d.in <- file.path(tempdir(), "cap_in"); d.out <- file.path(tempdir(), "cap_out"); unlink(c(d.in, d.out), recursive = TRUE); dir.create(d.in)
utc <- function(x) as.POSIXct(paste(x, "16:00"), tz = "UTC")

## ---- made-up forms: Pond trapped 7/20 and 7/21, Hill 7/22; project Other on 7/22 -------------------------
cs <- data.frame(ObjectID = 1:4, GlobalID = paste0("g", 1:4), Date = utc(c("2026-07-20", "2026-07-21", "2026-07-22", "2026-07-22")), `Net Acoustics Deployed?` = c("yes", "yes", "no", "no"),
                 Project = c("TEST", "TEST", "TEST", "Two"), Site = c("Pond", "Pond", "Hill", "Lake"), `Start Time` = c("20:30", "20:30", "20:45", "20:30"), `End Time` = c("01:00", "10:30", "12:15", "23:30"),
                 `Total Number of Bats Captured` = c(3, 1, 0, 0), `Dominant Tree Species` = "Oak", `Net A Height` = c(3, 3, 1, 1), `Net A Length` = c(12, 12, 6, 6), `Net A Feature` = "Road",
                 `Net B Height` = c(1, NA, NA, NA), `Net B Length` = c(9, NA, NA, NA), `Net B Feature` = c("Harp in trail", NA, NA, NA), `New Question` = c("x", NA, NA, NA), x = -68.6, y = 45.9, check.names = FALSE)
an <- data.frame(ObjectID = 1, GlobalID = "a1", `Net Name` = "A2", `Net Height` = 1, `Net Length` = 6, `Net Feature` = "Stream", ParentGlobalID = "g2", check.names = FALSE)
ac <- data.frame(ObjectID = 1:5, GlobalID = paste0("r", 1:5), `ARU Serial Number` = c("S4U100", "S4U100", "S4U100", "S4U1000", "S4U100"), `Mic Serial Number` = c("MU1", "MU1", "MU1/2", "MU1", "MU1"),
                 `Net of Deployment` = "A", `ARU Name` = "NET-A", ParentGlobalID = c("g1", "g1", "g1", "g1", "nope"), check.names = FALSE)
nm <- data.frame(ObjectID = 1:5, GlobalID = paste0("m", 1:5), Project = c("TEST", "TEST", "TEST", "TEST", "Two"), Net = c("A", "Harp_A", "A", "C", "A"), `Net Length` = c(12, 2.6, 9, 9, 6), `Net Height` = c(7.8, 2.6, 2.6, 2.6, 2.6),
                 `Targeted Feature` = "Road", Site = c("Pond", "Pond", "Hill", "Pond", "Lake"), x = -68.6 - (1:5) / 1000, y = 45.9, check.names = FALSE)
b <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
bc <- b(ObjectID = 1:6, GlobalID = paste0("b", 1:6), Date = utc(c("2026-07-20", "2026-07-20", "2026-07-21", "2026-07-21", "2026-07-22", "2026-07-22")), Project = "TEST", Site = c("Pond", "Pond", "Pond", "Pond", "Pond", "Hil"),
        `Capture Time` = c("21.48", "0.94097222222222221", "12:30", "9:15 PM", "21:00", "21:00"), `Capture Number` = c(1, 2, 2, 1, 1, 1), `Species Code` = c("MYLU", "EPFU", "MYLX", "MYLU", "MYLU", "MYLU"),
        `Net of Capture` = c("A", "Harp", "B", "A2", "A", "A"), `Height of Bat in Net` = c(9, 1, 1, 1, 1, 1), `Total Mass` = c(30, 40, 30, 30, 30, 30), `Mass of Bag` = 20, `Bat Mass` = c(10, 21, 10, 10, 10, 10),
        Banded = c("new", "new", "new", "no_band", "no_band", "no_band"), `Band text` = c("D1", "D1", NA, "D9", NA, NA), `Transmitter Frequency` = c("150.1", NA, NA, "150.2", NA, NA),
        `Sample Taken` = c("hair,fecal", "hair", "none", "hair", "none", "none"), `Sample Code` = c("H001ABC2026JL20. G001ABC2026JL20", "H02ABC2026JL21", NA, "H003ABC2026JL21, G003ABC2026JL21", NA, NA))
tl <- b(ObjectID = 1:2, GlobalID = c("t1", "t2"), `Transmitter frequency` = c("150.100", "151.5"), Date = utc("2026-07-21"), Project = "TEST", Species = c("EPFU", "MYLU"), `What did you find?` = "Not heard", `Capture Date` = utc(c("2026-07-19", "2026-07-20")))
wr <- function(l, f) openxlsx::write.xlsx(l, file.path(d.in, f), overwrite = TRUE)
wr(list(Capture_Site = cs, additional_net_2 = an, repeat_metadata_1 = ac, Net_Metadata = nm), "x_CaptureSite.xlsx")
nm2 <- nm; nm2$GlobalID <- paste0("n", 1:5); wr(list(Net_Metadata_0 = nm2), "x_NetMetadata.xlsx")                    # the same nets exported twice
wr(list(Bat_Capture_0 = bc), "x_BatCapture.xlsx"); wr(list(My_renamed_sheet = tl), "x_TelemetryLog.xlsx")                  # found by its headers
wr(list(notes = data.frame(a = 1)), "z_Capture_notes.xlsx")

out <- capture.output(m <- batz.prep_survey123.capture(project.name = "test", dir.load = d.in, dir.save = d.out))
ck <- m$capture.check; has <- function(tab, prob, sug = "", rec = "") any(ck$tab == tab & grepl(prob, ck$problem) & grepl(sug, ck$suggestion) & grepl(rec, ck$record, fixed = TRUE))

## ---- 1. forms, workbook --------------------------------------------------------------------------------------
sh <- readxl::excel_sheets(m$file[["TEST"]])
ok(identical(sh[1:2], c("net.list", "capture.check")) && all(c("capture.site", "net.metadata", "additional.net", "net.acoustics", "bat.capture", "telemetry", "function.inputs", "log") %in% sh), "workbook tabs")
ok(grepl("^TEST_capture.metadata_[0-9]{14}\\.xlsx$", basename(m$file[["TEST"]])), "file name")
ok(nrow(m$net.metadata) == 4 && any(grepl("5 record\\(s\\) found twice", out)), "nets exported twice are kept once")
ok(nrow(m$telemetry) == 2 && any(grepl("My_renamed_sheet -> telemetry", out)), "a renamed sheet is found by its headers")
ok(any(grepl("left out: New Question", out)) && any(grepl("New Question", m$log$headers.not.used)), "unknown header: NOTE and log")
ok(any(m$log$note == "not a capture form: not read") && !"Lake" %in% m$capture.site$site, "other sheets and other projects left out")
ok(identical(m$netting_aru.names, "NET-A") && is.numeric(m$bat.capture$mass.bat), "netting_aru.names; numbers are numbers")

## ---- 2. times, nights, nets -----------------------------------------------------------------------------------
B <- m$bat.capture; at <- function(id, h) B[[h]][B$globalid == id]
ok(at("b1", "time.capture") == "21:48" && at("b2", "time.capture") == "22:35" && at("b3", "time.capture") == "00:30" && at("b4", "time.capture") == "21:15", "capture times")
ok(at("b3", "date") == "2026-07-21" && at("b3", "date.monitoringnight") == "2026-07-20" && at("b1", "date.monitoringnight") == "2026-07-20", "after midnight = the night before")
b2 <- data.frame(site = "Hill", date = "2026-07-22", time.capture = "00:10"); z <- Batz:::s123.capture.night(b2, m$capture.site, tolower)
ok(z$date.monitoringnight == "2026-07-22", "date given as the trapping night: used when the evening before was not trapped")
N <- m$net.list; nn <- function(s, d) N$net[N$site == s & N$date.monitoringnight == d]
ok(identical(nn("Pond", "2026-07-20"), c("A", "B", "Harp A")) && identical(nn("Pond", "2026-07-21"), c("A", "A2")) && identical(nn("Hill", "2026-07-22"), "A"), "net list: form nets, additional nets, harp trap by feature, net with a bat")
n1 <- N[N$site == "Pond" & N$date.monitoringnight == "2026-07-20", ]
ok(n1$hours.open[1] == 4.5 && identical(n1$captures.count, c(1L, 1L, 1L) + 0) | identical(as.numeric(n1$captures.count), c(1, 1, 1)), "hours open, bats per net")
ok(is.na(N$hours.open[N$date.monitoringnight == "2026-07-21"][1]) && N$hours.open[N$site == "Hill"] == 3.5 && n1$aru.name[1] == "NET-A" && n1$net.height[1] == 7.8, "end time 10:30 blank, 12:15 read as 00:15; ARU and metadata")
ok(identical(Batz:::s123.capture.net(c("Harp_A", "harp trap", "Net a2", "B")), c("Harp A", "Harp", "A2", "B")), "net names")
ok(identical(Batz:::s123.capture.time(c("1:13", "2147", "24:05", "12:35 PM", "x", ""))$time, c("01:13", "21:47", "00:05", "12:35", "x", "")), "time formats")

## ---- 3. the check tab --------------------------------------------------------------------------------------------
ok(has("capture.site", "10:30 is not at night", "22:30") && has("capture.site", "entered as 12:15", "00:15"), "site times")
ok(has("capture.site", "1 bat\\(s\\), 1 are") == FALSE && has("bat.capture", "used 2 times", "", "bat 2") && has("bat.capture", "no record", "", "bat 3"), "capture numbers twice / missing")
ok(has("bat.capture", "not trapped this night") && has("bat.capture", "\\$site is not on", "Hill"), "night not trapped; site misspelled")
ok(has("bat.capture", "caught at 9 m, net A is 7.8 m") && has("bat.capture", "net B is not on the site form"), "height above the net; net not up")
ok(has("bat.capture", "MYLX", "MYL|MYV|MYLU") && has("bat.capture", "mass.bat 21 is not total 40 - bag 20", "^20$"), "species code; bat mass")
ok(has("bat.capture", "band D1 put on more than one") && has("bat.capture", "no band number") && has("bat.capture", "no_band, but band D9"), "bands")
ok(has("bat.capture", "1 sample\\(s\\) taken \\(hair\\), 2 sample code") && has("bat.capture", "sample code is 2026-07-21") && has("bat.capture", "H02ABC", "H002ABC2026JL21"), "sample codes")
ok(has("net.metadata", "up on no night", "", "net C") && has("net.list", "no net metadata", "", "net A2") && has("net.metadata", "6 m on the site form, 9 m"), "nets without metadata, never up, other length")
ok(has("net.acoustics", "S4U1000 is used once", "S4U100") && has("net.acoustics", "two microphone serials", "MU1") && has("capture.site", "no ARU is listed"), "net ARUs")
ok(has("telemetry", "species EPFU, the bat is MYLU") && has("telemetry", "capture date 2026-07-19") && has("telemetry", "no bat with this transmitter", "", "151.5") && has("telemetry", "no telemetry record", "", "150.2"), "telemetry")

## ---- 4. all projects, a second run, stops -----------------------------------------------------------------------------
o2 <- capture.output(m2 <- batz.prep_survey123.capture(project.name = "", dir.load = c(d.in, d.out), dir.save = d.out, save.auto = FALSE))
ok(any(grepl("^Skipped: TEST_capture.metadata", o2)) && setequal(unique(m2$net.list$project.name), c("TEST", "Two")), "blank project.name = all; its own workbooks skipped")
ok(any(m2$capture.check$problem == "its parent record is not in the forms") || "unknown.check" %in% m2$net.acoustics$project.name || any(grepl("unknown.check", o2)), "a sheet row without its parent is reported")
ok(stops(batz.prep_survey123.capture(project.name = "nope", dir.load = d.in), "not in the forms"), "unknown project stops")
ok(stops(batz.prep_survey123.capture(dir.load = d.in, load.pattern = "*zzz*"), "match load.pattern"), "no files stops")
ok(stops(batz.prep_survey123.capture(dir.load = d.in, load.pattern = "*BatCapture*", project.name = "test"), "no Capture_Site"), "no capture site form stops")

## ---- 4b. aru.list: $site.label -----------------------------------------------------------------------------------------
ok(all(m$capture.site$site.label == m$capture.site$site) && any(grepl("no aru.list given: \\$site.label is the \\$site name", out)), "no aru.list: $site copied, NOTE")
al <- data.frame(aru.name = c("NET-A", "HILL003", "HILLTOP1", "lake"), aru_label = c("Net A", "Hill 3", "x", "Lake"), aru_site = c("Pond by the Road", "", "Hill Top", "Long Lake"), date.start = "2026-07-01", date.end = "2026-07-30")
lb <- function(a, p = "test", ...) { o <- capture.output(r <- batz.prep_survey123.capture(aru.list = a, project.name = p, dir.load = d.in, dir.save = d.out, ...)); list(r = r, o = o, l = unlist(lapply(split(r$capture.site$site.label, r$capture.site$site), unique))) }
a1 <- lb(al, "", save.auto = FALSE)
ok(identical(a1$l[c("Hill", "Lake", "Pond")], c(Hill = "Hill 3", Lake = "Long Lake", Pond = "Pond by the Road")), "by the site's own net ARU, by a part of $aru.name (blank $aru.site: $aru.label), by the whole name")
ok(identical(names(a1$r$net.list)[2:3], c("site", "site.label")) && a1$r$net.list$site.label[a1$r$net.list$site == "Pond"][1] == "Pond by the Road", "net.list has $site.label after $site")
a2 <- lb(al[1, ], save.auto = TRUE); f2 <- a2$r$file[["TEST"]]
ok(a2$l[["Hill"]] == "Hill" && any(grepl("matches site\\(s\\) Hill: \\$site copied to \\$site.label", a2$o)), "no match: $site copied, NOTE")
ok("aru.list" %in% readxl::excel_sheets(f2) && "Pond by the Road" %in% readxl::read_excel(f2, "capture.site")$site.label, "saved: $site.label and the aru.list tab")
a3 <- lb(rbind(al[1, ], transform(al[c(1, 1), ], aru_site = "Other Pond")), save.auto = FALSE)
ok(a3$l[["Pond"]] == "Other Pond" && any(grepl("hold 2 labels", a3$o)), "several labels: the most common, NOTE")
fc <- file.path(d.out, "t.arulist.csv"); write.csv(al, fc, row.names = FALSE); ok(identical(lb(fc, "", save.auto = FALSE)$l, a1$l), "aru.list as a file path")
ok(stops(lb(data.frame(x = 1)), "aru.list \\$aru.name"), "aru.list without $aru.name stops")
if (requireNamespace("officer", quietly = TRUE)) { capture.output(z <- batz.generate_appendix.capture(f2, project.name = "TEST", save.auto = FALSE))
  ok(setequal(z$sites$site.label, c("Hill", "Pond by the Road")), "the appendix prints $site.label") }

## ---- 5. the appendix reads the merged workbook like the forms -----------------------------------------------------------
if (requireNamespace("officer", quietly = TRUE)) {
  q <- function(d) { capture.output(r <- batz.generate_appendix.capture(d, project.name = "TEST", save.auto = FALSE)); r }
  a <- q(d.in); z <- q(m$file[["TEST"]])
  ok(identical(a$sites, z$sites), "appendix: same site values")
  i <- setdiff(names(a$capture.locations), "comments"); ok(isTRUE(all.equal(a$capture.locations[i], z$capture.locations[i])), "appendix: same capture locations")
  ## loaded with batz.prep_load.files() (headers with "_"), with a settings workbook loaded the same way
  L <- file.path(tempdir(), "cap_load"); unlink(L, recursive = TRUE); dir.create(L); file.copy(m$file[["TEST"]], L)
  tx <- as.data.frame(Batz:::batz.db("plotopts.batz.generate_appendix.capture")); tx$TEST <- ""; tx$TEST[tx$parameter == "appendix.title"] <- "My title <Site.label>"
  for (tab in c("pltop.generate_capture.appendix", "pltop.generate_appendix.capture")) {
    openxlsx::write.xlsx(stats::setNames(list(tx, data.frame(a = 1)), c(tab, "log")), file.path(L, "TEST_pltop.pooled.xlsx"), overwrite = TRUE)
    capture.output(batz.prep_load.files(dir.load = L, load.pattern = c("*pltop*", "*capture.metadata*"), log.file = FALSE))
    capture.output(z <- batz.generate_appendix.capture(capture.metadata, aes.plotopts = pltop, aes.style = "TEST", project.name = "TEST", save.auto = FALSE))
    ok(isTRUE(all.equal(a$capture.locations[i], z$capture.locations[i])) && "My title Pond" %in% unlist(z$sites), paste("appendix: workbook and settings loaded with batz.prep_load.files, tab", tab))
  }
}
cat("batz.prep_survey123.capture.dev.R: all tests passed\n")

## ---- KAWW 2026 -----------------------------------------------------------------------------------------------------------
# wd <- "C:/Users/josh.guilbert/OneDrive - Biodiversity Research Institute/Documents/ActiveProjects/MAMM-FE24-078 KAWW ME/4data 2026"
# m <- batz.prep_survey123.capture(project.name = "KAWW", dir.load = file.path(wd, "1Raw"), dir.save = file.path(wd, "2Summary"))
