# =============================================================================
# batz.util_function.setting.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for the standard tabs of every Excel file a Batz function
# saves (2026-12-14): data (the main table), function.inputs (one row per
# input: input / value.entered / value.used), log (everything printed, plus
# the function's own log) and aru.list (a copy of aru.list, for functions with
# that input) - util_saver()$xlsx() / $std(), util_function_setting(),
# util_log_table(), util_save_xlsx() - and for reading those Excel
# outputs back in place of the old CSVs (special.read.csv() on an .xlsx path,
# *arulist.xlsx in load.pattern, Excel lock files skipped). Made-up data only.
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
dir.t <- file.path(tempdir(), "function.setting_test"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)
new.dir <- function(x) { d <- file.path(dir.t, x); dir.create(d, showWarnings = FALSE); d }

## ---- 1. util_function_setting(): entered vs used, ..., secrets ------------------
f.test <- function(data, n = 3, api.key = "", dir.save = getwd(), save.auto = TRUE, ...) {
  sv <- Batz:::util_saver(save.auto, "f.test")
  n <- n * 2                                                # the value used changes
  sv$setting(c(extra.row = "x"))
}
my.df <- data.frame(a = 1:4, b = letters[1:4])
st <- f.test(my.df, api.key = "SECRET123", colour = "red")
print(st)
ok(identical(names(st), c("input", "value.entered", "value.used")), "columns: input, value.entered, value.used")
ok(identical(st$input[1:3], c("function", "date.run", "Batz.version")) && st$value.used[1] == "f.test", "first rows: function, date.run, Batz.version")
ok(st$value.entered[st$input == "data"] == "my.df" && st$value.used[st$input == "data"] == "data frame, 4 row(s) x 2 column(s)",
   "data: object name entered, size used")
ok(st$value.entered[st$input == "n"] == "" && st$value.used[st$input == "n"] == "6", "n: blank when not entered; value used = 6")
ok(st$value.entered[st$input == "api.key"] == "(not written)" && st$value.used[st$input == "api.key"] == "(not written)" &&
     !any(grepl("SECRET123", unlist(st))), "api.key never written")
ok(st$value.entered[st$input == "colour"] == "\"red\"", "... arguments listed by name")
ok(utils::tail(st$input, 1) == "extra.row" && utils::tail(st$value.used, 1) == "x", "extra rows added at the end")

## ---- 2. util_save_xlsx() and special.read.csv() on an .xlsx ---------------------
d <- data.frame(id = c("a", ""), n = c(1.5, NA), night = as.Date(c("2026-06-01", "2026-06-02")),
                dt = as.POSIXct(c("2026-06-01 21:30:00", "2026-06-02 22:00:00"), tz = "UTC"), stringsAsFactors = FALSE)
fx <- file.path(dir.t, "x.xlsx")
Batz:::util_save_xlsx(list(mydata = d, function.setting = st, log = data.frame(note = "n")), fx)
ok(identical(readxl::excel_sheets(fx), c("mydata", "function.setting", "log")), "util_save_xlsx: one tab per data frame, in order")
r <- Batz:::special.read.csv(fx, stringsAsFactors = FALSE, check.names = FALSE)
str(r)
ok(identical(r$id, c("a", "")) && is.numeric(r$n) && is.na(r$n[2]), "read back like read.csv: text blank = \"\", number blank = NA")
ok(identical(r$night, c("2026-06-01", "2026-06-02")) && identical(r$dt, c("2026-06-01 21:30:00", "2026-06-02 22:00:00")),
   "dates and date-times written as text, read back as text (like a CSV)")
r2 <- Batz:::special.read.csv(fx, colClasses = "character")
ok(all(vapply(r2, is.character, TRUE)) && r2$n[2] == "", "colClasses = \"character\": all text")
## a workbook whose data tab is not first: function.inputs / function.setting / log / settings skipped; a "data" tab first choice
fx2 <- file.path(dir.t, "y.xlsx")
openxlsx::write.xlsx(list(function.setting = st, log = data.frame(z = 1), mydata = d[1:2]), fx2)
ok(identical(names(Batz:::special.read.csv(fx2)), c("id", "n")), "first tab that is not function.setting / log / settings is read")
fx3 <- file.path(dir.t, "z.xlsx")
openxlsx::write.xlsx(list(function.inputs = st, other = data.frame(q = 1), data = d[1:2], log = data.frame(z = 1)), fx3)
ok(identical(names(Batz:::special.read.csv(fx3)), c("id", "n")), "the \"data\" tab is read when there is one")

## ---- 3. save.auto modes with a workbook -------------------------------------------
v <- data.frame(`Site` = c("BRI1", "BRI1", "BRI2"), `Manual ID` = c("EPFU", "LABO", "EPFU"),
                `DATE-12` = c("2026-06-01", "2026-06-01", "2026-06-02"), check.names = FALSE)
dv <- new.dir("vetted")
x <- batz.datawrangler_format.vetted(v, dir.save = dv, project.name = "acme")
fv <- list.files(dv, full.names = TRUE)
ok(length(fv) == 1 && grepl("^acme_vetted\\.format_20260601to20260602_[0-9]{14}\\.xlsx$", basename(fv)), "format.vetted: saved as .xlsx")
ok(identical(readxl::excel_sheets(fv), c("data", "function.inputs", "log")), "format.vetted tabs: data, function.inputs, log")
fs <- as.data.frame(readxl::read_excel(fv, "function.inputs"))
ok(fs$value.entered[fs$input == "data"] == "v" && fs$value.used[fs$input == "project.name"] == "acme",
   "format.vetted function.inputs: data = v, project.name = acme")
lg <- as.data.frame(readxl::read_excel(fv, "log"))
print(head(lg))
ok(all(c("source", "type", "message") %in% names(lg)) && any(lg$source == "console") && any(lg$source == "function log"),
   "log: console lines (source / type / message), then the function's own log rows")
dg <- new.dir("gen")
x <- batz.datawrangler_format.vetted(v, dir.save = dg, project.name = "acme", save.auto = "generate")
ok(exists("acme_vetted.format_20260601to20260602", globalenv()) &&
     identical(names(acme_vetted.format_20260601to20260602), c("data", "function.inputs", "log")) && !length(list.files(dg)),
   "save.auto = \"generate\": the workbook as a list of its tabs, nothing saved")
x <- batz.datawrangler_format.vetted(v, dir.save = dg, save.auto = FALSE)
ok(!length(list.files(dg)), "save.auto = FALSE: nothing saved")

## ---- 4. an *arulist.xlsx is found and read by the arulist readers ----------------
da <- new.dir("arulist")
al <- data.frame(aru.name = c("BRI1", "BRI2"), longitude = c(-71.73, -71.72), latitude = c(43.59, 43.60),
                 date.start = "6/26/2026", date.end = "6/28/2026", time.zone = "America/New_York",
                 sunregion = c("BRI1", "BRI2"), sunregion.longitude = c(-71.73, -71.72), sunregion.latitude = c(43.59, 43.60))
Batz:::util_save_xlsx(list(arulist = al, function.setting = st), file.path(da, "acme_20261209120000.arulist.xlsx"))
file.copy(file.path(da, "acme_20261209120000.arulist.xlsx"), file.path(da, "~$acme_20261209120000.arulist.xlsx"))   # an open-workbook lock file
fl <- Batz:::util_files.list(da, pattern = utils::glob2rx("*arulist.xlsx"))
ok(length(fl) == 1 && !startsWith(basename(fl), "~$"), "util_files.list: Excel lock file (~$...) skipped")
su <- batz.generate_suntimes.arulist(dir.load = da, dir.save = da, project.name = "acme")$aru.suntimes
ok(nrow(su) == 6 && setequal(su$aru.name, c("BRI1", "BRI2")), "suntimes.arulist reads *arulist.xlsx (default load.pattern)")
fsu <- list.files(da, "_suntimes_.*\\.xlsx$", full.names = TRUE)
ok(length(fsu) == 1 && identical(readxl::excel_sheets(fsu), c("data", "function.inputs", "log")), "suntimes saved as .xlsx: data, function.inputs, log")
ur <- batz.generate_unique.sunregion(file.path(da, "acme_20261209120000.arulist.xlsx"), dir.save = NULL)
ok(nrow(ur) == 2, "unique.sunregion reads an .arulist.xlsx path")

## ---- 5. log tab: NOTE / WARNING / message / R warning lines, in order -------------
f.log <- function(dir.save, save.auto = TRUE, beep.finished = "FALSE") Batz:::util_beep_run(beep.finished, {
  sv <- Batz:::util_saver(save.auto, "f.log")
  cat("Reading files\n"); cat("NOTE: f.log - 1 row dropped\n"); message("a message"); warning("an R warning")
  cat("WARNING: f.log - check the input\n")
  sv$xlsx(list(result = data.frame(x = 1), log = data.frame(file = "a.csv", status = "read")), file.path(dir.save, "flog.xlsx"))
})
dl <- new.dir("log")
suppressWarnings(f.log(dl))
lg <- as.data.frame(readxl::read_excel(file.path(dl, "flog.xlsx"), "log"))
print(lg)
ok(identical(readxl::excel_sheets(file.path(dl, "flog.xlsx")), c("data", "function.inputs", "log")), "tabs: data (first tab renamed), function.inputs, log")
ok(identical(lg$type[lg$source == "console"], c("info", "NOTE", "message", "WARNING", "WARNING")) &&
     identical(lg$message[lg$source == "console"][3:4], c("a message", "an R warning")),
   "log: printed lines, messages and R warnings in the order they happened, typed NOTE / WARNING / message / info")
ok(identical(lg$file[lg$source == "function log"], "a.csv"), "log: the function's own log rows follow, with their own columns")

## ---- 6. aru.list tab: a copy of aru.list for functions with that input -------------------
dvm <- new.dir("vm"); dvo <- new.dir("vm_out")
write.csv(data.frame(Filename = "ARU1_20260601_210000_000.wav", MonitoringNight = "6/1/2026", `Species Manual ID` = "Epfu",
                     SppAccp = "Epfu", Lat = "44.0 -68.0", check.names = FALSE), file.path(dvm, "a_vetted.csv"), row.names = FALSE)
al2 <- data.frame(aru.name = "ARU1", aru.label = "North Pond", date.start = "", date.end = "")
r6 <- batz.merge_vetted.acoustics(aru.list = al2, dir.load = dvm, dir.save = dvo, vetting.summary = FALSE)
f6 <- list.files(dvo, "vetted\\.merged_[0-9]+\\.xlsx$", full.names = TRUE)
ok(identical(readxl::excel_sheets(f6), c("data", "function.inputs", "log", "aru.list")), "merge_vetted with aru.list: data, function.inputs, log, aru.list")
ok(identical(as.data.frame(readxl::read_excel(f6, "aru.list"))$aru.label, "North Pond"), "aru.list tab: a copy of aru.list")
r7 <- batz.merge_vetted.acoustics(dir.load = dvm, dir.save = new.dir("vm_out2"), vetting.summary = FALSE)
ok(!"aru.list" %in% readxl::excel_sheets(list.files(file.path(dir.t, "vm_out2"), full.names = TRUE)), "no aru.list given: no aru.list tab")
## the saved workbook reads back as data for the next function (its data tab)
rd <- Batz:::special.read.csv(f6, stringsAsFactors = FALSE)
ok("aru.label" %in% names(rd) && nrow(rd) == 1, "special.read.csv reads the data tab of a saved workbook")

cat("\nALL TESTS PASSED\n")
