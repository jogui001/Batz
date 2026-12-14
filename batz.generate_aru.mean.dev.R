# =============================================================================
# batz.generate_aru.mean.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate_aru.mean(): passes per night for each
# species across a set of ARUs, with the ARUs deployed / active / detected
# each night, so nights when an ARU failed (no records) are left out of the
# mean. Section 1 uses made-up data with known answers; section 2 runs on a
# real merged acoustics file (edit the paths).
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
out.dir <- file.path(tempdir(), "aru.mean_test"); dir.create(out.dir, showWarnings = FALSE)

## ---- 1. made-up data --------------------------------------------------------------
## 3 ARUs (A, B, C), nights 6/1 - 6/5.
##   A: every night, 2 epfu + 1 labo a night
##   B: every night except 6/3 (failed), 4 epfu a night; one blank species record on 6/1
##   C: only 6/4 - 6/5 in the data, 1 labo a night
mk <- function(aru, night, spp, n, hhmmss = "213000") {
  d <- format(as.Date(night) + 0, "%Y%m%d")
  data.frame(filename = sprintf("%s_%s_%s_%03d.wav", aru, d, hhmmss, seq_len(n)), aru.label = aru, aru.name = paste0("S", aru),
             date.monitoringnight = format(as.Date(night), "%m/%d/%Y"), manid.sb = "", manid.kp = spp, stringsAsFactors = FALSE)
}
nights <- format(as.Date("2026-06-01") + 0:4)
fake <- do.call(rbind, c(
  lapply(nights, function(n) rbind(mk("A", n, "epfu", 2), mk("A", n, "labo", 1, "030000"))),
  lapply(nights[-3], function(n) mk("B", n, "epfu", 4)),
  list(mk("B", nights[1], "", 1, "220000")),
  lapply(nights[4:5], function(n) mk("C", n, "labo", 1))))

## all ARUs, deployment from the data
r <- batz.generate_aru.mean(fake, project.name = "test", set.name = "All", dir.save = out.dir)
m <- r$aru.means
ok(identical(names(m), c("project.name", "set.name", "date.monitoringnight", "spp.id", "species.count", "aru.set",
                         "aru.deployed", "aru.active", "aru.detected", "date.time_min", "date.time_max", "species.mean",
                         "aru.name", "date", "observation.count", "detectors")),
   "columns in the order asked for (+ species.mean), then the plot headers aru.name, date, observation.count, detectors")
ok(nrow(m) == 5 * 3, "one row per night and species (5 nights x (All Detections + 2 species))")
ad <- m[m$spp.id == "All Detections", ]; sp <- m[m$spp.id != "All Detections", ]
ok(all(ad$species.count == tapply(sp$species.count, sp$date.monitoringnight, sum)[format(ad$date.monitoringnight)]),
   "All Detections = all species that night")
ok(identical(m$aru.name, m$set.name) && identical(m$observation.count, m$species.mean) && identical(m$date, m$date.monitoringnight) &&
   all(m$detectors == lengths(strsplit(m$aru.active, "; ", fixed = TRUE))), "plot headers copy set.name / date / species.mean; detectors = active ARUs")
ok(grepl("^vet.type: \\$manid.kp used \\(\\$manid.sb blank on every row\\)", r$log$message[2]), "vet.type: all-blank $manid.sb skipped, $manid.kp used")
m <- m[m$spp.id != "All Detections", ]
x <- m[m$date.monitoringnight == as.Date("2026-06-03") & m$spp.id == "epfu", ]
ok(x$aru.deployed == "A; B" && x$aru.active == "A" && x$species.count == 2 && x$species.mean == 2,
   "6/3: B deployed but failed - not active, mean over A only (2)")
x <- m[m$date.monitoringnight == as.Date("2026-06-01") & m$spp.id == "epfu", ]
ok(x$species.count == 6 && x$species.mean == 3 && x$aru.detected == "A; B", "6/1 epfu: 6 passes / 2 active = 3")
ok(!any(m$spp.id == ""), "a blank species is not a species")
x <- m[m$date.monitoringnight == as.Date("2026-06-02") & m$spp.id == "labo", ]
ok(x$aru.deployed == "A; B" && x$species.count == 1 && x$date.time_min == "2026-06-02 03:00:00",
   "C not deployed before its first record; date-time taken from the file name")
ok(any(grepl("ARU B: deployed 5 night\\(s\\), recorded nothing on 1: 2026-06-03", r$log$message)), "log: B failed on 6/3")
ok(file.exists(r$file) && identical(readxl::excel_sheets(r$file), c("data", "function.inputs", "log")),
   "Excel file with tabs data (aru.means), function.inputs, log")

## vet.type by order, never mixed: $manid.sb filled on some rows only is still the one used
fake2 <- fake; fake2$manid.sb[fake2$aru.label == "A"] <- fake2$manid.kp[fake2$aru.label == "A"]
r2 <- batz.generate_aru.mean(fake2, save.auto = FALSE)
ok(grepl("^vet.type: \\$manid.sb used\\.$", r2$log$message[2]), "vet.type: $manid.sb first in the order - used although part blank")
x <- r2$aru.means[r2$aru.means$date.monitoringnight == as.Date("2026-06-01") & r2$aru.means$spp.id == "epfu", ]
ok(x$species.count == 2 && x$aru.active == "A; B" && x$species.mean == 1, "6/1 epfu from $manid.sb only: 2 passes / 2 active (B blank in $manid.sb, not taken from $manid.kp)")
ok(all(with(r$aru.means[!is.na(r$aru.means$species.mean), ],
            abs(species.mean - species.count / vapply(strsplit(aru.active, "; "), function(v) length(unique(v)), 1)) < 1e-12)),
   "species.mean = species.count / length(unique(aru.active))")

## aru.set as a vector, with an ARU that is not in the data
r <- batz.generate_aru.mean(fake, aru.set = c("A", "C", "Z"), set.name = "AC", save.auto = FALSE)
ok(all(r$aru.means$aru.set == "A; C; Z") && all(r$aru.means$set.name == "AC"), "vector aru.set: one set, all ARUs listed")
ok(any(grepl("ARU\\(s\\) not found in \\$aru.label of data: Z", r$log$message)), "log: Z not in the data")

## aru.set given with $aru.name values: hint to use aru.id = "aru.name"
e <- try(batz.generate_aru.mean(fake, aru.set = "SA;SB", save.auto = FALSE), silent = TRUE)
ok(inherits(e, "try-error") && grepl("use aru.id = \"aru.name\"", e), "names from another column: stops, with the hint")
r <- batz.generate_aru.mean(fake, aru.id = "aru.name", aru.set = "SA;SB", save.auto = FALSE)
ok(all(r$aru.means$aru.set == "SA; SB"), "aru.id = \"aru.name\" used")

## aru.set as a data frame (one column per set, set name in the first row)
sets <- data.frame("North" = c("A", "B"), "South" = c("C", ""), check.names = FALSE)
r <- batz.generate_aru.mean(fake, aru.set = sets, set.name = "ignored", save.auto = FALSE)
ok(identical(unique(r$aru.means$set.name), c("North", "South")), "data frame aru.set: one set per column, named by the first row")
sets2 <- data.frame(V1 = c("North", "A", "B"), V2 = c("South", "C", ""))       # read without headers
r2 <- batz.generate_aru.mean(fake, aru.set = sets2, save.auto = FALSE)
ok(identical(r2$aru.means, r$aru.means), "data frame read without headers: same sets")

## aru.set = "All ARUs" / "all": every ARU; nothing of the set in data: stops (no empty workbook)
r3 <- batz.generate_aru.mean(fake, aru.set = "All ARUs", save.auto = FALSE)
r4 <- batz.generate_aru.mean(fake, aru.set = "", set.name = "All ARUs", save.auto = FALSE)
ok(identical(r3$aru.means[-2], r4$aru.means[-2]) && all(r3$aru.means$set.name == "All ARUs"), "aru.set = \"All ARUs\": every ARU, set named All ARUs")
ok(all(batz.generate_aru.mean(fake, aru.set = "all", set.name = "Everything", save.auto = FALSE)$aru.means$set.name == "Everything"), "aru.set = \"all\" with set.name: named set.name")
e <- try(batz.generate_aru.mean(fake, aru.set = "Times Square", save.auto = FALSE), silent = TRUE)
ok(inherits(e, "try-error") && grepl("none of the ARUs in aru.set \\(Times Square\\)", e), "no ARU of the set in data: stops with a clear error")

## aru.list: A listed to 6/4 (its 6/5 records are outside), B listed to 6/6 (failed 6/3, no data 6/6), C not listed
al <- data.frame(aru.label = c("A", "B"), date.start = c("6/1/2026", "6/1/2026"), date.end = c("6/4/2026", "6/6/2026"))
r <- batz.generate_aru.mean(fake, aru.list = al, save.auto = FALSE)
m <- r$aru.means
x <- m[m$date.monitoringnight == as.Date("2026-06-05") & m$spp.id == "epfu", ]
ok(x$aru.deployed == "B; C" && x$aru.active == "B; C" && x$species.count == 4 && x$species.mean == 2,
   "6/5: A not deployed (aru.list ends 6/4) - its 6/5 records not counted; 4 epfu / 2 active")
x <- m[m$date.monitoringnight == as.Date("2026-06-06") & m$spp.id == "epfu", ]
ok(x$aru.deployed == "B" && x$aru.active == "" && is.na(x$species.count) && is.na(x$species.mean),
   "6/6: only B deployed and it recorded nothing - count and mean NA")
ok(any(grepl("ARU A was found active between 2026-06-01 and 2026-06-05 but the aru.list only had it active between 2026-06-01 and 2026-06-04",
             r$log$message)), "log: A active outside its aru.list dates")
ok(any(grepl("ARU\\(s\\) C were not listed on the aru.list but ARU\\(s\\) A; B were", r$log$message)), "log: C not on the aru.list")
d.al <- file.path(tempdir(), "aru.mean_arulist"); unlink(d.al, recursive = TRUE); dir.create(d.al)
r.al <- suppressWarnings(batz.generate_aru.mean(fake, aru.list = al, dir.save = d.al))
ok(identical(readxl::excel_sheets(r.al$file), c("data", "function.inputs", "log", "aru.list")) &&
     nrow(readxl::read_excel(r.al$file, "aru.list")) == nrow(al), "aru.list given: tabs data, function.inputs, log, aru.list (a copy of aru.list)")
lg <- as.data.frame(readxl::read_excel(r.al$file, "log"))
ok(any(lg$source == "function log" & grepl("were not listed on the aru.list", lg$message)), "log tab: the function's own log rows")

## beep.finished is the last input
ok(identical(tail(names(formals(batz.generate_aru.mean)), 1), "beep.finished"), "ends with beep.finished")

## ---- 2. real data (edit the paths) ---------------------------------------------------
if (FALSE) {
  merged <- read.csv("Norcross_aru.merged.acoustics__20261125155329.csv", check.names = FALSE)
  sets <- readxl::read_excel("subset.xlsx")                     # first row = set names
  res <- batz.generate_aru.mean(merged, aru.set = sets, project.name = "Norcross")
  res$log
  head(aru.means)
}
