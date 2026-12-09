# =============================================================================
# batz.generate_vetting.summary.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate_vetting.summary() (Batz package).
# Section 1: made-up merged table, run the whole script. Section 2
# (commented): real files.
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
dir.t <- file.path(tempdir(), "vetting_summary"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)

## ---- 1. made-up merged table: one ARU (A1) moved between two locations ----------
vm <- data.frame(aru.name  = c("A1", "A1", "A1", "A1", "B2", "B2"),
                 aru.label = c("Pond", "Pond", "Road", "Road", "Field", NA),
                 manid     = c("epfu", "", "lano", "NoID", "mylu", "epfu"),
                 autoid.kp = c("epfu", "laci", "lano", "NOISE", "mylu", "epfu"),
                 autoid.sb = c("epfu", "laci", "", "epfu", "myle", ""),
                 manid.kp  = "", manid.sb = "", stringsAsFactors = FALSE)
f.in <- file.path(dir.t, "x_vetted.merged.csv"); write.csv(vm, f.in)        # with a row-number column

## by $aru.name (default): the same summary as batz.merge_vetted.acoustics()
s1 <- batz.generate_vetting.summary(vm, save.auto = FALSE)
print(s1)
ok(identical(names(s1), c("aru.name", "species", "autoid.kp_count", "manid_count", "autoid.sb_count")), "columns, in order")
ok(nrow(s1) == 6, "one row per $aru.name and $species (A1: epfu, laci, lano; B2: epfu, myle, mylu)")
ok(with(s1[s1$aru.name == "A1" & s1$species == "epfu", ], autoid.kp_count == 1 && manid_count == 1 && autoid.sb_count == 2),
   "A1 epfu: 1 k-Pro, 1 manual, 2 SonoBat")
ok(!any(tolower(s1$species) %in% c("noise", "noid", "")), "blanks, NOISE and NoID are not species")

## by $aru.label: a moved ARU is split by location; a blank label is counted under NA (NOTE)
out <- capture.output(s2 <- batz.generate_vetting.summary(vm, aru.name = "aru.label", save.auto = FALSE))
print(s2)
ok(names(s2)[1] == "aru.label" && all(c("Pond", "Road", "Field") %in% s2$aru.label), "ARU column $aru.label")
ok(any(is.na(s2$aru.label)) && any(grepl("1 record\\(s\\) with a blank \\$aru.label", out)), "blank $aru.label: NA row and NOTE")
ok(sum(s2$manid_count) == sum(s1$manid_count), "same totals by label as by name")

## from the CSV path, saved with the project name; object also made in the calling environment
s3 <- batz.generate_vetting.summary(f.in, aru.name = "aru.label", dir.save = file.path(dir.t, "out"), project.name = "Test Proj")
f <- list.files(file.path(dir.t, "out"))
ok(length(f) == 1 && grepl("^Test-Proj_vetted\\.merged_summary\\.updated_[0-9]{14}\\.xlsx$", f), "saved as <project.name>_vetted.merged_summary.updated_<stamp>.xlsx")
ok(identical(readxl::excel_sheets(file.path(dir.t, "out", f)), c("vetted.merged_summary.updated", "function.setting")),
   "tabs: vetted.merged_summary.updated, function.setting")
## data as an .xlsx path (a Batz output: data tab first, then function.setting)
f.x <- file.path(dir.t, "x_vetted.merged.xlsx")
openxlsx::write.xlsx(list(vetted.merged = vm, function.setting = data.frame(setting = "function", value.entered = "", value.used = "x")), f.x)
s4 <- batz.generate_vetting.summary(f.x, aru.name = "aru.label", save.auto = FALSE)
ok(isTRUE(all.equal(s4, s2, check.attributes = FALSE)), ".xlsx path read from its data tab = the data frame")
ok(identical(s3, vetted.merged_summary.updated), "vetted.merged_summary.updated in the calling environment")
ok(identical(s3, s2), "CSV with a row-number column = the data frame")

## no $manid.kp / $manid.sb in the data: only $manid_count
s4 <- batz.generate_vetting.summary(vm[, c("aru.name", "manid", "autoid.kp", "autoid.sb")], save.auto = FALSE)
ok(identical(names(s4), c("aru.name", "species", "manid_count")), "no $manid.kp / $manid.sb: only $manid_count")

## snake_case input -> snake_case output
vs <- vm; names(vs) <- gsub(".", "_", names(vs), fixed = TRUE)
s5 <- batz.generate_vetting.summary(vs, aru.name = "aru.label", save.auto = FALSE)
ok(identical(names(s5)[c(1, 3)], c("aru_label", "autoid_kp_count")), "snake_case headers kept")

## missing ARU column stops
e <- try(batz.generate_vetting.summary(vm[, -2], aru.name = "aru.label", save.auto = FALSE), silent = TRUE)
ok(inherits(e, "try-error") && grepl("no \\$aru.label column", e), "no $aru.label column: stops")

## ---- 2. real files -------------------------------------------------------------------
# vm <- batz.datawrangler_rename_arulist(vetted.merged, aru.list = "C:/.../project_arulist.csv")
# batz.generate_vetting.summary(vm, aru.name = "aru.label", dir.save = "C:/.../out", project.name = "<project>")
# head(vetted.merged_summary.updated)

cat("\nALL TESTS PASSED\n")
