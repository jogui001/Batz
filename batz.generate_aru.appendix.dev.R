# =============================================================================
# batz.generate_aru.appendix.dev.R  -  dev/test script
# Keep this file OUTSIDE the package's R/ folder.
#
# Builds the ARU site appendices from the Survey123 deployment / quadrant /
# servicing export and checks the input-handling rules, the layout argument
# and the aes.plotopts settings tables (pltop.generate_aru.appendix,
# pltop.bullseye_clutter.mic, pltop.heatmap_aru.time) with aes.style.
# Needs: officer, xml2, readxl (install.packages("officer") - readxl comes
# with the tidyverse); magick for HEIC photos; ggplot2 etc. for the plots.
# PDF needs the doconv package (Word) or LibreOffice.
# =============================================================================

## ---- paths: edit these ------------------------------------------------------
dir.repo  <- "C:/Users/josh.guilbert/OneDrive - Biodiversity Research Institute/Documents/GitHub/Batz"
file.data <- "FY26_SevenIslands_NABat_Aru_DeploymentService.xlsx"  # Survey123 export
file.inventory <- "survey123 equipment database.xlsx"              # equipment list
dir.photos <- "C:/Users/josh.guilbert/OneDrive - Biodiversity Research Institute/Documents/ActiveProjects/MAMM-Batz Package/3 All test data/NABAT Test Data/ARU Photos"
file.sm4  <- "mergedsm4.csv"                                       # merged SM4 log
dir.out   <- file.path(tempdir(), "aru.appendix.test")

## ---- load the functions from the repo (no install needed) ------------------
## (all of R/ - the plots use batz.plot.bullseye_clutter.mic(), batz.plot.heatmap_aru.time()
##  and batz.generate_suntimes.arulist())
for (f in list.files(file.path(dir.repo, "R"), pattern = "\\.R$", full.names = TRUE)) source(f)
template <- file.path(dir.repo, "inst", "templates", "batz.aru.appendix.terrestrial.template.docx")
## aes.plotopts = NULL: the built-in tables (Batz_reference_db tabs pltop.generate_aru.appendix, pltop.bullseye_clutter.mic,
## pltop.heatmap_aru.time, in R/sysdata.rda) -
## reinstall Batz after batz.util_refdb.sync() so the installed package carries it
pl <- NULL
## the settings that are not arguments (service.events, sm4.data, table.* text) are set in the
## pltop.generate_aru.appendix table: pl.set() returns the built-in table with some override.values set,
## e.g. pl.set(service.events = "note"); one table as aes.plotopts: the two plots use their built-in tables
## the built-in table, written by batz.generate_plotopts() (project.name = "": the column stays override.value)
f.pltop <- file.path(dir.out, batz.generate_plotopts(functions = "generate_aru.appendix", project.name = "",
                                                     file.format = "csv", dir.save = dir.out))
pl.set <- function(...) {
  p <- utils::read.csv(f.pltop, check.names = FALSE, colClasses = "character", na.strings = character(0)); v <- list(...)
  for (k in names(v)) { stopifnot(k %in% p$parameter); p$override.value[p$parameter == k] <- as.character(v[[k]]) }
  p
}
pl.sm4 <- pl.set(sm4.data = normalizePath(file.sm4))     # the appendix table with the merged SM4 log

W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
docx.of <- function(r, pattern = "") grep(paste0(pattern, ".*\\.docx$"), r$files, value = TRUE)[1]
doc.text <- function(f) paste(officer::docx_summary(officer::read_docx(f))$text, collapse = " | ")
fig.numbers <- function(f) {                        # SEQ Figure field results in a .docx
  x <- xml2::read_xml(unz(f, "word/document.xml"))
  it <- xml2::xml_find_all(x, "//w:instrText[contains(., 'SEQ Figure')]", ns = W)
  vapply(it, function(i) xml2::xml_text(xml2::xml_find_first(xml2::xml_parent(i), "following::w:r[w:t][1]/w:t", ns = W)), "")
}

## ---- TEST 1: full run, Word + PDF, collated + separate ----------------------
r <- batz.generate_aru.appendix(
  data = file.data,
  client = "Wildlife Management Institute", client.contact = "Meghan Gilbart",
  project.name = "NA Bat", project.label = "Maine NABAT",
  project.code = "MAMM-NG26-007", project.manager = "Joshua Guilbert", aes.plotopts = pl,
  word = TRUE, pdf = TRUE, collate = TRUE, separate = TRUE,
  dir.save = dir.out, template = template)
stopifnot(nrow(r$sites) == 19)                       # 19 deployed sites
se1 <- r$sites[r$sites$aru.name == "5175-SE1", ]
stopifnot(se1$state == "Maine", se1$site.type == "Inland",
          se1$aru.make.model.serial == "Wildlife Acoustics, SM4BatFS, S4U28628",
          se1$recovery.notes == "5.1V, 11 GB Card A")
print(t(se1))

## ---- TEST 1b: show.time = TRUE adds the time to every date --------------
r1b <- batz.generate_aru.appendix(
  data = file.data, project.name = "NA Bat", aes.plotopts = pl.set(show.time = "TRUE"),   # show.time in pltop.generate_aru.appendix
  collate = TRUE, separate = FALSE, dir.save = file.path(dir.out, "with.time"), template = template)
stopifnot(r1b$sites$date.deployment[r1b$sites$aru.name == "5175-SE1"] == "7/19/2026 18:51",
          r$sites$date.deployment[r$sites$aru.name == "5175-SE1"] == "7/19/2026")

## ---- TEST 1c: replaced equipment + equipment.inventory --------------------
## (test data has no replacements, so one is added to 5175-SE1's 7/31 visit;
##  the inventory is made up from the deployment serials)
sh <- readxl::excel_sheets(file.data)
d <- lapply(sh, function(s) as.data.frame(readxl::read_excel(file.data, s, .name_repair = "minimal"), check.names = FALSE))
names(d) <- sh
i <- which(d$survice[["Site Name"]] == "5175-SE1" & d$survice[["Reason for site visit"]] == "sitevisit_maintenance")
d$survice[["New ARU serial number"]][i] <- "S4U99999"
dep <- d$deploy
inv <- data.frame(`Serial Number` = c(dep[["Serial Number of Detector"]], dep[["Serial Number of Microphone"]], "S4U99999"),
                  Make = "Wildlife Acoustics",
                  Model = c(rep("SM4BAT-FS", nrow(dep)), rep("SMM-U2", nrow(dep)), "SM4BAT-FS"),
                  `Equipment Type` = c(rep("ARU", nrow(dep)), rep("Microphone", nrow(dep)), "ARU"), check.names = FALSE)
r1c <- batz.generate_aru.appendix(d, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  dir.save = file.path(dir.out, "inventory"), template = template,
                                  equipment.inventory = inv)
print(r1c$serial.check)
stopifnot(any(grepl("S4U28628", r1c$serial.check$serial)),                 # retrieval form still has the old ARU
          r1c$sites$microphone.make.model.serial[r1c$sites$aru.name == "5175-SE1"] ==
            "Wildlife Acoustics, SMM-U2, MU236535")                         # make/model filled from inventory

## ---- TEST 1d: the real equipment database ---------------------------------
r1d <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  dir.save = file.path(dir.out, "inventory.real"), template = template,
                                  equipment.inventory = file.inventory)     # path or data frame
print(r1d$serial.check)    # 55-SW1: deployment mic MU236246 is not in the database (MU236346 is)
stopifnot(any(r1d$serial.check$serial == "MU236246" & grepl("not in", r1d$serial.check$issue)),
          !any(r1d$serial.check$form == "equipment.inventory"))   # no serial under two equipment types
se1d <- r1d$sites[r1d$sites$aru.name == "5175-SE1", ]
stopifnot(se1d$power.make.model.serial == "Internal power, 4 x D Batteries",   # no power info -> default
          se1d$recovery.microphone.height == se1d$microphone.height)          # recovery repeats deployment

## ---- TEST 1e: equipment not "Working" in the database is reported ----------
d2 <- d; d2$deploy[["Serial Number of Detector"]][1] <- "S4U23362"            # Retired in the database
r1e <- batz.generate_aru.appendix(d2, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  dir.save = file.path(dir.out, "inventory.status"), template = template,
                                  equipment.inventory = file.inventory)
stopifnot(any(grepl("status: Retired", r1e$serial.check$issue)))

## ---- TEST 1f: habitat table, photos, bullseye plot and SM4 heatmap ---------
## HEIC photos need install.packages("magick")
r1f <- batz.generate_aru.appendix(file.data, client = "Wildlife Management Institute",
                                  client.contact = "Meghan Gilbart", project.name = "NA Bat",
                                  project.label = "Maine NABAT", project.code = "MAMM-NG26-007",
                                  project.manager = "Joshua Guilbert", pdf = TRUE, aes.plotopts = pl.sm4,
                                  collate = TRUE, separate = FALSE,
                                  dir.save = file.path(dir.out, "new.model"), template = template,
                                  equipment.inventory = file.inventory,
                                  photo.dir = dir.photos)   # plot settings: one table in aes.plotopts = built-in plot tables
## species: each once, most often recorded first
se1f <- r1f$sites[r1f$sites$aru.name == "5175-SE1", ]
hab.se1 <- r1f$habitat[r1f$habitat$aru.name == "5175-SE1", ]
print(t(hab.se1))
sp <- strsplit(hab.se1$tree.species.all[1], ", ")[[1]]
stopifnot(!any(duplicated(tolower(sp))))
## dominant, then all species, then quadrant species by frequency; "Balsalm
## Fir" (form, once) is shown as "Balsam Fir" (quadrants, twice). The water and
## clutter distances are in the Habitat Assessment table ($habitat).
h3 <- r1f$habitat[r1f$habitat$aru.name == "105059-SE3", ][1, ]
stopifnot(h3$tree.species.all == "Balsam Fir, White Pine, Spruce, Birch",
          h3$water.resources_distance == "1 m",
          r1f$sites$microphone.height[r1f$sites$aru.name == "105059-SE3"] == "4 m",
          r1f$sites$date.recovery_planned[r1f$sites$aru.name == "105059-NW3"] == "8/5/2026",   # 7/8 + 28 days
          r1f$sites$survey.schedule[r1f$sites$aru.name == "105059-SE3"] ==
            "Continuous -30min Dusk to +30min Dawn")
## photos: 5175-SE1 has all six views; 107802-NW1 matched by its folder name;
## 55-NW1 uses the Original (not "New") photos
stopifnot(se1f$photo.north == "", r1f$sites$photo.west[r1f$sites$aru.name == "107802-NW1"] == "")
## SM4 heatmap: mergedsm4 names 5157-NW1/5157-SE1 (5175?), so 5175-SE1 has no log
stopifnot(se1f$figure.sm4 == "No SM4 log data for this site",
          r1f$sites$figure.sm4[r1f$sites$aru.name == "5175-SW3"] == "")

## ---- TEST 1g: a deployment form that already uses the OLD Batz header
## spellings still fills the report
d3 <- d
names(d3$deploy)[names(d3$deploy) == "Understory Clutter"] <- "vegetation.understroy_clutter"
names(d3$deploy)[names(d3$deploy) == "Horizontal Microphone Orientation"] <- "microphone.orientation_horizonal"
r1g <- batz.generate_aru.appendix(d3, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  dir.save = file.path(dir.out, "old.spelling"), template = template)
stopifnot("vegetation.understory_clutter" %in% names(r1g$aru.habitat),
          "microphone.orientation_horizontal" %in% names(r1g$aru.habitat),
          r1g$habitat$understory.clutter[r1g$habitat$aru.name == "5175-SE1"][1] ==
            "Minimal clutter (open understory facilitates flight)",
          r1g$sites$microphone.orientation_horizontal[r1g$sites$aru.name == "5175-SE1"] == "56")

## ---- TEST 2: a missing tab - asks Y/N (or set continue.missing) ------------
dep <- as.data.frame(readxl::read_excel(file.data, "deploy", .name_repair = "minimal"), check.names = FALSE)
r2 <- batz.generate_aru.appendix(list(deploy = dep), project.name = "NA Bat", template = template, aes.plotopts = pl,
                                 dir.save = dir.out, continue.missing = TRUE, separate = FALSE)

## ---- TEST 3: no required tab - stops ----------------------------------------
try(batz.generate_aru.appendix(list(photos = data.frame(a = 1)), template = template, aes.plotopts = pl))

## ---- TEST 4: word and pdf both FALSE - stops -------------------------------
try(batz.generate_aru.appendix(file.data, word = FALSE, pdf = FALSE, template = template, aes.plotopts = pl))

list.files(dir.out)

## ---- TEST 5: data = the list returned by batz.merge_sitevisit.acoustics()
## ($headers.db is a list of tables, $file a character vector - only the data-frame
## elements are read as tabs), and sm4.data = the plot frame from batz.generate.pltfr_sm4() as a .csv
d5 <- c(d, list(headers.db = list(a = data.frame(x = 1:3), b = data.frame(y = 1:5)), file = c(x = "a.xlsx")))
r5 <- batz.generate_aru.appendix(d5, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                 dir.save = file.path(dir.out, "sitevisit.list"), template = template)
stopifnot(nrow(r5$sites) > 0)
## sm4.data as a plot frame: $mins.oper used as it is (prints "sm4.data: plot frame ...")
# plfr.sm4 <- batz.generate.pltfr_sm4(sm4.logs, dir.save = NULL)
# f.pf <- file.path(dir.out, "plfr.sm4.csv"); write.csv(plfr.sm4, f.pf, row.names = FALSE)
# r5b <- batz.generate_aru.appendix(d5, project.name = "NA Bat", template = template,
#                                   aes.plotopts = pl.set(sm4.data = f.pf), dir.save = file.path(dir.out, "plotframe"), separate = FALSE)

## ---- TEST 6: service.events, figure numbers, text settings (all set in pltop.generate_aru.appendix) ----
## default layout: 5 figures per site (1 SM4 heatmap, 2 bullseye, 3 setup/microphone,
## 4 North/East, 5 South/West), numbered through the collated file
r6 <- list()
for (se in c("TRUE", "FALSE", "optional", "note")) {
  r6[[se]] <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE,
                                         photo.dir = dir.photos, equipment.inventory = file.inventory,
                                         aes.plotopts = pl.set(service.events = se),
                                         dir.save = file.path(dir.out, paste0("service.events_", se)), template = template)
  ok(identical(fig.numbers(docx.of(r6[[se]])), as.character(seq_len(5 * nrow(r6[[se]]$sites)))),
     paste0("service.events = ", se, ": figures 1-", 5 * nrow(r6[[se]]$sites), " through the file"))
}
txt <- function(se) doc.text(docx.of(r6[[se]]))
n.serv <- sum(r6[["TRUE"]]$sites$dates.service != "None")         # ARUs with a servicing event
ok(!grepl("Servicing Events", txt("FALSE")) && !grepl("Servicing Dates", txt("FALSE")), "FALSE: section and Servicing Dates row left out")
ok(lengths(regmatches(txt("optional"), gregexpr("Servicing Events", txt("optional")))) == n.serv, "optional: only ARUs with a visit")
ok(lengths(regmatches(txt("note"), gregexpr("No servicing events occurred for this ARU", txt("note")))) ==
     nrow(r6[["note"]]$sites) - n.serv, "note: the note for ARUs without a visit")
## text settings from pltop.generate_aru.appendix: values 11 pt Calibri italic, labels 9 pt, captions 9 pt; headings
## table.title.* (12 pt Arial bold)
r7 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE,
                                 aes.plotopts = pl.set(table.data.size = 11, table.data.font = "Calibri", table.data.face = "italic",
                                                table.header.size = 9, table.caption.size = 9),
                                 dir.save = file.path(dir.out, "text.settings"), template = template)
sx <- xml2::read_xml(unz(docx.of(r7), "word/styles.xml"))
sty <- function(id, el) xml2::xml_attr(xml2::xml_find_first(sx, sprintf("//w:style[@w:styleId='%s']/w:rPr/w:%s", id, el), ns = W), "val")
ok(sty("BatzData", "sz") == "22" && sty("BatzLabel", "sz") == "18" && sty("BatzHeading", "sz") == "24" &&
     sty("Caption", "sz") == "18" && is.na(sty("BatzData", "i")), "text settings from pltop.generate_aru.appendix table.*")   # <w:i/> = italic on
try(batz.generate_aru.appendix(file.data, project.name = "NA Bat", aes.plotopts = pl.set(table.data.face = "heavy")))   # stops: unknown format
try(batz.generate_aru.appendix(file.data, project.name = "NA Bat", aes.plotopts = pl.set(service.events = "maybe")))   # stops
## the old arguments given one value: used, WARNING naming the pltop.generate_aru.appendix parameter
m.old <- utils::capture.output(try(batz.generate_aru.appendix(file.data, project.name = "NA Bat", service.events = "note", text.size_data = 11,
                                                              dir.save = tempfile()), silent = TRUE))
ok(any(grepl("service.events is now the pltop.generate_aru.appendix setting service.events - the value given here \\(note\\) is used", m.old)) &&
   any(grepl("text.size_data is now the pltop.generate_aru.appendix setting table.data.size", m.old)),
   "old arguments: value used, WARNING names the pltop.generate_aru.appendix parameter")

## ---- TEST 7: photos (black border, at most 3.1 x 4 in, centred), photo.labels,
## survey schedule from aru.scheduals $recording.label --------------------------------------
r8 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                 photo.dir = dir.photos, dir.save = file.path(dir.out, "photo.labels"), template = template)
x8 <- xml2::read_xml(unz(docx.of(r8), "word/document.xml"))
ext <- xml2::xml_find_all(x8, "//*[local-name()='inline']/*[local-name()='extent']")
w.in <- as.numeric(xml2::xml_attr(ext, "cx")) / 914400; h.in <- as.numeric(xml2::xml_attr(ext, "cy")) / 914400
stopifnot(length(xml2::xml_find_all(x8, "//*[local-name()='pic']//*[local-name()='ln']")) > 0)   # photo borders
print(summary(data.frame(w.in, h.in)))                 # photos at most 3.1 x 4 in (figures 6.5 wide)
print(unique(r8$sites$survey.schedule))                # recording.label from aru.scheduals
## photo.labels = FALSE (pltop.generate_aru.appendix): no label drawn on the photos
r9 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl.set(photo.labels = "FALSE"),
                                 photo.dir = dir.photos, dir.save = file.path(dir.out, "no.labels"),
                                 template = template)

## ---- TEST 8: built-in equipment inventory (Batz_reference_db tab DB_equipment.inventory) ----
inv.db <- Batz:::batz.db("equipment.inventory"); stopifnot(nrow(inv.db) > 200)
r10 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  dir.save = file.path(dir.out, "inventory.default"), template = template)   # NOTE: built-in inventory used
r11 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  equipment.inventory = FALSE, dir.save = file.path(dir.out, "inventory.none"), template = template)
cat("serial checks - built-in inventory:", nrow(r10$serial.check), " no inventory:", nrow(r11$serial.check), "\n")

## ---- photo.height (largest photo height, inches; default 4) -----------------
pa <- Batz:::batz.db("plotopts.batz.generate_aru.appendix")
ok(identical(pa$default.value[match(c("photo.width", "photo.height", "photo.labels"), pa$parameter)], c("3.1", "4", "TRUE")),
   "photo.width / photo.height / photo.labels are pltop.generate_aru.appendix settings (3.1, 4, TRUE)")
ok(is.null(formals(batz.generate_aru.appendix)$photo.height), "photo.height no longer an argument")
e <- try(batz.generate_aru.appendix(data.frame(), aes.plotopts = pl.set(photo.height = "-1")), silent = TRUE)
ok(inherits(e, "try-error") && grepl("photo.height", e), "photo.height must be one number > 0")
m.ph <- utils::capture.output(try(batz.generate_aru.appendix(data.frame(), photo.width = 3, aes.plotopts = pl), silent = TRUE))
ok(any(grepl("photo.width is now the pltop.generate_aru.appendix setting photo.width", m.ph)), "old photo.width argument: used, WARNING")
ok(identical(eval(formals(batz.generate_aru.appendix)$layout)[7], "bullseye_clutter.mic"), "layout default: no SM4 heatmap")

## ---- TEST 9: layout - order, page breaks, only the blocks named -------------
## the default layout: header, project info, detector info | Servicing Events, recovery |
## heatmap, bullseye | ARU Photos: setup, North/East | South/West, Habitat Assessment
r12 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl.sm4,
                                  photo.dir = dir.photos, template = template,
                                  dir.save = file.path(dir.out, "layout.default"))
ok(identical(r12$layout, c("project.info", "detector.info", "break", "servicing.events", "recovery.date", "break",
                           "heatmap", "bullseye", "break", "photo.setup", "photo.northeast", "break",
                           "photo.southwest", "habitat.assessment")), "layout = NULL uses the default order")
## own order, "/n" as a break, tables only: no plots or photos made, no figures
r13 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl.sm4,
                                  photo.dir = dir.photos, template = template,
                                  layout = c("Habitat Assessment", "/n", "recovery date", "project info"),
                                  dir.save = file.path(dir.out, "layout.tables"))
t13 <- doc.text(docx.of(r13))
ok(length(fig.numbers(docx.of(r13))) == 0 && !grepl("Detector Info|ARU Photos|Servicing Events", t13),
   "only the blocks named in layout are written")
ok(regexpr("Assessment date", t13) < regexpr("Recovery Date", t13) &&
     regexpr("Recovery Date", t13) < regexpr("Name of Permitted", t13), "blocks in layout order")
ok(all(r13$sites$figure.sm4 == "Not in layout") && all(r13$sites$photo.north == "Not in layout"),
   "plots and photos not made when not in layout")
## two tables never join (Habitat Assessment then recovery, no break)
r14 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl,
                                  template = template, layout = c("Habitat Assessment", "recovery date"),
                                  dir.save = file.path(dir.out, "layout.join"))
x14 <- xml2::read_xml(unz(docx.of(r14), "word/document.xml"))
ok(length(xml2::xml_find_all(x14, "//w:body/w:tbl[following-sibling::*[1][self::w:tbl]]", ns = W)) == 0, "no two tables touch")
## figures only, photos before plots: the figure numbers follow layout
r15 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = FALSE, separate = TRUE, aes.plotopts = pl.sm4,
                                  photo.dir = dir.photos, template = template,
                                  layout = c("photo.southwest", "break", "bullseye_clutter.mic"),
                                  dir.save = file.path(dir.out, "layout.figures"))
f15 <- docx.of(r15, "_5175-SW3_")
t15 <- doc.text(f15)
ok(identical(fig.numbers(f15), c("1", "2")) && regexpr("ARU Photos", t15) < regexpr("view for South", t15) &&
     regexpr("view for South", t15) < regexpr("Microphone height and orientation", t15),
   "photo.southwest is Figure 1 with the ARU Photos heading, bullseye Figure 2")
## an unknown item stops
e <- try(batz.generate_aru.appendix(file.data, project.name = "NA Bat", aes.plotopts = pl, template = template,
                                    layout = c("project info", "photo.northwest")), silent = TRUE)
ok(inherits(e, "try-error") && grepl('unknown layout item "photo.northwest"', e), "unknown layout item stops")

## ---- TEST 10: pltop.generate_aru.appendix - captions, footnotes, override.value -----
pl.df <- pl.set()                                                 # the built-in table, edited below
pl.df$override.value[pl.df$parameter == "photo.northeast"] <- "<ARU.LABEL> North (left) and East (right), deployed <$date.deployment>"
pl.df$override.value[pl.df$parameter == "personal"] <- "JMG, Josh Guilbert; BRF, Bri Frankina"
r16 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = pl.df,
                                  photo.dir = dir.photos, template = template, dir.save = file.path(dir.out, "pltop"))
s16 <- r16$sites[r16$sites$aru.name == "5175-SE1", ]
ok(s16$caption.photo.northeast == paste0(s16$aru.label, " North (left) and East (right), deployed ", s16$date.deployment),
   "caption from override.value, <ARU.LABEL> and <$date.deployment> filled")
ok(grepl(s16$aru.label, s16$caption.heatmap, fixed = TRUE) && !grepl("<", s16$caption.heatmap),
   "heatmap caption: <ARU.LABEL>, <$date.deployment>, <$date.recovery> filled")
fx <- xml2::xml_text(xml2::read_xml(unz(docx.of(r16), "word/footnotes.xml")))
ok(grepl("JMG, Josh Guilbert; BRF, Bri Frankina", fx) && grepl("SD cards formatted", fx), "footnote text from pltop.generate_aru.appendix")
## aes.plotopts as a file: the .csv written from the table (one table: the plots use their built-in tables)
f.pl <- file.path(dir.out, "pltop.generate_aru.appendix.csv"); utils::write.csv(pl.df, f.pl, row.names = FALSE)
r17 <- batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE, aes.plotopts = f.pl,
                                  photo.dir = dir.photos, template = template, dir.save = file.path(dir.out, "pltop.csv"))
ok(identical(r17$sites$caption.photo.northeast, r16$sites$caption.photo.northeast), "aes.plotopts from a .csv path")

## ---- TEST 11: aes.plotopts = one object with every settings table, aes.style ------
## the pooled workbook from batz.generate_plotopts(): tabs pltop.generate_aru.appendix,
## pltop.bullseye_clutter.mic, pltop.heatmap_aru.time; the project column is aes.style
figs <- function(r) { s <- r$sites; c(bull = sum(s$figure.bullseye %in% ""), sm4 = sum(s$figure.sm4 %in% "")) }
lay <- c("project info", "detector info", "Servicing Events", "break", "heatmap_aru.time", "bullseye_clutter.mic")
f.pool <- file.path(dir.out, grep("pooled", batz.generate_plotopts(project.name = "Norcross", file.format = "xlsx",
                                                                   dir.save = dir.out), value = TRUE))
tabs <- lapply(setNames(readxl::excel_sheets(f.pool), readxl::excel_sheets(f.pool)),
               function(s) as.data.frame(readxl::read_excel(f.pool, s, col_types = "text")))
set <- function(tb, par, v) { tb$Norcross[tb$parameter == par] <- v; tb }
tabs$pltop.generate_aru.appendix <- set(set(tabs$pltop.generate_aru.appendix, "sm4.data", normalizePath(file.sm4)),
                                        "service.events", "note")
f.pool2 <- file.path(dir.out, "pooled_edited.xlsx"); openxlsx::write.xlsx(tabs, f.pool2)
run <- function(...) tryCatch(batz.generate_aru.appendix(file.data, project.name = "NA Bat", collate = TRUE, separate = FALSE,
                                                         layout = lay, photo.dir = dir.photos, template = template,
                                                         dir.save = tempfile(), ...), error = function(e) e)
r20 <- run(aes.plotopts = f.pool2, aes.style = "Norcross")
ok(!inherits(r20, "error") && all(figs(r20) > 0), "pooled .xlsx path + aes.style = \"Norcross\": bullseye and heatmap made")
ok(grepl("No servicing events occurred", doc.text(docx.of(r20))), "service.events = note from the Norcross column")
r21 <- run(aes.plotopts = tabs, aes.style = "Norcross")
ok(identical(figs(r21), figs(r20)), "the same tables as a list: same figures")
t22 <- tabs; t22$pltop.bullseye_clutter.mic <- set(t22$pltop.bullseye_clutter.mic, "ggsave.units", "furlong")
r22 <- run(aes.plotopts = t22, aes.style = "Norcross")
ok(figs(r22)[["bull"]] == 0 && figs(r22)[["sm4"]] > 0, "the bullseye table's aes.style column is used (bad ggsave.units: no bullseye)")
t23 <- tabs; t23$pltop.bullseye_clutter.mic <- NULL
m23 <- utils::capture.output(r23 <- run(aes.plotopts = t23, aes.style = "Norcross"))
ok(figs(r23)[["bull"]] > 0 && any(grepl("aes.plotopts has no pltop.bullseye_clutter.mic table", m23)), "a missing table: built-in + NOTE")
m24 <- utils::capture.output(r24 <- run(pltop = tabs$pltop.generate_aru.appendix, aes.style = "Norcross"))
ok(!inherits(r24, "error") && any(grepl("'pltop' is now called aes.plotopts", m24)), "old name pltop: WARNING, used as aes.plotopts")
m25 <- utils::capture.output(e25 <- run(aes.plotopts = f.pool2, plotopts.bullseye = NULL, plotopts.sm4heatmap = NULL))
ok(!inherits(e25, "error") && sum(grepl("is no longer an argument .* NULL ignored", m25)) == 2,
   "plotopts.bullseye / plotopts.sm4heatmap = NULL: ignored (NOTE)")
e25b <- run(aes.plotopts = f.pool2, plotopts.bullseye = tabs$pltop.bullseye_clutter.mic)
ok(inherits(e25b, "error") && grepl("removed - the bullseye and SM4 heatmap settings", conditionMessage(e25b)),
   "plotopts.bullseye given a table: stop (put the tables in aes.plotopts)")

