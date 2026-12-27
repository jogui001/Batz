# =============================================================================
# batz.generate_appendix.capture.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate_appendix.capture() (Batz package).
# Makes its own small forms and photos in a temporary folder; needs officer,
# xml2, readxl, openxlsx and magick. The KAWW call is at the end.
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
d.in <- file.path(tempdir(), "capture_in"); d.out <- file.path(tempdir(), "capture_out")
unlink(c(d.in, d.out), recursive = TRUE)
for (d in c("Alpha", "Beta Hill")) dir.create(file.path(d.in, "photos", d), recursive = TRUE)

utc <- function(x) as.POSIXct(x, tz = "UTC")
cs <- data.frame(GlobalID = c("g1", "g2", "g3"), Date = utc(c("2026-07-21 16:00", "2026-07-20 16:00", "2026-07-24 16:00")),
                 `Net Acoustics Deployed?` = c("yes", "no", "no"), Project = "TEST", Site = c("Alpha", "Alpha", "Beta Hill"), State = "ME",
                 `Type_sampling_collated` = "Summer - Mist-net", `Bat_roost_hab_collated` = c("Bridge", "Snags/damaged_live_trees", "Bridge"),
                 `Dominant Tree Species` = c("Balsam Fir", "Balsam Fir, Oak", "Balsalm Fir"), `Other Tree Species Present` = "Spruce and Birch",
                 `Net A Height` = c(3, 3, 1), x = -68.6, y = 45.9, check.names = FALSE)
nm <- data.frame(Project = "TEST", Site = c("Alpha", "Alpha", "Alpha", "Beta Hill", "Beta Hill"), Net = c("Harp_A", "A2", "A", "A", "Harp"),
                 `Net Length` = c("2.6", "12", "15", "6", "2.6"), `Net Height` = c("2.6", "2.6", "7.8", "2.6", "2.6"),
                 `Targeted Feature` = c("River edge", "Road", "river edge", "Road", "Trail"), Comments = c("Next to Net A", "", "Across opening", "", ""),
                 x = -68.61, y = 45.91, check.names = FALSE)
an <- data.frame(`Net Name` = "A2", `Net Height` = 1, ParentGlobalID = "g1", check.names = FALSE)
openxlsx::write.xlsx(list(Capture_Site = cs, additional_net_2 = an, Net_Metadata = nm), file.path(d.in, "forms.xlsx"))
pic <- function(site, f) magick::image_write(magick::image_blank(400, 300, "darkgreen"), file.path(d.in, "photos", site, f))
pic("Alpha", "ATT1_Site_drawing-20260720-200000.png"); pic("Alpha", "ATT9_Site_drawing-20260721-200000.jpg")
pic("Alpha", "ATT2_Net_A_photo-20260720-190000.jpg"); pic("Alpha", "ATT3_Alpha_Net_A2_260721190000.jpg"); pic("Alpha", "ATT4_Alpha_Harp_A_260721190000.jpg")
pic("Beta Hill", "ATT5_Net_A_photo-20260724-190000.jpg"); pic("Beta Hill", "ATT6_Net_D_photo-20260730-190000.jpg")

run <- function(...) batz.generate_appendix.capture(data = d.in, project.name = "TEST", dir.save = d.out, ...)
r <- run()
s <- r$sites; n <- r$capture.locations
## TEST 1: files
ok(length(r$files) == 3 && all(file.exists(r$files)), "one file per site and one with all")
## TEST 2: nights put together per site
ok(s["Alpha", "nights.trapping"] == "7/20/2026; 7/21/2026" && s["Alpha", "date.habitat.assessment"] == "7/20/2026", "trapping nights and first date")
ok(s["Alpha", "nights.acoustic"] == "7/21/2026" && s["Beta Hill", "nights.acoustic"] == "none", "acoustic nights, none")
ok(s["Alpha", "roosting.habitat_bats"] == "Snags & damaged live trees, Bridge", "answers of both nights, Survey123 labels")
ok(s["Alpha", "tree.species.all"] == "Balsam Fir, Oak, Spruce, Birch" && s[2, "tree.species.dominant"] == "Balsam Fir", "species lists and spelling")
ok(s["Alpha", "targeted.feature"] == "river edge; Road", "targeted features listed once")
## TEST 3: capture locations
a <- n[n$site == "Alpha", ]
ok(identical(a$capture.site, c("Net A", "Net A2", "Harp A")), "nets first, then harp traps")
ok(identical(a$net.panels, c("3", "1", "-")), "panels from Capture_Site, additional_net, - for a harp trap")
ok(a$net.latitude[1] == "45.910000" && a$net.longitude[1] == "-68.610000", "latitude = y, longitude = x")
ok(identical(a$net.nights, c("7/20, 7/21", "7/21", "")), "nights each net was up: A2 only on its own night, Harp A in no nightly record")
ok(s["Alpha", "hab.assessment.date"] == "7/20/2026", "one assessment date")
## TEST 4: photos and captions
ok(grepl("Net_A_photo", a$photo[1]) && grepl("Net_A2", a$photo[2]) && grepl("Harp_A", a$photo[3]), "A, A2 and Harp A get their own photo")
ok(a$caption[1] == "Alpha: Setup of photo of Net A on the 7/20/2026. Across opening", "net caption")
ok(a$caption[3] == "Alpha: Setup of photo of Harp A on the 7/21/2026. Next to Net A", "harp trap caption")
b <- n[n$site == "Beta Hill", ]
ok(b$caption[2] == "Beta Hill: Setup of photo of Harp on the 7/30/2026.", "harp trap with no letter and no comment")
ok(grepl("Net_D", b$photo[2]), "Net_D photo used for the only harp trap")
ok(grepl("ATT9", s["Alpha", "drawing.file"]), "latest site drawing")
## TEST 5: the Word file - figures numbered through the file, no field left
txt <- function(f) {                                # text of every paragraph
  b <- officer::docx_body_xml(officer::read_docx(f)); W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  vapply(xml2::xml_find_all(b, "//w:p", ns = W), function(p) paste(xml2::xml_text(xml2::xml_find_all(p, ".//w:t", ns = W)), collapse = ""), "")
}
w <- txt(grep("appendixall", r$files, value = TRUE))
fig <- as.integer(sub("^Figure ([0-9]+):.*", "\\1", grep("^Figure [0-9]+:", w, value = TRUE)))
ok(identical(fig, 1:7), "figures 1 to 7 in the file with every site")
ok(!any(grepl("\\{\\{", w)), "no {{field}} left")
## TEST 6: site.name, layout, settings, list input
r1 <- run(site.name = "alpha", collate = FALSE, layout = c("project info", "/n", "capture photos"))
ok(length(r1$files) == 1 && identical(r1$layout, c("project.info", "break", "capture.photos")), "one site, own layout")
ok(!any(grepl("Site Drawing|Habitat Assessment$", txt(r1$files))), "parts not in layout are left out")
st <- data.frame(parameter = "capture.net", default.value = "Net <letter> at <Site.label>")
r2 <- batz.generate_appendix.capture(list(Capture_Site = cs, Net_Metadata = nm), aes.plotopts = st, save.auto = FALSE)
ok(r2$capture.locations$caption[1] == "Net A at Alpha" && grepl("Setup of photo of Harp A", r2$capture.locations$caption[3]), "own caption; the rest built in")
ok(!length(r2$files), "save.auto = FALSE saves nothing")
## TEST 7: errors
ok(fails(run(site.name = "Gamma")), "unknown site stops"); ok(fails(run(layout = "heatmap")), "unknown layout item stops")
ok(fails(batz.generate_appendix.capture(list(Capture_Site = cs))), "no Net_Metadata stops")
cat("batz.generate_appendix.capture.dev.R: all tests passed\n")

## KAWW 2026: one site as an example
# wd.raw <- "C:/Users/josh.guilbert/OneDrive - Biodiversity Research Institute/Documents/ActiveProjects/MAMM-FE24-078 KAWW ME/4data 2026/1Raw"
# batz.generate_appendix.capture(wd.raw, project.name = "KAWW", project.code = "MAMM-FE24-078", site.name = "Lunksoos", collate = FALSE)
