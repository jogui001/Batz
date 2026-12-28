# =============================================================================
# batz.generate_appendix.batphoto.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate_appendix.batphoto() (Batz package).
# Makes its own bats and photos in a temporary folder; needs officer, xml2,
# readxl, openxlsx and magick. The KAWW call is at the end.
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
stops <- function(expr, txt) { e <- try(expr, silent = TRUE); inherits(e, "try-error") && grepl(txt, e) }
d.in <- file.path(tempdir(), "batphoto_in"); d.out <- file.path(tempdir(), "batphoto_out"); unlink(c(d.in, d.out), recursive = TRUE); dir.create(d.in)
kinds <- c("face", "profile", "tragus", "belly", "rightwing", "leftwing")

b <- data.frame(project.name = "TEST", site = c("Pond", "Pond", "Pond", "Pond", "Pond", "Hill"), date.monitoringnight = c("2026-07-20", "2026-07-20", "2026-07-20", "2026-07-21", "2026-07-21", "2026-07-22"),
                date = c("2026-07-20", "2026-07-21", "2026-07-20", "2026-07-21", "2026-07-21", "2026-07-22"), net = c("C", "Harp A", "A", "B", "", "A"), capture.number = c(1, 2, 3, 1, 2, 1),
                time.capture = c("23:42", "00:42", "22:00", "21:00", NA, "21:30"), species.code = c("EPFU", "MYLU", "LANO", "MYSP", "MYLU", "EPFU"), age = c("A", "J", "U", "U", "A", "A"), sex = c("M", "F", "M", "U", "F", "M"),
                band.number = c("D1", "D2", NA, NA, "D5", NA), comments = c("8.2 mm blood measurement", NA, NA, NA, NA, NA))
cs <- data.frame(project.name = "TEST", site = c("Pond", "Hill"), site.label = c("Pond by the Road", ""), date.monitoringnight = "2026-07-20", longitude = c(-68.6147535, NA), latitude = c(45.9083328, NA))
cs <- rbind(cs, transform(cs[1, ], date.monitoringnight = "2026-07-19", latitude = 45.9))
wb <- file.path(d.in, "TEST_capture.metadata_1.xlsx"); openxlsx::write.xlsx(list(net.list = cs, capture.site = cs, bat.capture = b), wb)
pic <- function(folder, k = kinds, w = 400, h = 300) { d <- file.path(d.in, "photos", folder); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(k)) magick::image_write(magick::image_blank(w, h, c("darkgreen", "navy", "maroon")[i %% 3 + 1]), file.path(d, paste0("ATT", i, "_bat_photo_", k[i], ".jpg"))) }
pic("Pond/07.20.2026_Cap1_EPFU_D1", h = 225); pic("Pond/07.20.2026_Cap1_EPFU_D1", c("rightwing", "leftwing", "back")); pic("Pond/07.20.2026_Cap1_EPFU_D1", "profile", h = 300)
pic("Pond/07.20.2026_Cap2_MYLU_D2", kinds[-3]); pic("Pond/07.20.2026_Cap3_LANO", w = 300, h = 400); pic("Pond/07.21.2026_Cap9_MYLU_D5"); pic("Hill/07.30.2026_Cap1_EPFU"); pic("Pond/07.21.2026_Cap1_MYSP")
run <- function(d = wb, ...) { o <- capture.output(r <- batz.generate_appendix.batphoto(d, project.name = "TEST", photo.dir = file.path(d.in, "photos"), dir.save = d.out, ...)); c(r, list(o = o)) }
r <- run(client = "The Client", project.code = "P-1"); C <- r$captures; at <- function(n, h) C[[h]][C$date.monitoringnight == substr(n, 1, 10) & C$capture.number == substring(n, 12)]
said <- function(x) any(grepl(x, r$o))

## ---- 1. which bat --------------------------------------------------------------------------------------------
ok(nrow(C) == 5 && all(basename(C$photo.folder[C$capture.number == "1" & C$date.monitoringnight == "2026-07-20"]) == "07.20.2026_Cap1_EPFU_D1"), "folders matched to bats")
ok(grepl("D5", at("2026-07-21 2", "photo.folder")) && said("Cap9_MYLU_D5 has another capture number \\(matched by band number"), "band number first; a different capture number: NOTE")
ok(identical(r$no.photos$site, "Hill") && said("Hill/07.30.2026_Cap1_EPFU") && said("1 bat\\(s\\) with no photos"), "bat without photos left out, folder without a bat: NOTEs")
ok(is.na(at("2026-07-20 2", "tragus")) && said("no photo of: tragus") && all(grepl("_rightwing", C$rightwing)), "each photo by its name; missing photo: NOTE")
ok(all(is.na(C$uropatagium)), "no uropatagium photo needed: none used")

## ---- 2. captions -----------------------------------------------------------------------------------------------
ok(at("2026-07-20 1", "caption") == "Capture 1, adult male big brown bat (Eptesicus fuscus, EPFU) caught at Pond by the Road on the night of 2026-07-20 at 23:42 in net C. 8.2 mm blood measurement", "caption as in the model")
ok(grepl("juvenile female little brown bat .* on the night of 2026-07-20 at 00:42 in harp trap A\\.$", at("2026-07-20 2", "caption")), "harp trap; the night, not the date, after midnight")
ok(grepl("unknown age unknown sex bat \\(MYSP\\)", at("2026-07-21 1", "caption")), "unknown age, sex and species")
ok(grepl("on the night of 2026-07-21\\.$", at("2026-07-21 2", "caption")), "blank time and net left out with their words")

## ---- 3. photo sizes ----------------------------------------------------------------------------------------------
pp <- function(f, room = 6.4) { dir.create(t <- tempfile()); Batz:::batphoto.pics(stats::setNames(f, kinds), stats::setNames(kinds, kinds), 3.25, 1.83, room, 1, 10, t) }
p <- pp(unlist(C[1, kinds])); h <- unlist(p$height); size <- function(f) unlist(magick::image_info(magick::image_read(f))[c("width", "height")])
ok(all(abs(h - c(1.83, 1.83, 1.83, 1.83, 2.44, 2.44)) < 0.02) && !p$cut, "3.25 in wide, to scale; the taller profile cropped to the face photo")
ok(all(vapply(kinds, function(k) all(size(p$file[[k]]) == c(975, round(h[[k]] * 300))), NA)), "files have that size")
q <- pp(unlist(C[C$species.code == "LANO", kinds]), 8.5); ok(q$cut && abs(sum(unlist(q$height)[c(1, 3, 5)]) - 8.5) < 0.02 && q$height$leftwing > 4.3, "tall photos fit the page, wings kept whole")
q <- pp(unlist(C[C$species.code == "LANO", kinds]), Inf); ok(!q$cut && all(abs(unlist(q$height) - 4.33) < 0.01), "fit.page = FALSE: not cropped")
px <- as.integer(magick::image_data(magick::image_crop(magick::image_read(p$file$belly), "1x1+0+300"), "rgb")); ok(all(px < 40), "black border")

set.seed(1); z <- magick::image_draw(magick::image_blank(300, 400, "black")); rect(110, 260, 190, 320, col = "saddlebrown", border = NA); points(runif(400, 110, 190), runif(400, 260, 320), pch = 15, cex = 0.4, col = "burlywood"); invisible(dev.off())
ok(Batz:::batphoto.top(z, 200, "photo") == 100 && Batz:::batphoto.top(z, 200) > 160, "crop centered on the bat (photo.center = bat), or on the photo")
ok(Batz:::batphoto.top(magick::image_blank(300, 400, "navy"), 200) == 100 && Batz:::batphoto.top(z, 400) == 0, "no bat found: cropped evenly")

## ---- 4. the Word files ---------------------------------------------------------------------------------------------
ok(length(r$files) == 2 && all(file.exists(r$files)) && grepl("TEST_batphotoappendix_Pond_", r$files[1]) && grepl("batphotoappendixall", r$files[2]), "one file per site and one with all")
x <- officer::docx_body_xml(officer::read_docx(r$files[2])); tx <- xml2::xml_text(xml2::xml_find_all(x, "//w:t"))
ok(any(tx == "The Client") && any(grepl("Pond by the Road Capture Site Bat Photos", tx)) && !any(grepl("{{", tx, fixed = TRUE)), "header filled in, no field left")
ok(tx[match("Site Coordinates:", tx) + 1] == "45.900000, -68.614754" && match("Site Coordinates:", tx) > match("Project Manager:", tx), "Site Coordinates under Project Manager, first night")
ok(length(xml2::xml_find_all(x, "//w:tbl//w:drawing")) == 5 * 6 + 1 && sum(tx == "Eptesicus fuscus") == 1, "six photos per bat (grey box when missing), species in its own run")
ok(length(xml2::xml_find_all(x, "//w:pageBreakBefore")) == 4, "one page per bat")

## ---- 5. inputs --------------------------------------------------------------------------------------------------------
sn <- function(d) { names(d) <- Batz:::standardize.headers(names(d)); d }
ok(identical(run(list(bat.capture = sn(b), capture.site = sn(cs)), save.auto = FALSE)$captures$caption, C$caption), "tabs loaded with batz.prep_load.files (headings with _)")
ok(identical(run(d.in, save.auto = FALSE)$captures$caption, C$caption), "a folder: its capture workbook")
ok(length(run(site.name = "Pond by the Road", collate = FALSE)$files) == 1 && stops(run(site.name = "Nowhere"), "has no bats"), "site.name: $site or $site.label")
batz.generate_plotopts(functions = "generate_appendix.batphoto", project.name = "TEST", dir.save = d.out); f <- file.path(d.out, "TEST_pltop.pooled.xlsx")
ok("pltop.appendix.batphoto" %in% readxl::excel_sheets(f), "batz.generate_plotopts writes its settings")
po <- as.data.frame(readxl::read_excel(f, "pltop.appendix.batphoto", col_types = "text")); po$TEST[po$parameter == "bat.photo"] <- "Bat <capture.number> <band.number>"
ok("Bat 1 D1" %in% run(aes.plotopts = list(pltop.appendix.batphoto = po), aes.style = "TEST", save.auto = FALSE)$captures$caption, "own settings")
ok(stops(batz.generate_appendix.batphoto(wb, project.name = "TEST"), "photo.dir is needed") && stops(run(data.frame(a = 1)), "bat.capture has no"), "stops")
pic("Pond/07.20.2026_Cap2_MYLU_D2", "uropatagium"); pic("Pond/07.20.2026_Cap3_LANO", "uropatagium"); r <- run(collate = FALSE, site.name = "Pond"); u <- r$captures
ok(identical(!is.na(u$uropatagium), u$capture.number == "2" & u$species.code == "MYLU" & u$band.number == "D2") && said("no photo of: tragus, the uropatagium photo is used"), "uropatagium used only where there is no tragus photo, NOTE")
al <- xml2::xml_attr(xml2::xml_find_all(officer::docx_body_xml(officer::read_docx(r$files[1])), "//*[local-name()='docPr']"), "descr")
ok(sum(grepl("^Uropatagium photo", al)) == 1 && which(grepl("^Uropatagium", al)) == which(grepl("^Belly photo of Pond 2026-07-20 capture 2 ", al)) - 1, "in the tragus place, labelled Uropatagium")
cat("batz.generate_appendix.batphoto.dev.R: all tests passed\n")

## ---- KAWW 2026 -----------------------------------------------------------------------------------------------------------
# wd <- "C:/Users/josh.guilbert/OneDrive - Biodiversity Research Institute/Documents/ActiveProjects/MAMM-FE24-078 KAWW ME/4data 2026"
# batz.generate_appendix.batphoto(data = file.path(wd, "2Summary"), project.name = "KAWW", photo.dir = file.path(wd, "1Raw"), dir.save = file.path(wd, "5Charts"))
