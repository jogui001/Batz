#' Generate bat photo appendices (Word/PDF): six standard photos per bat captured
#'
#' Writes one bat photo report ("appendix") per capture site from a Word
#' template: one page per bat with its face, profile, tragus, belly, right wing
#' and left wing photos, always in this order, and a caption made from the bat
#' capture form.
#'
#' @param data (required) The workbook of \code{\link{batz.prep_survey123.capture}()}
#'   (\code{.xlsx}), the same workbook loaded with
#'   \code{\link{batz.prep_load.files}()} (a list of its tabs), or a folder. A
#'   folder's newest such workbook is used; with none, its Survey123 capture
#'   forms are read. Tabs used: \code{bat.capture} and, for
#'   \code{$site.label} and the coordinates, \code{capture.site}. A folder is also used as
#'   \code{photo.dir} when that is \code{NULL}.
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) The
#'   settings: an \code{.xlsx} or named list with a
#'   \code{pltop.appendix.batphoto} table (e.g. the pooled workbook
#'   from \code{\link{batz.generate_plotopts}}), or that table as a data frame
#'   or \code{.csv}. \code{NULL}, or a table not there: the built-in settings
#'   (Batz_reference_db). See Details, "Settings".
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Keeps
#'   only the bats of this project (case and punctuation ignored). Blank is
#'   allowed when the data holds one project. Also the start of the file names,
#'   and the Project Name when \code{project.label} is blank.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Output folder (created if needed).
#' @param aes.style (optional, default = \code{"override.value"}) The column of the
#'   settings table holding the values to use; where blank,
#'   \code{default.value} is used. A table without it uses its column named
#'   \code{project.name}.
#' @param client,client.contact (optional, default = \code{""}) Report header values.
#' @param collate (optional, default = \code{TRUE}) Write one file with every site, each
#'   starting on a new page:
#'   \verb{<PROJECT>_batphotoappendixall_<yyyymmdd_hhmmss>}.
#' @param fit.page (optional, default = \code{TRUE}) \code{TRUE}: a bat's six photos and
#'   caption fit on one page; rows too tall for it are cropped further (see
#'   Details, "Photo size"). \code{FALSE}: photos are cropped only to match the
#'   other photo of their row, and a bat with tall photos runs on to the next page.
#' @param pdf (optional, default = \code{FALSE}) Write PDF files (Word through the
#'   \pkg{doconv} package, else LibreOffice).
#' @param photo.dir (optional, default = \code{NULL}) Folder of the bat photos,
#'   searched with its sub-folders (see Details, "Photos").
#' @param project.code,project.label,project.manager (optional, default = \code{""}) Report
#'   header values.
#' @param separate (optional, default = \code{TRUE}) Write one file per site:
#'   \verb{<PROJECT>_batphotoappendix_<site>_<yyyymmdd_hhmmss>}.
#' @param site.name (optional, default = \code{""}) The \code{$site} (or
#'   \code{$site.label}) value(s) to report, e.g. \code{"Lunksoos"}.
#'   \code{""}: every site.
#' @param strip.special (optional, default = \code{TRUE}) Simplifies accented letters and
#'   removes other non-ASCII characters in the loaded tabs.
#' @param template (optional, default = \code{NULL}) \code{NULL} = the built-in template
#'   (\code{inst/templates/batz.batphoto.appendix.template.docx}), or the path
#'   of an edited copy that keeps the \code{\{\{...\}\}} fields.
#' @param time.zone (optional, default = \code{"America/New_York"}) Time zone the
#'   Survey123 dates (stored in UTC) are read in.
#' @param word (optional, default = \code{TRUE}) Write Word files. At least one of
#'   \code{word} / \code{pdf} must be \code{TRUE}.
#' @param beep.finished (optional, default = \code{"FALSE"}) Sounds played when
#'   the function finishes (needs the beepr package). A vector of 1 or 3
#'   elements, each \code{"TRUE"} / \code{"T"}, \code{"FALSE"} / \code{"F"} or a
#'   number from 0 to 11. The 3 positions are, in order: success (no
#'   problems), mixed (finished, but an R warning, a \code{WARNING} line or a
#'   \code{NOTE} that something was skipped, dropped, not read, not found,
#'   not made or missing) and failure (stopped with an error; for the plot
#'   functions also when no plot is made). \code{"TRUE"} plays the default
#'   sound (success 4 "complete", mixed 6 "ready", failure 9 "wilhelm");
#'   \code{"FALSE"} or \code{0} plays nothing; 1 to 11 plays that beepr sound.
#'   One element sets all three: \code{"FALSE"} no sounds, \code{"TRUE"} the
#'   default sounds, a number that sound for all three. E.g.
#'   \code{c("FALSE", "TRUE", 7)}: nothing on success, 6 on mixed, 7 on
#'   failure. Quote \code{"TRUE"} / \code{"FALSE"} when mixing them with
#'   numbers (\code{c(TRUE, 7, FALSE)} is read by R as \code{c(1, 7, 0)}).
#'   Any other value stops the function with "beep.finished requires a
#'   vector with either 1 element or 3 elements made up of "T"/"F" and/or
#'   "TRUE"/"FALSE" and/or numbers between 0 to 11".
#'
#' @return Invisibly, a list: \code{$captures} (one row per bat with photos:
#'   site, night, capture number, species, photo folder, the file of each
#'   photo - \code{$uropatagium} only when it is used - and caption), \code{$no.photos} (the bats left out) and \code{$files}.
#'
#' @details
#' \strong{Photos.} A bat's photos are in one folder, named with its date,
#' capture number, species and band, inside a folder named after the site
#' (\verb{Lunksoos/07.20.2026_Cap1_EPFU_DEY2400}). The files are picked by name:
#' \verb{bat_photo_face}, \verb{bat_photo_profile}, \verb{bat_photo_tragus},
#' \verb{bat_photo_belly}, \verb{bat_photo_rightwing} and
#' \verb{bat_photo_leftwing}. A bat without a tragus photo gets its
#' \verb{bat_photo_uropatagium} in that place, labelled Uropatagium (NOTE).
#' Other photos (back, foot ...) are not used.
#' With two files of one kind the first is used (NOTE). A missing photo is a
#' grey box that says so (NOTE).
#'
#' \strong{Which bat.} A folder goes to the bat of its site with the same band
#' number, else the same night and capture number, else the same night and
#' species when only one bat fits. \code{$date.monitoringnight} and
#' \code{$date} are both tried. A NOTE lists a folder whose date, capture number or
#' species differs from the form, folders with no bat, and bats with no
#' photos (left out of the report).
#'
#' \strong{Photo size.} Every photo is 3.25 in wide (\code{photo.width}) with its
#' height to scale. In each row the taller photo is cropped from top and
#' bottom to the height of the other one. The crop is centered on the bat
#' (\code{photo.center} = \code{bat}): it is looked for as the sharp, brown part
#' (fur, membrane) near the middle of the photo, and the crop moves at most a fifth of
#' the photo's height. No such part found, or \code{photo.center} = \code{photo}:
#' cropped evenly from top and bottom. When the three rows and the caption
#' do not fit on the page (photos taken upright), the first two rows are
#' cropped next, down to \code{photo.height.min}, and the wings last
#' (NOTE). The first page of a site also holds the report header, so it has less room.
#' Each photo has a black border and its name in the top left corner.
#'
#' \strong{Header.} Site Coordinates are the latitude, longitude of the site's
#' first \code{capture.site} record, as in
#' \code{\link{batz.generate_appendix.capture}()}; blank with a NOTE when there are none.
#'
#' \strong{Caption.} E.g. "Capture 1, adult male big brown bat (Eptesicus fuscus,
#' EPFU) caught at Lunksoos Campground on the night of 2026-07-20 at 23:42 in
#' net C.", then the form's comments as written. The site is
#' \code{$site.label}, else \code{$site}; the night is
#' \code{$date.monitoringnight}. A blank value is left out with its words
#' ("at ...", "in net ..."). Age or sex U is written "unknown age", "unknown sex".
#'
#' \strong{Settings} (\code{pltop.appendix.batphoto}). Captions:
#' \code{appendix.title} and \code{bat.photo}, where \code{<Site.label>},
#' \code{<Site>}, \code{<capture.number>}, \code{<age>}, \code{<sex>},
#' \code{<common.name>}, \code{<scientific.name>}, \code{<species.code>},
#' \code{<date.monitoringnight>}, \code{<time.capture>}, \code{<net>},
#' \code{<band.number>} and \code{<comments>} are filled in. Text:
#' \code{table.header.*}, \code{table.data.*}, \code{table.caption.*}
#' (\code{.font}, \code{.size}, \code{.face}). Photos: \code{photo.width},
#' \code{photo.height.min} (inches), \code{photo.center} (\code{bat} / \code{photo}), \code{photo.border.width} and
#' \code{photo.label.size} (points; 0 = none), and the photo names
#' (\code{photo.label.face} ...). A project copy is made with
#' \code{batz.generate_plotopts(functions = "generate_appendix.batphoto")}.
#'
#' @seealso \code{\link{batz.prep_survey123.capture}},
#'   \code{\link{batz.generate_appendix.capture}}, \code{\link{batz.generate_plotopts}}
#'
#' @examples
#' \dontrun{
#' batz.generate_appendix.batphoto(data = "4data 2026/2Summary/KAWW_capture.metadata_20261227202850.xlsx",
#'                                 project.name = "KAWW", photo.dir = "4data 2026/1Raw",
#'                                 client = "National Park Service", project.code = "MAMM-FE24-078")
#' }
#'
#' @export
batz.generate_appendix.batphoto <- function(data,
                                            aes.plotopts = batz.util_session.default("pltop", NULL),
                                            project.name = batz.util_session.default("project.name", ""),
                                            save.auto = TRUE,
                                            dir.save = getwd(),
                                            aes.style = "override.value",
                                            client = "",
                                            client.contact = "",
                                            collate = TRUE,
                                            fit.page = TRUE,
                                            pdf = FALSE,
                                            photo.dir = NULL,
                                            project.code = "",
                                            project.label = "",
                                            project.manager = "",
                                            separate = TRUE,
                                            site.name = "",
                                            strip.special = TRUE,
                                            template = NULL,
                                            time.zone = "America/New_York",
                                            word = TRUE,
                                            beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.generate_appendix.batphoto"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "print" / "generate <n>"
  for (p in c("officer", "xml2", "magick")) if (!requireNamespace(p, quietly = TRUE))
    stop(FN, " needs the '", p, "' package: install.packages(\"", p, "\")", call. = FALSE)
  if (!isTRUE(word) && !isTRUE(pdf)) stop(FN, ": at least one of word and pdf must be TRUE.", call. = FALSE)
  if (!isTRUE(collate) && !isTRUE(separate)) stop(FN, ": at least one of collate and separate must be TRUE.", call. = FALSE)
  key <- capture.key; clean <- capture.clean
  kinds <- c("face", "profile", "tragus", "belly", "rightwing", "leftwing")

  ## --- settings: the pltop.appendix.batphoto table --------------------
  po <- plotutil_read_plotopts(aes.plotopts, FN); built <- batz.db(paste0("plotopts.", FN))
  if (is.null(po)) po <- built
  names(po) <- tolower(trimws(names(po)))
  if (!all(c("parameter", "default.value") %in% names(po)))
    stop(FN, ": the pltop.appendix.batphoto table needs the columns parameter and default.value.", call. = FALSE)
  po.val <- clean(po$default.value); st.col <- plotutil_aes_style_col(po, tolower(aes.style))
  if (is.na(st.col)) st.col <- names(po)[key(names(po)) == key(project.name) & nzchar(key(project.name))][1]   # a project copy's column
  if (!is.na(st.col)) { o <- clean(po[[st.col]]); po.val[nzchar(o)] <- o[nzchar(o)] }
  set <- function(param) {                          # a parameter the given table lacks takes the built-in value
    i <- match(key(param), key(po$parameter)); j <- match(key(param), key(built$parameter))
    if (!is.na(i) && nzchar(po.val[i])) po.val[i] else if (!is.na(j)) clean(built$default.value[j]) else ""
  }
  set.num <- function(param, zero = FALSE) {
    v <- suppressWarnings(as.numeric(set(param)))
    if (is.na(v) || v < 0 || (v == 0 && !zero)) stop(FN, ": pltop.appendix.batphoto ", param, " must be a number ", if (zero) "of 0 or more." else "greater than 0.", call. = FALSE)
    v
  }
  w.in <- set.num("photo.width"); h.min <- set.num("photo.height.min"); border <- set.num("photo.border.width", TRUE); label.size <- set.num("photo.label.size", TRUE)
  if (w.in > 3.25) { cat("NOTE: ", FN, " - photo.width ", w.in, " is wider than half the page: 3.25 is used.\n", sep = ""); w.in <- 3.25 }
  center <- tolower(set("photo.center"))
  if (!center %in% c("bat", "photo")) stop(FN, ": pltop.appendix.batphoto photo.center must be bat or photo.", call. = FALSE)
  labels <- vapply(kinds, function(k) set(paste0("photo.label.", k)), "")
  text.style <- function(what) list(font = set(paste0("table.", what, ".font")), size = set.num(paste0("table.", what, ".size")), face = tolower(set(paste0("table.", what, ".face"))))
  text.styles <- list(BatzLabel = text.style("header"), BatzData = text.style("data"), Caption = text.style("caption"))
  if (is.null(template)) template <- system.file("templates", "batz.batphoto.appendix.template.docx", package = "Batz")
  if (!nzchar(template) || !file.exists(template)) stop(FN, ": template not found: ", template, call. = FALSE)

  ## --- 1. the bats ----------------------------------------------------------------
  if (is.null(photo.dir) && is.character(data) && length(data) == 1 && dir.exists(data)) photo.dir <- data
  tabs <- batphoto.read(data, project.name, time.zone, FN)
  tabs <- lapply(tabs, function(d) if (is.null(d)) NULL else special.strip(d, strip.special)$df)
  b <- tabs$bat.capture; g <- function(h) capture.get(b, h)
  miss <- setdiff(c("site", "capture.number", "species.code"), names(b))
  if (length(miss)) stop(FN, ": tab bat.capture has no ", paste0("$", miss, collapse = ", "), " - pass the workbook of batz.prep_survey123.capture().", call. = FALSE)
  day <- function(h) { d <- if (h %in% names(b)) capture.date(b[[h]], time.zone) else rep(as.Date(NA), nrow(b)); ifelse(is.na(d), "", format(d, "%Y-%m-%d")) }
  B <- data.frame(project.name = g("project.name"), site = g("site"), date.monitoringnight = day("date.monitoringnight"), date = day("date"), capture.number = sub("\\.0+$", "", g("capture.number")),
                  time.capture = g("time.capture"), net = g("net"), species.code = toupper(g("species.code")), age = toupper(g("age")), sex = toupper(g("sex")), band.number = g("band.number"),
                  comments = g("comments"), stringsAsFactors = FALSE)
  i <- !nzchar(B$date.monitoringnight); B$date.monitoringnight[i] <- B$date[i]
  B <- B[nzchar(B$site), , drop = FALSE]
  projects <- unique(B$project.name[nzchar(B$project.name)])
  if (nzchar(trimws(project.name))) {
    if (length(projects)) B <- B[key(B$project.name) == key(project.name), , drop = FALSE]
    if (!nrow(B)) stop(FN, ": no bats for project.name = \"", project.name, "\" (projects: ", paste(projects, collapse = ", "), ").", call. = FALSE)
    proj <- project.name
  } else {
    if (length(projects) > 1) stop(FN, ": the data holds more than one project (", paste(projects, collapse = ", "), ") - set project.name.", call. = FALSE)
    proj <- if (length(projects)) projects else "project"
  }
  cs <- tabs$capture.site; lab <- capture.get(cs, "site.label"); k.cs <- key(capture.get(cs, "site"))
  B$site.label <- vapply(B$site, function(s) { v <- lab[k.cs == key(s)]; v <- v[nzchar(v)]; if (length(v)) v[1] else s }, "", USE.NAMES = FALSE)
  ## latitude, longitude of the site's first record that has both, as in batz.generate_appendix.capture()
  cs.day <- if ("date.monitoringnight" %in% names(cs)) as.character(capture.date(cs$date.monitoringnight, time.zone)) else rep("", length(k.cs))
  num6 <- function(h) { v <- suppressWarnings(as.numeric(capture.get(cs, h))); ifelse(is.na(v), "", sprintf("%.6f", v)) }
  lat <- num6("latitude"); lon <- num6("longitude")
  coords <- function(s) { i <- which(k.cs == key(s) & nzchar(lat) & nzchar(lon)); if (length(i)) { i <- i[order(cs.day[i])][1]; paste0(lat[i], ", ", lon[i]) } else "" }
  want <- clean(unlist(site.name)); want <- want[nzchar(want)]
  if (length(want)) {
    bad <- want[!key(want) %in% key(c(B$site, B$site.label))]
    if (length(bad)) stop(FN, ": site.name has no bats: ", paste(bad, collapse = ", "), " (sites: ", paste(sort(unique(B$site)), collapse = ", "), ").", call. = FALSE)
    B <- B[key(B$site) %in% key(want) | key(B$site.label) %in% key(want), , drop = FALSE]
  }
  B <- B[order(B$site, B$date.monitoringnight, suppressWarnings(as.numeric(B$capture.number)), B$time.capture), , drop = FALSE]; rownames(B) <- NULL
  bat <- function(i) paste0(B$site[i], " ", B$date.monitoringnight[i], " capture ", B$capture.number[i], " (", B$species.code[i], if (nzchar(B$band.number[i])) paste0(", ", B$band.number[i]), ")")

  ## --- 2. their photos ----------------------------------------------------------------
  if (is.null(photo.dir)) stop(FN, ": photo.dir is needed: the folder of the bat photos.", call. = FALSE)
  fs <- capture.photo.files(photo.dir, FN)
  fs <- fs[grepl("batphoto", key(basename(fs)))]
  if (!length(fs)) stop(FN, ": no bat photos (bat_photo_<name>) in photo.dir: ", photo.dir, call. = FALSE)
  B$photo.folder <- batphoto.match(B, unique(dirname(fs)), length(want) > 0, bat)
  for (k in c(kinds, "uropatagium")) B[[k]] <- NA_character_
  for (i in which(!is.na(B$photo.folder))) {
    f <- sort(fs[dirname(fs) == B$photo.folder[i]]); kf <- key(tools::file_path_sans_ext(basename(f)))
    for (k in c(kinds, "uropatagium")) {
      if (k == "uropatagium" && !is.na(B$tragus[i])) next   # only stands in for a missing tragus photo
      h <- f[grepl(paste0("batphoto", k), kf, fixed = TRUE)]
      if (length(h) > 1) cat("NOTE: ", bat(i), " - ", length(h), " ", k, " photos, the first is used: ", basename(h[1]), "\n", sep = "")
      if (length(h)) B[[k]][i] <- h[1]
    }
    no <- kinds[is.na(unlist(B[i, kinds]))]
    if (!is.na(B$uropatagium[i])) { no <- setdiff(no, "tragus"); cat("NOTE: ", bat(i), " - no photo of: tragus, the uropatagium photo is used in its place\n", sep = "") }
    if (length(no) && length(no) < 6) cat("NOTE: ", bat(i), " - no photo of: ", paste(no, collapse = ", "), "\n", sep = "")
  }
  has <- rowSums(!is.na(B[, c(kinds, "uropatagium")])) > 0
  if (any(!has)) cat("NOTE: ", FN, " - ", sum(!has), " bat(s) with no photos, left out: ", paste(vapply(which(!has), bat, ""), collapse = "; "), "\n", sep = "")
  out.bats <- B[!has, c("site", "site.label", "date.monitoringnight", "capture.number", "species.code", "band.number", "comments"), drop = FALSE]; rownames(out.bats) <- NULL
  B <- B[has, , drop = FALSE]; rownames(B) <- NULL
  if (!nrow(B)) stop(FN, ": none of the bats has photos in photo.dir: ", photo.dir, call. = FALSE)

  ## --- 3. captions ------------------------------------------------------------------------
  cp <- batphoto.captions(B, set("bat.photo")); B <- cbind(B, cp)
  fig.w <- function(i) ceiling(nchar(paste0("Figure 00: ", B$caption[i])) * text.styles$Caption$size * 0.5 / (6.5 * 72)) * text.styles$Caption$size * 1.2 / 72

  ## --- 4. the Word file ----------------------------------------------------------------------
  W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  fa <- function(nd, xp) xml2::xml_find_all(nd, xp, ns = W)
  fill.text <- function(nd, vals) for (t in fa(nd, ".//w:t[contains(., '{{')]")) {
    txt <- xml2::xml_text(t)
    for (k in names(vals)) txt <- gsub(paste0("{{", k, "}}"), vals[[k]], txt, fixed = TRUE)
    xml2::xml_set_text(t, gsub("\\{\\{[^}]*\\}\\}", "", txt)); xml2::xml_set_attr(t, "xml:space", "preserve")
  }
  img.dir <- tempfile("batphoto.appendix.img"); dir.create(img.dir); on.exit(unlink(img.dir, recursive = TRUE), add = TRUE)
  img.head <- paste0('<w:p xmlns:w="', W, '" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ',
                     'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture" ',
                     'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">')
  body.parts <- function(doc) {
    kids <- xml2::xml_children(xml2::xml_find_first(officer::docx_body_xml(doc), "/w:document/w:body", ns = W))
    list(sect = kids[xml2::xml_name(kids) == "sectPr"][[1]], content = kids[xml2::xml_name(kids) != "sectPr"])
  }
  blk <- local({
    ct <- body.parts(officer::read_docx(template))$content
    m <- vapply(ct, function(nd) { x <- trimws(paste(xml2::xml_text(fa(nd, ".//w:t")), collapse = "")); if (grepl("^\\{\\{block:[^}]+\\}\\}$", x)) sub("^\\{\\{block:(.*)\\}\\}$", "\\1", x) else NA_character_ }, "")
    if (!all(c("header", "bat.photos") %in% m) || is.na(m[1])) stop(FN, ": the template needs the {{block:header}} and {{block:bat.photos}} markers.", call. = FALSE)
    lapply(split(seq_along(ct), factor(cumsum(!is.na(m)), labels = m[!is.na(m)])), function(i) ct[i[-1]])
  })
  spacer <- function(sect, page = FALSE, pts = 1) {   # a small empty paragraph, page = TRUE: starts a new page
    p <- xml2::xml_add_sibling(sect, "w:p", .where = "before"); pp <- xml2::xml_add_child(p, "w:pPr")
    if (page) xml2::xml_add_child(pp, "w:pageBreakBefore")
    xml2::xml_set_attrs(xml2::xml_add_child(pp, "w:spacing"), c("w:before" = "0", "w:after" = "0", "w:line" = as.character(pts * 20), "w:lineRule" = "exact"))
  }
  add <- function(sect, nodes) lapply(nodes, function(nd) xml2::xml_add_sibling(sect, nd, .where = "before", .copy = TRUE))
  ## each bat's photos, cropped once: the page they go on (with or without the header) is the same in every file
  sites <- unique(B$site)
  no.xy <- sites[!nzchar(vapply(sites, coords, ""))]
  if (length(no.xy)) cat("NOTE: ", FN, " - no latitude / longitude in capture.site for: ", paste(no.xy, collapse = ", "), " (Site Coordinates left blank)\n", sep = "")
  first.bat <- !duplicated(B$site); cut <- character(0); pics <- lb <- vector("list", nrow(B))
  for (i in seq_len(nrow(B))) {
    room <- if (isTRUE(fit.page)) (if (first.bat[i]) 6.75 else 8.8) - fig.w(i) else Inf
    ff <- unlist(B[i, kinds]); lb[[i]] <- labels
    if (!is.na(B$uropatagium[i])) { ff[["tragus"]] <- B$uropatagium[i]; lb[[i]][["tragus"]] <- set("photo.label.uropatagium") }
    p <- batphoto.pics(ff, lb[[i]], w.in, h.min, room, border, label.size, img.dir, center)
    if (length(p$bad)) cat("NOTE: ", bat(i), " - photo could not be read: ", paste(basename(p$bad), collapse = ", "), "\n", sep = "")
    if (p$cut) cut <- c(cut, bat(i))
    pics[[i]] <- p
  }
  if (length(cut)) cat("NOTE: ", FN, " - ", length(cut), " bat(s) with tall photos, cropped more to fit on one page (fit.page = FALSE keeps them whole): ", paste(cut, collapse = "; "), "\n", sep = "")
  add.site <- function(sect, s, new.page) {
    rows <- which(B$site == s)
    if (new.page) spacer(sect, page = TRUE)
    v <- list(caption.title = batphoto.fill(set("appendix.title"), list(site.label = B$site.label[rows[1]], site = s)), client = as.character(client)[1], client.contact = as.character(client.contact)[1],
              project.label = if (nzchar(project.label)) project.label else proj, project.code = as.character(project.code)[1], project.manager = as.character(project.manager)[1], site.coordinates = coords(s))
    for (nd in add(sect, blk[["header"]])) fill.text(nd, v)
    spacer(sect, pts = 8)
    for (i in rows) {
      if (i != rows[1]) spacer(sect, page = TRUE)
      for (nd in add(sect, blk[["bat.photos"]])) {
        for (k in kinds) for (t in fa(nd, sprintf(".//w:t[contains(., '{{photo.%s}}')]", k))) {
          h <- pics[[i]]$height[[k]]
          run <- xml2::xml_find_first(xml2::read_xml(paste0(img.head, officer::to_wml(officer::external_img(pics[[i]]$file[[k]], width = w.in, height = h)), "</w:p>")), "//w:r", ns = W)
          xml2::xml_set_attr(xml2::xml_find_first(run, ".//*[local-name()='docPr']"), "descr", paste(lb[[i]][[k]], "photo of", bat(i)))
          xml2::xml_add_sibling(xml2::xml_parent(t), run, .where = "after", .copy = TRUE); xml2::xml_set_text(t, "")
        }
        fill.text(nd, as.list(B[i, c("caption.before", "caption.species", "caption.after")]))
      }
    }
  }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  safe <- function(x) gsub("^\\.+|\\.+$", "", gsub("[^A-Za-z0-9.-]+", ".", x))
  build <- function(ss, base) {
    doc <- officer::read_docx(template)
    bp <- body.parts(doc); xml2::xml_remove(bp$content)
    for (i in seq_along(ss)) add.site(bp$sect, ss[i], i > 1)
    body.xml <- officer::docx_body_xml(doc)
    ids <- xml2::xml_find_all(body.xml, "//*[local-name()='docPr']")
    for (i in seq_along(ids)) xml2::xml_set_attr(ids[[i]], "id", as.character(i))
    n <- 0L                                           # figure numbers run on through the file
    for (it in fa(body.xml, "//w:instrText[contains(., 'SEQ Figure')]")) {
      n <- n + 1L
      xml2::xml_set_text(xml2::xml_find_first(xml2::xml_parent(it), "following::w:r[w:t][1]/w:t", ns = W), as.character(n))
    }
    capture.text.styles(doc, text.styles, W)
    f <- file.path(dir.save, paste0(base, if (isTRUE(word)) ".docx" else ".pdf"))
    if (!sv$save) { sv$out(doc, f); return(character(0)) }
    if (!dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    docx <- if (isTRUE(word)) f else file.path(img.dir, paste0(base, ".docx"))
    print(doc, target = docx)
    out <- if (isTRUE(word)) docx else character(0)
    if (isTRUE(pdf)) out <- c(out, capture.to.pdf(docx, file.path(dir.save, paste0(base, ".pdf")), W))
    out <- out[!is.na(out)]
    for (x in out) cat("Saved:", x, "\n")
    out
  }
  cat(FN, ": ", nrow(B), " bat(s) at ", length(sites), " site(s)\n", sep = "")
  files <- character(0)
  if (isTRUE(separate)) for (s in sites) files <- c(files, build(s, paste0(safe(proj), "_batphotoappendix_", safe(s), "_", stamp)))
  if (isTRUE(collate)) files <- c(files, build(sites, paste0(safe(proj), "_batphotoappendixall_", stamp)))
  invisible(list(captures = B[, setdiff(names(B), c("caption.before", "caption.species", "caption.after"))], no.photos = out.bats, files = files))
  })
}


## ---- internal helpers -------------------------------------------------------

#' The bat.capture and capture.site tabs (internal)
#'
#' From a batz.prep_survey123.capture() workbook (path, list of its tabs, or
#' the newest one in a folder), else from the Survey123 forms in the folder.
#' @keywords internal
#' @noRd
batphoto.read <- function(data, project.name, time.zone, FN) {
  tab <- c(bat.capture = "batcapture", capture.site = "capturesite")
  if (is.character(data) && length(data) == 1 && dir.exists(data)) {
    f <- list.files(data, "\\.xlsx$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    f <- f[!grepl("^~\\$", basename(f)) & !grepl("(^|/)archive(/|$)", tolower(dirname(f)))]
    made <- vapply(f, function(x) all(c("net.list", "bat.capture") %in% tryCatch(readxl::excel_sheets(x), error = function(e) "")), logical(1))
    f <- f[made]; f <- f[order(-as.numeric(file.mtime(f)))]
    if (!length(f)) {
      cat("NOTE: ", FN, " - no batz.prep_survey123.capture() workbook in data: the Survey123 capture forms are read.\n", sep = "")
      utils::capture.output(data <- batz.prep_survey123.capture(project.name = project.name, dir.load = data, save.auto = FALSE, time.zone = time.zone))
    } else { if (length(f) > 1) cat("NOTE: ", FN, " - ", length(f), " capture workbooks in data, the newest is used.\n", sep = ""); data <- f[1] }
  }
  if (is.character(data)) {
    if (length(data) != 1 || !file.exists(data)) stop(FN, ": data not found: ", paste(data, collapse = ", "), call. = FALSE)
    sh <- readxl::excel_sheets(data); cat("Read: ", basename(data), "\n", sep = "")
    data <- stats::setNames(lapply(sh, function(s) if (capture.key(s) %in% tab) as.data.frame(readxl::read_excel(data, s, guess_max = 1e5)) else NULL), sh)
  }
  if (is.data.frame(data)) data <- list(bat.capture = data)
  if (!is.list(data)) stop(FN, ": data must be the workbook of batz.prep_survey123.capture(), a list of its tabs, or a folder.", call. = FALSE)
  out <- lapply(tab, function(k) { i <- which(capture.key(names(data)) == k & vapply(data, is.data.frame, logical(1))); if (length(i)) util_headers.std(as.data.frame(data[[i[1]]])) })
  if (is.null(out$bat.capture)) stop(FN, ": no bat.capture tab in data - pass the workbook of batz.prep_survey123.capture().", call. = FALSE)
  out
}

#' The photo folder of each bat (internal): see Details, "Which bat"
#' @keywords internal
#' @noRd
batphoto.match <- function(B, folders, some.sites, bat) {
  key <- capture.key; nm <- basename(folders); tok <- lapply(strsplit(nm, "[_ ]+"), key)
  up <- lapply(strsplit(gsub("\\\\", "/", folders), "/"), key)
  day <- vapply(nm, function(x) {
    m <- regmatches(x, regexec("([0-9]{1,2})[.-]([0-9]{1,2})[.-]([0-9]{4})", x))[[1]]
    if (length(m)) return(sprintf("%s-%02d-%02d", m[4], as.integer(m[2]), as.integer(m[3])))
    m <- regmatches(x, regexec("([0-9]{4})[.-]?([0-9]{2})[.-]?([0-9]{2})", x))[[1]]
    if (length(m)) paste(m[-1], collapse = "-") else ""
  }, "", USE.NAMES = FALSE)
  cap <- vapply(nm, function(x) { m <- regmatches(x, regexec("cap(ture)?[ _-]*0*([0-9]+)", x, ignore.case = TRUE))[[1]]; if (length(m)) m[3] else "" }, "", USE.NAMES = FALSE)
  codes <- key(c(batz.db("bat.ref.names")$code4, batz.db("bat.ref.names")$code6, batz.db("bat.ref.groups")$code4, B$species.code)); codes <- codes[!is.na(codes) & nzchar(codes)]
  band <- sp <- night <- num <- matrix(FALSE, nrow(B), length(folders)); here <- band; named <- logical(length(folders))
  for (j in seq_along(folders)) {
    here[, j] <- key(B$site) %in% up[[j]] | key(B$site.label) %in% up[[j]]
    band[, j] <- nzchar(key(B$band.number)) & key(B$band.number) %in% tok[[j]]
    sp[, j] <- nzchar(B$species.code) & key(B$species.code) %in% tok[[j]]; named[j] <- any(tok[[j]] %in% codes)
    night[, j] <- nzchar(day[j]) & (B$date.monitoringnight == day[j] | B$date == day[j])
    num[, j] <- nzchar(cap[j]) & B$capture.number == cap[j]
  }
  out <- rep(NA_character_, nrow(B)); left <- rep(TRUE, length(folders))
  give <- function(M) for (j in which(left)) {        # one folder, one bat
    i <- which(M[, j] & is.na(out)); if (length(i) > 1 && any(sp[i, j])) i <- i[sp[i, j]]
    if (length(i) > 1 && any(num[i, j])) i <- i[num[i, j]]
    if (length(i) == 1) { out[i] <<- folders[j]; left[j] <<- FALSE }
  }
  give(here & band)
  other <- outer(!nzchar(key(B$band.number)), rep(TRUE, length(folders)))                # a folder naming another band is not this bat's
  for (j in seq_along(folders)) { b <- key(B$band.number); known <- any(b[nzchar(b)] %in% tok[[j]]); other[, j] <- known & !band[, j] }
  give(here & night & num & sp & !other); give(here & night & num & !other)
  for (j in which(left)) { i <- which(here[, j] & night[, j] & sp[, j] & !other[, j] & is.na(out)); if (length(i) == 1) { out[i] <- folders[j]; left[j] <- FALSE } }
  for (i in which(!is.na(out))) {
    j <- match(out[i], folders)
    d <- c(if (nzchar(day[j]) && !night[i, j]) "date", if (nzchar(cap[j]) && !num[i, j]) "capture number", if (named[j] && !sp[i, j]) "species")
    if (length(d)) cat("NOTE: ", bat(i), " - its photo folder ", nm[j], " has another ", paste(d, collapse = " and "), " (matched by ", if (band[i, j]) "band number" else if (num[i, j]) "night and capture number" else "night and species", ").\n", sep = "")
  }
  lost <- which(left & (!some.sites | colSums(here) > 0))
  if (length(lost)) cat("NOTE: ", length(lost), " photo folder(s) match no bat, not used: ", paste(file.path(basename(dirname(folders[lost])), nm[lost]), collapse = "; "), "\n", sep = "")
  out
}

#' Fill <name> tokens (internal)
#' @keywords internal
#' @noRd
batphoto.fill <- function(txt, v) {
  for (k in names(v)) txt <- gsub(paste0("<\\s*\\$?\\s*", gsub(".", "[._ ]?", k, fixed = TRUE), "\\s*>"), gsub("\\", "\\\\", v[[k]], fixed = TRUE), txt, ignore.case = TRUE)
  trimws(gsub("\\s{2,}", " ", gsub("\\s+([.,;:)])", "\\1", txt)))
}

#' Captions of the bats (internal): $caption, and it in three parts (the scientific name is in italics)
#' @keywords internal
#' @noRd
batphoto.captions <- function(B, txt) {
  ref <- batz.db("bat.ref.names"); low <- function(x) {             # "Big brown bat" -> "big brown bat", names of people and places kept
    keep <- grepl("^(Allen|Antill|Arizona|Brazil|California|Florida|Hawaii|Indiana|Jamaica|Keen|Mexic|Ozark|Pallas|Peter|Rafinesque|Seminole|Townsend|Underwood|Virginia|Yuma)", x)
    ifelse(keep, x, paste0(tolower(substr(x, 1, 1)), substring(x, 2))) }
  word <- function(v, w, what) { o <- unname(w[v]); ifelse(!is.na(o), o, ifelse(nzchar(v), paste(tolower(v), what), "")) }
  do.call(rbind, lapply(seq_len(nrow(B)), function(i) {
    r <- match(tolower(B$species.code[i]), tolower(ref$code4)); if (is.na(r)) r <- match(tolower(B$species.code[i]), tolower(ref$code6))
    sci <- if (is.na(r) || is.na(ref$scientific_name[r]) || !grepl("^[A-Z][a-z]+ [a-z]+$", ref$scientific_name[r])) "" else ref$scientific_name[r]
    net <- B$net[i]; t <- txt
    if (!nzchar(B$time.capture[i])) t <- gsub("\\s+at\\s+<\\s*time[._ ]capture\\s*>", "", t, ignore.case = TRUE)     # a blank value goes with its words
    if (!nzchar(net)) t <- gsub("\\s+in\\s+net\\s+<\\s*net\\s*>", "", t, ignore.case = TRUE)
    if (grepl("^harp", net, ignore.case = TRUE)) { t <- gsub("\\bnet\\s+<\\s*net\\s*>", "<net>", t, ignore.case = TRUE); net <- trimws(sub("^harp( trap)?", "harp trap", net, ignore.case = TRUE)) }
    if (!nzchar(sci)) t <- gsub("<\\s*scientific[._ ]name\\s*>\\s*,?\\s*", "", t, ignore.case = TRUE)
    v <- list(site.label = B$site.label[i], site = B$site[i], capture.number = B$capture.number[i],
              age = word(B$age[i], c(A = "adult", J = "juvenile", S = "subadult", U = "unknown age"), "age"), sex = word(B$sex[i], c(M = "male", F = "female", U = "unknown sex"), "sex"),
              common.name = if (nzchar(sci)) low(ref$common_name[r]) else "bat", species.code = B$species.code[i], date.monitoringnight = B$date.monitoringnight[i],
              time.capture = B$time.capture[i], net = net, band.number = B$band.number[i], comments = B$comments[i])
    mark <- "@@sci@@"; p <- batphoto.fill(t, c(v, list(scientific.name = mark)))
    k <- regexpr(mark, p, fixed = TRUE)
    a <- if (k > 0) substr(p, 1, k - 1) else p; z <- if (k > 0) gsub(mark, sci, substring(p, k + nchar(mark)), fixed = TRUE) else ""
    data.frame(caption = paste0(a, if (k > 0) sci, z), caption.before = a, caption.species = if (k > 0) sci else "", caption.after = z, stringsAsFactors = FALSE)
  }))
}

#' The six photos of a bat, cropped, bordered and labelled (internal)
#'
#' \code{room}: height in inches for the three rows. \code{$cut}: rows were
#' cropped to fit it.
#' @keywords internal
#' @noRd
batphoto.pics <- function(files, labels, w.in, h.min, room, border, label.size, img.dir, center = "bat") {
  px <- 300; kinds <- names(files); w <- round(w.in * px); bad <- character(0)
  im <- lapply(files, function(f) if (is.na(f)) NULL else tryCatch({
    x <- magick::image_read(f)[1]
    x <- if ("image_auto_orient" %in% getNamespaceExports("magick")) magick::image_auto_orient(x) else magick::image_orient(x)
    magick::image_strip(magick::image_resize(magick::image_background(x, "white"), paste0(w, "x")))
  }, error = function(e) { bad <<- c(bad, f); NULL }))
  tall <- vapply(im, function(x) if (is.null(x)) NA_real_ else magick::image_info(x)$height / px, 0)
  row <- rep(1:3, each = 2); h <- vapply(1:3, function(r) { v <- tall[row == r]; if (all(is.na(v))) h.min else min(v, na.rm = TRUE) }, 0)
  cut <- sum(h) > room + 0.01
  if (cut) {                                          # rows 1 and 2 first, down to h.min, then every row
    lim <- function(v, total) { if (sum(v) <= total) return(v); c0 <- stats::uniroot(function(z) sum(pmin(v, z)) - total, c(0, max(v)), tol = 1e-6)$root; pmin(v, c0) }
    h[1:2] <- pmin(h[1:2], pmax(lim(h[1:2], max(room - h[3], 0.1)), h.min))
    if (sum(h) > room) h[3] <- max(room - sum(h[1:2]), h.min)
    if (sum(h) > room) h <- lim(h, room)
  }
  hp <- floor(h * px); out <- stats::setNames(character(6), kinds)
  for (k in seq_along(kinds)) {
    H <- hp[row[k]]; x <- im[[k]]
    x <- if (is.null(x)) magick::image_annotate(magick::image_blank(w, H, "grey85"), paste("No", tolower(labels[k]), "photo"), size = 40, gravity = "center", color = "grey30")
      else magick::image_crop(x, sprintf("%dx%d+0+%d", w, H, batphoto.top(x, H, center)), repage = TRUE)
    bw <- round(border * px / 72)
    if (label.size > 0 && nzchar(labels[k])) x <- magick::image_annotate(x, paste0(" ", labels[k], " "), size = round(label.size * px / 72), gravity = "northwest", location = sprintf("+%d+%d", bw, bw),
                                                                       color = "white", boxcolor = "black", font = "Arial", weight = 700)
    if (bw > 0) x <- magick::image_border(magick::image_crop(x, sprintf("%dx%d+%d+%d", w - 2 * bw, H - 2 * bw, bw, bw), repage = TRUE), "black", sprintf("%dx%d", bw, bw))
    out[k] <- tempfile("bat", img.dir, ".jpg"); magick::image_write(x, out[k], format = "jpeg", quality = 85)
  }
  rm(im, x); invisible(gc(verbose = FALSE))
  list(file = as.list(out), height = as.list(stats::setNames(hp[row] / px, kinds)), cut = cut, bad = bad)
}

#' First row of the crop of a photo to H pixels high, centered on the bat (internal)
#'
#' Rows are scored by sharp, brown detail (fur, membrane; gloves are blue, grey
#' or black, a blurred background has no detail), more for the middle of the photo.
#' @keywords internal
#' @noRd
batphoto.top <- function(x, H, center = "bat") {
  full <- magick::image_info(x)$height; mid <- 0.5
  if (full <= H) return(0)
  if (center == "bat") mid <- tryCatch({
    s <- magick::image_resize(x, "240x"); px <- function(z) { a <- as.integer(magick::image_data(z, "rgb")); storage.mode(a) <- "double"; a }
    gray <- magick::image_convert(s, colorspace = "gray"); sharp <- abs(px(gray)[, , 1] - px(magick::image_blur(gray, 6, 3))[, , 1])
    d <- px(magick::image_blur(s, 3, 1.5)); n <- dim(d)[1]; m <- dim(d)[2]
    hsv <- grDevices::rgb2hsv(as.vector(d[, , 1]), as.vector(d[, , 2]), as.vector(d[, , 3])); hue <- hsv[1, ] * 360
    brown <- ifelse(hue >= 8 & hue <= 52 & hsv[3, ] > 0.15, pmax(0, pmin(hsv[2, ], 0.5) - 0.12), 0) * pmin(hsv[3, ] / 0.4, 1)
    w <- sweep(matrix(brown, n) * pmin(sharp, 40), 2, exp(-0.5 * (seq(-1, 1, length.out = m) / 0.45)^2), "*")
    p <- rowSums(w) * exp(-0.5 * (seq(-1, 1, length.out = n) / 0.38)^2)
    if (mean(w) < 0.02) 0.5 else {
      k <- max(1, round(H / full * n)); cs <- c(0, cumsum(p)); i <- which.max(cs[(k + 1):(n + 1)] - cs[1:(n - k + 1)]); j <- i:(i + k - 1)   # the best place for the crop,
      0.5 + min(max(0.9 * (sum(j * p[j]) / sum(p[j]) / n - 0.5), -0.2), 0.2)                                                              # then its center of weight
    }
  }, error = function(e) 0.5)
  floor(min(max(mid * full - H / 2, 0), full - H))
}
