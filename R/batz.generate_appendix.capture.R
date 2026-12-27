#' Generate capture site appendices (Word/PDF) from the bat capture forms
#'
#' Reads the Survey123 capture-site assessment and net metadata of a project
#' and writes one capture site report ("appendix") per site from a Word
#' template, in the same way as \code{\link{batz.generate_appendix.aru}} does
#' for ARU sites: project information, habitat assessment, site drawing, the
#' table of capture locations, and a setup photo of every net and harp trap.
#'
#' @param data (required) The workbook of \code{\link{batz.prep_survey123.capture}()}
#'   or the capture-site workbook (\code{.xlsx}), a folder
#'   holding it (sub-folders searched, \code{Archive} folders skipped; the
#'   newest workbook with a \code{Capture_Site} tab, one that also has
#'   \code{Net_Metadata} first), or a named list of its tabs. Tabs used:
#'   \code{Capture_Site}, \code{Net_Metadata} (from another workbook in the
#'   folder when the first has none) and, when there, \code{additional_net}.
#'   A folder is also used as \code{photo.dir} when that is \code{NULL}.
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) The
#'   settings: an \code{.xlsx} or named list with a
#'   \code{pltop.generate_appendix.capture} table (e.g. the pooled workbook
#'   from \code{\link{batz.generate_plotopts}}), or that table as a data frame
#'   or \code{.csv}. \code{NULL}, or a table not there: the built-in settings
#'   (Batz_reference_db). See Details, "Settings".
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Keeps
#'   only the records of this \code{$Project} (case and punctuation ignored).
#'   Blank is allowed when the data holds one project. Also the start of the
#'   file names, and the Project Name when \code{project.label} is blank.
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
#' @param client,client.contact (optional, default = \code{""}) Report header
#'   values, used when the data has no column of that name.
#' @param collate (optional, default = \code{TRUE}) Write one file with every site, each
#'   starting on a new page:
#'   \verb{<PROJECT>_captureappendixall_<yyyymmdd_hhmmss>}.
#' @param layout (optional, default = \code{c("project info", "Habitat Assessment", "break", "site drawing", "capture locations", "break", "capture photos")}) The
#'   order of the parts after the header; \code{"break"} or \code{"/n"} starts
#'   a new page. A part not named is left out.
#' @param pdf (optional, default = \code{FALSE}) Write PDF files (Word through the
#'   \pkg{doconv} package, else LibreOffice).
#' @param photo.dir (optional, default = \code{NULL}) Folder of the site photos,
#'   searched with its sub-folders (see Details, "Photos").
#' @param project.code,project.label,project.manager (optional, default = \code{""}) Report
#'   header values, used when the data has no column of that name.
#' @param separate (optional, default = \code{TRUE}) Write one file per site:
#'   \verb{<PROJECT>_captureappendix_<site>_<yyyymmdd_hhmmss>}.
#' @param site.name (optional, default = \code{""}) The \code{$Site} value(s) to report, e.g.
#'   \code{"Lunksoos"}. \code{""}: every site.
#' @param strip.special (optional, default = \code{TRUE}) Simplifies accented letters and
#'   removes other non-ASCII characters in the loaded tabs.
#' @param template (optional, default = \code{NULL}) \code{NULL} = \code{"terrestrial"}
#'   (\code{inst/templates/batz.capture.appendix.terrestrial.template.docx}),
#'   or the path of an edited copy that keeps the \code{\{\{...\}\}} fields.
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
#' @return Invisibly, a list: \code{$sites} (one row per site, every value
#'   written), \code{$capture.locations} (one row per net / harp trap, with
#'   \code{$photo}, \code{$date.photo} and \code{$caption}), \code{$files} and
#'   \code{$layout}.
#'
#' @details
#' \strong{Report values.} One report per \code{$Site} of \code{Capture_Site}.
#' A site trapped on several nights has one record per night; the records are
#' put together: each different answer is listed once.
#' \itemize{
#'   \item Habitat Assessment Date and Assessment date: the first \code{$Date}.
#'     Trapping Nights: every \code{$Date}. Acoustic Nights: the dates with
#'     \code{$Net Acoustics Deployed?} = yes, \code{"none"} when there are none.
#'   \item Site Type and Land Cover: \code{$Land Cover}. Site Label:
#'     \code{$site.label}, else \code{$Site}. Site Coordinates: latitude
#'     (\code{$y}), longitude (\code{$x}) of the first record.
#'   \item Targeted Feature: \code{$targeted.feature}, else the
#'     \code{$Targeted Feature} values of the site's \code{Net_Metadata} rows.
#'   \item Species lists are split on commas, semicolons and "and"; "All
#'     Present" starts with the dominant species. A name one letter off another
#'     (5+ letters) takes the spelling recorded most often (NOTE).
#'   \item Coded answers are shown with their Survey123 labels.
#' }
#'
#' \strong{Capture locations.} One row per \code{Net_Metadata} row of the site,
#' nets first, then harp traps. Latitude is \code{$y} and Longitude \code{$x}.
#' Height is \code{$Net Height}; Net Height (panels) is the number of nets
#' stacked: \code{$Net <letter> Height} of \code{Capture_Site}, else
#' \code{$Net Height} of \code{additional_net} (\code{"-"} for a harp trap).
#' Nights are the nights the net was up: those whose \code{Capture_Site} record
#' has that net filled in (\code{$Net <letter> Height}, \code{Length} or
#' \code{Feature}) or has it in \code{additional_net}. A NOTE lists each net
#' that was not up on every trapping night of its site.
#'
#' \strong{Photos.} A photo belongs to a site when its folder, or one
#' \code{_}-separated part of its file name, is the site name. \code{Site_drawing}
#' files are the site drawing (the latest when there are several, NOTE);
#' \code{Net_A}, \code{Net_A2}, \code{Harp_A} and \code{Harp} in a file name
#' give the net or harp trap. A site's only harp trap with no Harp photo takes a
#' \code{Net_<letter>} photo whose letter is not in \code{Net_Metadata} (NOTE).
#' The caption date is the date the photo was taken (EXIF), else the date in
#' its file name; a NOTE is given when that is not a trapping date. Each photo
#' is as large as fits, up to the size in the settings, and a page's photos are
#' made smaller when they would not fit with their captions.
#'
#' \strong{Settings} (\code{pltop.generate_appendix.capture}). Captions:
#' \code{appendix.title}, \code{site.drawing}, \code{capture.net},
#' \code{capture.harp}, where \code{<Site.label>}, \code{<Site>},
#' \code{<Comments>} (\code{Net_Metadata$Comments}) and, for nets and harp
#' traps, \code{<letter>} and \code{<date>} are filled in. Text:
#' \code{table.title.*}, \code{table.header.*}, \code{table.data.*},
#' \code{table.caption.*} (\code{.font}, \code{.size}, \code{.face}). Footnote:
#' \code{personal}. Photos: \code{photo.width}, \code{photo.height},
#' \code{drawing.width}, \code{drawing.height} (inches),
#' \code{photos.per.page}. A project copy is made with
#' \code{batz.generate_plotopts(functions = "generate_appendix.capture")}.
#'
#' @seealso \code{\link{batz.generate_appendix.aru}}, \code{\link{batz.generate_plotopts}}
#'
#' @examples
#' \dontrun{
#' ## one site, as an example
#' batz.generate_appendix.capture(data = "4data 2026/1Raw", project.name = "KAWW",
#'                                project.code = "MAMM-FE24-078",
#'                                site.name = "Lunksoos", collate = FALSE)
#' ## every site, one file each and one file with all
#' batz.generate_appendix.capture(data = "4data 2026/1Raw", project.name = "KAWW")
#' }
#'
#' @export
batz.generate_appendix.capture <- function(data,
                                           aes.plotopts = batz.util_session.default("pltop", NULL),
                                           project.name = batz.util_session.default("project.name", ""),
                                           save.auto = TRUE,
                                           dir.save = getwd(),
                                           aes.style = "override.value",
                                           client = "",
                                           client.contact = "",
                                           collate = TRUE,
                                           layout = c("project info", "Habitat Assessment", "break",
                                                      "site drawing", "capture locations", "break",
                                                      "capture photos"),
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
  FN <- "batz.generate_appendix.capture"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "print" / "generate <n>"
  for (p in c("officer", "xml2")) if (!requireNamespace(p, quietly = TRUE))
    stop(FN, " needs the '", p, "' package: install.packages(\"", p, "\")", call. = FALSE)
  if (!isTRUE(word) && !isTRUE(pdf)) stop(FN, ": at least one of word and pdf must be TRUE.", call. = FALSE)
  if (!isTRUE(collate) && !isTRUE(separate)) stop(FN, ": at least one of collate and separate must be TRUE.", call. = FALSE)
  key <- capture.key; clean <- capture.clean

  ## --- layout ---------------------------------------------------------------
  blocks <- c("project.info", "habitat.assessment", "site.drawing", "capture.locations", "capture.photos")
  lay.in <- as.character(unlist(layout))
  if (!length(lay.in) || all(is.na(lay.in) | !nzchar(trimws(lay.in)))) lay.in <- capture.layout
  lay <- character(0)
  for (x in lay.in) {
    if (is.na(x) || !nzchar(x)) next
    if (x %in% c("\n", "/n", "\\n") || key(x) == "break") { lay <- c(lay, "break"); next }
    hit <- blocks[key(blocks) == sub("information$", "info", key(x))]
    if (!length(hit)) stop(FN, ': unknown layout item "', x, '" - use any of: ', paste0('"', blocks, '"', collapse = ", "),
                           ', "break" (or "/n").', call. = FALSE)
    lay <- c(lay, hit)
  }
  lay <- lay[!(lay == "break" & c(TRUE, utils::head(lay, -1) == "break"))]        # no break first or next to another
  while (length(lay) && utils::tail(lay, 1) == "break") lay <- utils::head(lay, -1)
  cat(FN, " layout: header, ", paste(lay, collapse = ", "), "\n", sep = "")

  ## --- settings: the pltop.generate_appendix.capture table -------------------
  po <- plotutil_read_plotopts(aes.plotopts, FN)
  if (is.null(po)) po <- batz.db(paste0("plotopts.", FN))
  names(po) <- tolower(trimws(names(po)))
  if (!all(c("parameter", "default.value") %in% names(po)))
    stop(FN, ": the pltop.generate_appendix.capture table needs the columns parameter and default.value.", call. = FALSE)
  po.val <- clean(po$default.value)
  st.col <- plotutil_aes_style_col(po, tolower(aes.style))
  if (is.na(st.col)) st.col <- names(po)[key(names(po)) == key(project.name) & nzchar(key(project.name))][1]   # a project copy's column
  if (!is.na(st.col)) { o <- clean(po[[st.col]]); po.val[nzchar(o)] <- o[nzchar(o)] }
  built <- batz.db(paste0("plotopts.", FN))         # a parameter the given table lacks takes the built-in value
  set <- function(param, default = "") {
    i <- match(key(param), key(po$parameter)); j <- match(key(param), key(built$parameter))
    if (!is.na(i) && nzchar(po.val[i])) po.val[i] else if (!is.na(j) && nzchar(built$default.value[j])) built$default.value[j] else default
  }
  set.num <- function(param, default) {
    v <- suppressWarnings(as.numeric(set(param, default)))
    if (is.na(v) || v <= 0) stop(FN, ": pltop.generate_appendix.capture ", param, " must be a number greater than 0.", call. = FALSE)
    v
  }
  photo.width <- set.num("photo.width", 6.3); photo.height <- set.num("photo.height", 4.1)
  drawing.width <- set.num("drawing.width", 6.3); drawing.height <- set.num("drawing.height", 4.1)
  per.page <- max(1, floor(set.num("photos.per.page", 2)))
  text.style <- function(what, size, face) list(font = set(paste0("table.", what, ".font"), "Arial"),
                                               size = set.num(paste0("table.", what, ".size"), size),
                                               face = tolower(set(paste0("table.", what, ".face"), face)))
  text.styles <- list(BatzHeading = text.style("title", 12, "bold"), BatzLabel = text.style("header", 10, "bold"),
                      BatzData = text.style("data", 10, "plain"), Caption = text.style("caption", 10, "plain"))

  if (is.null(template)) template <- "terrestrial"
  if (!grepl("\\.docx$", template, ignore.case = TRUE)) {
    tname <- paste0("batz.capture.appendix.", tolower(template), ".template.docx")
    template <- system.file("templates", tname, package = "Batz")
    if (!nzchar(template)) stop(FN, ": no built-in template ", tname, " - pass template = path to a .docx.", call. = FALSE)
  }
  if (!file.exists(template)) stop(FN, ": template not found: ", template, call. = FALSE)

  ## --- 1. the Capture_Site, Net_Metadata and additional_net tabs ----------------
  if (is.null(photo.dir) && is.character(data) && length(data) == 1 && dir.exists(data)) photo.dir <- data
  tabs <- capture.read.tabs(data, FN)
  tabs <- lapply(tabs, function(d) if (is.null(d)) NULL else special.strip(d, strip.special)$df)
  cs <- tabs$capture.site; nm <- tabs$net.metadata; an <- tabs$additional.net
  g <- capture.get
  cs$.project <- g(cs, c("project.name", "Project")); o <- g(cs, "Specify Other Project")
  use <- tolower(cs$.project) %in% c("", "other") & nzchar(o); cs$.project[use] <- o[use]
  nm$.project <- g(nm, c("project_other_collated", "project.name", "Project"))
  projects <- unique(cs$.project[nzchar(cs$.project)])
  if (nzchar(trimws(project.name))) {
    cs <- cs[key(cs$.project) == key(project.name), , drop = FALSE]
    nm <- nm[key(nm$.project) == key(project.name) | !nzchar(nm$.project), , drop = FALSE]
    if (!nrow(cs)) stop(FN, ": no Capture_Site records for project.name = \"", project.name, "\" (projects: ",
                        paste(projects, collapse = ", "), ").", call. = FALSE)
    proj <- project.name
  } else {
    if (length(projects) > 1) stop(FN, ": the data holds more than one project (", paste(projects, collapse = ", "),
                                   ") - set project.name.", call. = FALSE)
    proj <- if (length(projects)) projects else "project"
  }
  cs$.site <- g(cs, c("site.name", "Site")); nm$.site <- g(nm, "Site")
  cs$.date <- capture.date(g(cs, "Date", raw = TRUE), time.zone)
  cs <- cs[nzchar(cs$.site), , drop = FALSE]
  cs <- cs[order(cs$.date), , drop = FALSE]
  sites <- sort(unique(cs$.site))
  want <- clean(unlist(site.name)); want <- want[nzchar(want)]
  if (length(want)) {
    bad <- want[!key(want) %in% key(sites)]
    if (length(bad)) stop(FN, ": site.name not in Capture_Site: ", paste(bad, collapse = ", "), " (sites: ",
                          paste(sites, collapse = ", "), ").", call. = FALSE)
    sites <- sites[key(sites) %in% key(want)]
  }

  ## --- 2. values --------------------------------------------------------------
  choices <- survey123.ref.choices()
  label <- function(x, list.name) {                # coded answers -> Survey123 labels, "; "-free comma list
    ch <- choices[choices$list.name == list.name, ]
    vapply(clean(x), function(v) {
      p <- trimws(strsplit(v, ",")[[1]]); p <- p[nzchar(p)]
      if (!length(p)) return("")
      i <- match(key(p), key(ch$name))
      paste(ifelse(is.na(i), gsub("_", " ", p), ch$label[i]), collapse = ", ")
    }, character(1), USE.NAMES = FALSE)
  }
  fmt.d <- function(d) { d <- d[!is.na(d)]; lt <- as.POSIXlt(d); if (length(d)) sprintf("%d/%d/%d", lt$mon + 1, lt$mday, lt$year + 1900) else character(0) }
  fmt.m <- function(x) { v <- suppressWarnings(as.numeric(x)); ifelse(is.na(v), clean(x), paste(format(v, drop0trailing = TRUE, trim = TRUE), "m")) }
  num6 <- function(x) { v <- suppressWarnings(as.numeric(x)); ifelse(is.na(v), "", sprintf("%.6f", v)) }
  uniq <- function(x, sep = "; ") { x <- clean(x); x <- x[nzchar(x)]; paste(x[!duplicated(tolower(x))], collapse = sep) }
  items <- function(x) { x <- trimws(unlist(strsplit(clean(x), "\\s*[,;]\\s*|\\s+and\\s+"))); x[nzchar(x)] }
  ## species spelled one letter off another name take the spelling recorded most often (as in batz.generate_appendix.aru)
  sp.col <- list(dom = "Dominant Tree Species", all = "Other Tree Species Present",
                 udom = "Dominant Understory Species", uall = c("Other Understory Species Present", "All Understory Species"))
  vocab <- unlist(lapply(sp.col, function(h) items(g(tabs$capture.site, h))))
  vocab.n <- table(tolower(vocab)); merged <- character(0)
  fix.sp <- function(sp) {
    if (nchar(sp) < 5) return(sp)
    cand <- unique(vocab[nchar(vocab) >= 5 & as.vector(utils::adist(tolower(sp), tolower(vocab))) <= 1])
    cand <- cand[!duplicated(tolower(cand))]
    if (!length(cand)) return(sp)
    n <- as.numeric(vocab.n[tolower(cand)]); best <- cand[which.max(n)]
    if (tolower(best) == tolower(sp) || max(n) <= as.numeric(vocab.n[tolower(sp)])) return(sp)
    merged <<- unique(c(merged, paste0(sp, " -> ", best)))
    best
  }
  species <- function(...) uniq(vapply(items(unlist(list(...))), fix.sp, character(1), USE.NAMES = FALSE), ", ")
  first <- function(h, header, arg) { v <- g(h, header); v <- v[nzchar(v)]; if (length(v)) v[1] else as.character(arg)[1] }
  fill.tokens <- function(txt, v) {                 # <Site.label>, <Comments>, ... -> values
    for (k in names(v)) txt <- gsub(paste0("<\\s*\\$?\\s*", gsub(".", "[._ ]?", k, fixed = TRUE), "\\s*>"),
                                    gsub("\\", "\\\\", v[[k]], fixed = TRUE), txt, ignore.case = TRUE)
    trimws(gsub("\\s{2,}", " ", gsub("\\s+([.,;:])", "\\1", txt)))
  }

  photos <- capture.photo.files(photo.dir, FN)
  img.dir <- tempfile("capture.appendix.img"); dir.create(img.dir)
  site.values <- list(); site.nets <- list()
  for (s in sites) {
    h <- cs[key(cs$.site) == key(s), , drop = FALSE]
    n <- nm[key(nm$.site) == key(s), , drop = FALSE]
    slab <- first(h, c("site.label", "Site Label"), s)
    ac <- tolower(g(h, "Net Acoustics Deployed?")) %in% c("yes", "y", "true")
    nights <- unique(h$.date[!is.na(h$.date)])

    ## nets and harp traps, one row each
    net <- g(n, "Net")
    is.harp <- grepl("harp", net, ignore.case = TRUE)
    letter <- trimws(gsub("[_ -]+", " ", gsub("(harp( ?trap)?|net)", "", gsub("_", " ", net), ignore.case = TRUE)))
    site.add <- if (is.null(an)) NULL else an[g(an, "ParentGlobalID") %in% g(h, "GlobalID"), , drop = FALSE]
    panels <- vapply(seq_along(net), function(i) {  # nets stacked: Capture_Site "Net <letter> Height", else additional_net
      if (is.harp[i]) return("-")
      v <- g(h, paste("Net", letter[i], "Height"))
      if (!any(nzchar(v)) && !is.null(site.add)) v <- g(site.add, "Net Height")[key(g(site.add, "Net Name")) %in% key(c(net[i], letter[i]))]
      uniq(v)
    }, character(1))
    ## nights each net was up: the nightly Capture_Site records with that net filled in, or with it in additional_net
    net.nights <- lapply(seq_along(net), function(i) {
      up <- vapply(seq_len(nrow(h)), function(k) {
        ad <- if (is.null(site.add)) character(0) else g(site.add, "Net Name")[g(site.add, "ParentGlobalID") == g(h, "GlobalID")[k]]
        form <- function(l) c(g(h, paste("Net", l, "Height"))[k], g(h, paste("Net", l, "Length"))[k], g(h, paste("Net", l, "Feature"))[k])
        if (any(key(ad) %in% key(c(net[i], if (!is.harp[i]) letter[i], if (!is.harp[i]) paste("Net", letter[i]))))) return(TRUE)
        if (!is.harp[i]) return(any(nzchar(form(letter[i]))))
        ## a harp trap entered as one of the form's nets A - D
        sum(is.harp) == 1 && any(grepl("harp", c(ad, unlist(lapply(LETTERS[1:4], form))), ignore.case = TRUE))
      }, logical(1))
      sort(unique(h$.date[up & !is.na(h$.date)]))
    })
    nets <- data.frame(site = rep(s, length(net)), capture.site = trimws(paste(ifelse(is.harp, "Harp", "Net"), letter)), net.letter = letter,
                       type = ifelse(is.harp, "harp", "net"), net.length = fmt.m(g(n, "Net Length")), net.panels = panels,
                       net.height = fmt.m(g(n, "Net Height")), net.latitude = num6(g(n, c("Y", "Latitude"))),
                       net.longitude = num6(g(n, c("X", "Longitude"))), net.feature = g(n, "Targeted Feature"),
                       net.nights = vapply(net.nights, function(d) paste(sub("/[0-9]{4}$", "", fmt.d(d)), collapse = ", "), character(1)),
                       comments = g(n, "Comments"), stringsAsFactors = FALSE)
    nets <- nets[order(nets$type == "harp", nets$net.letter), , drop = FALSE]
    rownames(nets) <- NULL
    part <- which(nets$net.nights != paste(sub("/[0-9]{4}$", "", fmt.d(nights)), collapse = ", "))
    for (i in part) cat("NOTE: ", s, " - ", nets$capture.site[i], if (nzchar(nets$net.nights[i])) paste0(" was not up every trapping night: ", nets$net.nights[i])
                        else " is in no nightly Capture_Site record - its nights are left blank", ".\n", sep = "")
    if (!nrow(nets)) cat("NOTE: ", s, " - no Net_Metadata rows: no capture locations or photos.\n", sep = "")

    ## photos: folder (or a file-name part) named after the site
    mine <- capture.photo.site(photos, s)
    if (!length(mine) && length(photos)) cat("NOTE: ", s, " - no photo file or folder named after the site was found.\n", sep = "")
    nets$photo <- capture.photo.match(mine, nets, s)
    nets$date.photo <- vapply(nets$photo, function(f) {
      d <- if (is.na(f)) NULL else capture.photo.date(f)
      if (is.null(d) || is.na(d)) return("")
      if (!d %in% as.numeric(nights)) cat("NOTE: ", s, " - ", basename(f), " was taken on ", fmt.d(as.Date(d, origin = "1970-01-01")),
                                         ", not a trapping date of the site.\n", sep = "")
      fmt.d(as.Date(d, origin = "1970-01-01"))
    }, character(1), USE.NAMES = FALSE)
    drw <- mine[grepl("site[ _-]*drawing", basename(mine), ignore.case = TRUE)]
    if (length(drw) > 1) {                           # the latest drawing
      drw <- drw[order(vapply(drw, function(f) capture.photo.stamp(f), character(1)), basename(drw))]
      cat("NOTE: ", s, " - ", length(drw), " site drawings, the latest is used: ", basename(utils::tail(drw, 1)), "\n", sep = "")
    }
    tok <- list(site.label = slab, site = s,
                comments = { i <- nzchar(nets$comments); paste(paste0(nets$capture.site[i], ": ", nets$comments[i])[any(i)], collapse = "; ") })
    nets$caption <- vapply(seq_len(nrow(nets)), function(i) fill.tokens(
      if (nets$type[i] == "harp") set("capture.harp")
      else set("capture.net"),
      list(site.label = slab, site = s, letter = nets$net.letter[i], date = if (nzchar(nets$date.photo[i])) nets$date.photo[i] else "(no photo date)",
           comments = nets$comments[i])), character(1))
    site.nets[[s]] <- nets
    site.values[[s]] <- list(
      site = s, site.label = slab,
      client = first(h, "client", client), client.contact = first(h, "client.contact", client.contact),
      project.label = { v <- first(h, "project.label", project.label); if (nzchar(v)) v else proj },
      project.code = first(h, "project.code", project.code), project.manager = first(h, "project.manager", project.manager),
      biologist.permitted = uniq(g(h, "Name of Permitted Biologist")), permit.federal = uniq(g(h, "Federal Permit Number")),
      permit.other = uniq(g(h, "Specify Other Permit Number")), personnel.bri = uniq(items(g(h, "Personnel")), ", "),
      personnel.other = uniq(items(g(h, "List Other Personnel")), ", "),
      date.habitat.assessment = if (length(nights)) fmt.d(min(nights)) else "",
      nights.trapping = paste(fmt.d(nights), collapse = "; "),
      nights.acoustic = { d <- fmt.d(unique(h$.date[ac])); if (length(d)) paste(d, collapse = "; ") else "none" },
      survey.type = uniq(label(g(h, c("Type_sampling_collated", "Type of Sampling")), "survey_type")),
      site.type = uniq(label(g(h, "Land Cover"), "land_cover")), landowner.info = uniq(g(h, "Landowner Information")),
      county = uniq(g(h, "County")), state = uniq(label(g(h, "State"), "state")),
      coordinates = { xy <- c(num6(g(h, c("Y", "Latitude"))[1]), num6(g(h, c("X", "Longitude"))[1])); paste(xy[nzchar(xy)], collapse = ", ") },
      hab.assessment.date = if (length(nights)) fmt.d(min(nights)) else "",
      site.description_basic = uniq(g(h, "Basic Overall Site Description")),
      targeted.feature = { v <- uniq(g(h, "targeted.feature")); if (nzchar(v)) v else uniq(nets$net.feature) },
      roosting.habitat_bats = uniq(unlist(strsplit(label(g(h, c("Bat_roost_hab_collated", "Bat Roost Habitat")), "roost_habitat"), ", ")), ", "),
      water.resources_site = uniq(label(g(h, "Water Resources"), "water_resources")),
      water.resources_type = uniq(label(g(h, c("Water Body Type of Nearest Water", "Water Body Type of Nearest")), "water_type")),
      tree.species.dominant = species(g(h, sp.col$dom)), tree.species.all = species(g(h, sp.col$dom), g(h, sp.col$all)),
      understory.species.dominant = species(g(h, sp.col$udom)), understory.species.all = species(g(h, sp.col$udom), g(h, sp.col$uall)),
      tree.dbh.stand = uniq(label(g(h, "DBH of Surrounding Stand"), "dbh_stand")), tree.stand.age = uniq(label(g(h, "Stand Age"), "age_stand")),
      understory.clutter = uniq(label(g(h, "Understory Clutter"), "understory")), landcover = uniq(label(g(h, "Land Cover"), "land_cover")),
      caption.title = fill.tokens(set("appendix.title"), tok),
      caption.site.drawing = fill.tokens(set("site.drawing"), tok),
      drawing.file = if (length(drw)) utils::tail(drw, 1) else NA_character_)
  }
  if (length(merged)) cat("NOTE: species spellings corrected to the spelling recorded most often: ", paste(merged, collapse = "; "), "\n", sep = "")

  ## --- 3. the Word file -------------------------------------------------------
  W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  fa <- function(nd, xp) xml2::xml_find_all(nd, xp, ns = W)
  fill.text <- function(nd, vals) for (t in fa(nd, ".//w:t[contains(., '{{')]")) {
    txt <- xml2::xml_text(t)
    for (k in names(vals)) txt <- gsub(paste0("{{", k, "}}"), vals[[k]], txt, fixed = TRUE)
    xml2::xml_set_text(t, gsub("\\{\\{[^}]*\\}\\}", "", txt)); xml2::xml_set_attr(t, "xml:space", "preserve")
  }
  img.head <- paste0('<w:p xmlns:w="', W, '" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ',
                     'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture" ',
                     'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">')
  fill.image <- function(nd, ph, file, w.max, h.max, none) {     # the image as large as fits w.max x h.max, else a message
    im <- if (is.na(file)) NULL else capture.photo.prep(file, img.dir)
    if (is.null(im)) return(fill.text(nd, stats::setNames(list(if (is.na(file)) none else paste("Photo could not be read:", basename(file))), ph)))
    k <- min(w.max / im$width, h.max / im$height)
    wml <- officer::to_wml(officer::external_img(im$path, width = im$width * k, height = im$height * k))
    run <- xml2::xml_find_first(xml2::read_xml(paste0(img.head, wml, "</w:p>")), "//w:r", ns = W)
    t <- fa(nd, sprintf(".//w:t[contains(., '{{%s}}')]", ph))[[1]]
    xml2::xml_add_sibling(xml2::xml_parent(t), run, .where = "after", .copy = TRUE); xml2::xml_set_text(t, "")
  }
  body.parts <- function(doc) {
    kids <- xml2::xml_children(xml2::xml_find_first(officer::docx_body_xml(doc), "/w:document/w:body", ns = W))
    list(sect = kids[xml2::xml_name(kids) == "sectPr"][[1]], content = kids[xml2::xml_name(kids) != "sectPr"])
  }
  node.text <- function(nd) paste(xml2::xml_text(fa(nd, ".//w:t")), collapse = "")
  blk <- local({
    ct <- body.parts(officer::read_docx(template))$content
    m <- vapply(ct, function(nd) { x <- trimws(node.text(nd)); if (grepl("^\\{\\{block:[^}]+\\}\\}$", x)) sub("^\\{\\{block:(.*)\\}\\}$", "\\1", x) else NA_character_ }, "")
    if (is.na(m[1])) stop(FN, ": the template has no {{block:...}} markers.", call. = FALSE)
    lapply(split(seq_along(ct), factor(cumsum(!is.na(m)), labels = m[!is.na(m)])), function(i) ct[i[-1]])
  })
  gone <- setdiff(c("header", lay[lay != "break"]), names(blk))
  if (length(gone)) cat("NOTE: ", FN, " - not in the template, left out: ", paste(gone, collapse = ", "), "\n", sep = "")
  spacer <- function(sect, page = FALSE, pts = 1) {   # a small empty paragraph, page = TRUE: starts a new page
    p <- xml2::xml_add_sibling(sect, "w:p", .where = "before")
    pp <- xml2::xml_add_child(p, "w:pPr")
    if (page) xml2::xml_add_child(pp, "w:pageBreakBefore")
    xml2::xml_set_attrs(xml2::xml_add_child(pp, "w:spacing"), c("w:before" = "0", "w:after" = "0", "w:line" = as.character(pts * 20), "w:lineRule" = "exact"))
    p
  }
  add <- function(sect, nodes) lapply(nodes, function(nd) xml2::xml_add_sibling(sect, nd, .where = "before", .copy = TRUE))
  add.site <- function(sect, s, new.page) {
    v <- site.values[[s]]; nets <- site.nets[[s]]; brk <- new.page
    for (b in c("header", lay)) {
      if (b == "break") { brk <- TRUE; next }
      nodes <- blk[[b]]
      if (is.null(nodes) || (b == "capture.photos" && !nrow(nets))) next
      if (b == "capture.photos") {
        ## photo height: the setting, or less when the page's photos and captions would not fit
        cap.lines <- ceiling(nchar(paste0("Figure 00: ", nets$caption)) * text.styles$Caption$size * 0.5 / (6.5 * 72))
        for (i in seq_len(nrow(nets))) {
          pg <- which((seq_len(nrow(nets)) - 1) %/% per.page == (i - 1) %/% per.page)
          fit <- (8.9 - sum(cap.lines[pg] * text.styles$Caption$size * 1.2 / 72 + 0.2)) / per.page
          top <- (i - 1) %% per.page == 0
          spacer(sect, page = top && (brk || i > 1), pts = if (top) 1 else 10)
          nn <- add(sect, nodes)
          for (nd in nn) {
            if (length(fa(nd, ".//w:t[contains(., '{{photo.capture}}')]")))
              fill.image(nd, "photo.capture", nets$photo[i], photo.width, min(photo.height, fit),
                         if (is.null(photo.dir)) "No photo folder given (photo.dir)" else "No photo found")
            fill.text(nd, list(caption.capture = nets$caption[i]))
          }
        }
        brk <- FALSE; next
      }
      if (brk) spacer(sect, page = TRUE)
      brk <- FALSE
      for (nd in add(sect, nodes)) {
        if (length(fa(nd, ".//w:t[contains(., '{{photo.site.drawing}}')]")))
          fill.image(nd, "photo.site.drawing", v$drawing.file, drawing.width, drawing.height,
                     if (is.null(photo.dir)) "No photo folder given (photo.dir)" else "No site drawing found")
        tr <- fa(nd, ".//w:tr[.//w:t[contains(., '{{capture.site}}')]]")
        if (length(tr)) {
          rows <- if (nrow(nets)) nets else data.frame(capture.site = "None")
          for (i in seq_len(nrow(rows))) fill.text(xml2::xml_add_sibling(tr[[1]], tr[[1]], .where = "before", .copy = TRUE), as.list(rows[i, , drop = FALSE]))
          xml2::xml_remove(tr[[1]])
        }
        fill.text(nd, v)
      }
    }
    last <- xml2::xml_find_first(sect, "preceding-sibling::*[1]")
    if (xml2::xml_name(last) == "tbl") spacer(sect)
  }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  safe <- function(x) gsub("^\\.+|\\.+$", "", gsub("[^A-Za-z0-9.-]+", ".", x))
  build <- function(ss, base) {
    doc <- officer::read_docx(template)
    bp <- body.parts(doc); xml2::xml_remove(bp$content)
    for (i in seq_along(ss)) add.site(bp$sect, ss[i], i > 1)
    body.xml <- officer::docx_body_xml(doc)
    ## each site has its own copy of the personnel footnote
    fx <- doc$footnotes$get()
    fill.text(fx, list(footnote.personnel = set("personal", "")))
    refs <- fa(body.xml, "//w:footnoteReference")
    for (i in seq_along(refs)[-1]) {
      src <- xml2::xml_find_first(fx, sprintf("//w:footnote[@w:id='%s']", xml2::xml_attr(refs[[i]], "id")), ns = W)
      cp <- xml2::xml_add_sibling(src, src, .where = "after", .copy = TRUE)
      xml2::xml_set_attr(cp, "w:id", as.character(100 + i)); xml2::xml_set_attr(refs[[i]], "w:id", as.character(100 + i))
    }
    if (!length(refs)) xml2::xml_remove(fa(fx, "//w:footnote[@w:id > 0]"))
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
  files <- character(0)
  if (isTRUE(separate)) for (s in sites) files <- c(files, build(s, paste0(safe(proj), "_captureappendix_", safe(s), "_", stamp)))
  if (isTRUE(collate)) files <- c(files, build(sites, paste0(safe(proj), "_captureappendixall_", stamp)))
  unlink(img.dir, recursive = TRUE)
  invisible(list(sites = do.call(rbind, lapply(site.values, function(v) as.data.frame(v, stringsAsFactors = FALSE))),
                 capture.locations = do.call(rbind, unname(site.nets)), files = files, layout = lay))
  })
}


## ---- internal helpers -------------------------------------------------------

#' @keywords internal
#' @noRd
capture.key <- function(x) tolower(gsub("[^A-Za-z0-9]+", "", as.character(x)))

#' @keywords internal
#' @noRd
capture.clean <- function(x) { x <- trimws(as.character(x)); x[is.na(x) | tolower(x) %in% c("na", "n/a")] <- ""; x }

#' A column by header (internal): the first of `headers` in df, ignoring case and punctuation; blanks when absent
#' @keywords internal
#' @noRd
capture.get <- function(df, headers, raw = FALSE) {
  i <- match(capture.key(headers), capture.key(names(df))); i <- i[!is.na(i)]
  if (!length(i)) return(rep(if (raw) NA else "", if (is.null(df)) 0 else nrow(df)))
  if (raw) df[[i[1]]] else capture.clean(df[[i[1]]])
}

#' @keywords internal
#' @noRd
capture.date <- function(x, tz) {
  if (inherits(x, "POSIXct")) return(as.Date(format(x, tz = tz, "%Y-%m-%d")))
  sitevisit.to.date(x)
}

#' Find and read the capture forms (internal)
#'
#' The Capture_Site, Net_Metadata and additional_net tabs of a workbook, a
#' named list of data frames, or a folder (the newest workbook with a
#' Capture_Site tab; Net_Metadata from it, else from another workbook there).
#' @keywords internal
#' @noRd
capture.read.tabs <- function(data, FN) {
  rx <- c(capture.site = "^capturesite", net.metadata = "^netmetadata", additional.net = "^additionalnet")
  if (is.list(data) && !is.data.frame(data)) {
    flat <- data[vapply(data, is.data.frame, logical(1))]
    out <- lapply(rx, function(r) { i <- grep(r, capture.key(names(flat))); if (length(i)) as.data.frame(flat[[i[1]]], check.names = FALSE) })
  } else {
    if (!is.character(data) || !length(data) || !all(file.exists(data)))
      stop(FN, ": data must be a capture-site workbook (.xlsx), a folder holding it, or a named list of its tabs.", call. = FALSE)
    fs <- unlist(lapply(data, function(d) if (dir.exists(d)) list.files(d, "\\.xlsx$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE) else d))
    fs <- fs[!grepl("^~\\$", basename(fs)) & !grepl("(^|/)archive(/|$)", tolower(dirname(fs)))]
    sh <- lapply(fs, function(f) tryCatch(readxl::excel_sheets(f), error = function(e) character(0)))
    has <- function(r) vapply(sh, function(x) any(grepl(r, capture.key(x))), logical(1))
    main <- which(has(rx[["capture.site"]]))
    main <- main[order(-has(rx[["net.metadata"]])[main], -as.numeric(file.mtime(fs[main])))]
    if (!length(main)) stop(FN, ": no workbook with a Capture_Site tab in data.", call. = FALSE)
    if (length(main) > 1) cat("NOTE: ", FN, " - ", length(main), " workbooks have a Capture_Site tab: ", basename(fs[main[1]]), " used.\n", sep = "")
    out <- lapply(rx, function(r) {
      k <- c(main[1], setdiff(which(has(r)), main[1])); k <- k[has(r)[k]]
      if (!length(k)) return(NULL)
      tab <- grep(r, capture.key(sh[[k[1]]]))[1]
      cat("Read: ", basename(fs[k[1]]), ", tab ", sh[[k[1]]][tab], "\n", sep = "")
      as.data.frame(readxl::read_excel(fs[k[1]], sheet = tab, .name_repair = "minimal", guess_max = 1e5), check.names = FALSE)
    })
    names(out) <- names(rx)
  }
  out <- stats::setNames(lapply(names(out), function(t) s123.capture.unprep(out[[t]], t)), names(out))     # a batz.prep_survey123.capture() workbook
  for (t in c("capture.site", "net.metadata")) if (is.null(out[[t]]))
    stop(FN, ": no ", if (t == "capture.site") "Capture_Site" else "Net_Metadata", " tab in data.", call. = FALSE)
  out <- lapply(out, function(d) if (is.null(d)) NULL else d[, !duplicated(capture.key(names(d))) & nzchar(capture.key(names(d))), drop = FALSE])
  out
}

#' @keywords internal
#' @noRd
capture.photo.files <- function(photo.dir, FN) {
  if (is.null(photo.dir)) return(character(0))
  if (!dir.exists(photo.dir)) stop(FN, ": photo.dir not found: ", photo.dir, call. = FALSE)
  f <- list.files(photo.dir, "\\.(jpe?g|png|heic|heif|tiff?)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  f[!grepl("(^|/)archive(/|$)", tolower(dirname(f)))]
}

#' A site's photos (internal): in a folder named after the site, or the site name in the file name
#' @keywords internal
#' @noRd
capture.photo.site <- function(files, site) {
  k <- capture.key(site)
  files <- files[capture.key(basename(dirname(files))) == k |
                   vapply(strsplit(basename(files), "_"), function(p) k %in% capture.key(p), logical(1))]
  files[grepl("site[ _-]*drawing|net|harp", basename(files), ignore.case = TRUE)]     # no bat photos
}

#' The photo of each net / harp trap (internal), from the file name (Net_A, Harp_A, Harp)
#' @keywords internal
#' @noRd
capture.photo.match <- function(files, nets, site) {
  b <- tools::file_path_sans_ext(basename(files))
  end <- "([_ .-]|$)"
  at <- function(what, letter) grepl(paste0("(^|[_ -])", what, if (nzchar(letter)) paste0("[_ -]*", letter), end), b, ignore.case = TRUE)
  out <- rep(NA_character_, nrow(nets))
  for (i in seq_len(nrow(nets))) {
    hit <- which(at(nets$type[i], nets$net.letter[i]))
    if (!length(hit) && nets$type[i] == "harp" && sum(nets$type == "harp") == 1) {
      hit <- which(at("harp", ""))
      ## a harp trap photographed under the form's next net letter (Net_D with no net D in Net_Metadata)
      if (!length(hit)) {
        used <- Reduce(`|`, lapply(nets$net.letter[nets$type == "net"], function(l) at("net", l)), rep(FALSE, length(b)))
        hit <- which(grepl("(^|[_ -])net[_ -]*[a-z][0-9]*([_ .-]|$)", b, ignore.case = TRUE) & !used)
        if (length(hit)) cat("NOTE: ", site, " - no Harp photo; ", basename(files[hit[1]]), " is used for ", nets$capture.site[i],
                             " (Net_Metadata has no such net).\n", sep = "")
      }
    }
    if (!length(hit)) { cat("NOTE: ", site, " - no photo found for ", nets$capture.site[i], ".\n", sep = ""); next }
    if (length(hit) > 1) cat("NOTE: ", site, " - ", length(hit), " photos for ", nets$capture.site[i], ", the first is used: ", basename(files[hit[1]]), "\n", sep = "")
    out[i] <- files[hit[1]]
  }
  out
}

#' yyyymmddhhmmss from the end of a file name (-20260721-200326, _260721200413), "" when none (internal)
#' @keywords internal
#' @noRd
capture.photo.stamp <- function(f) {
  m <- regmatches(basename(f), regexec("(20)?([0-9]{6})[-_]?([0-9]{6})\\.[A-Za-z]+$", basename(f)))[[1]]
  if (length(m)) paste0("20", m[3], m[4]) else ""
}

#' Date a photo was taken (internal): its EXIF date, else the date in its file name
#' @keywords internal
#' @noRd
capture.photo.date <- function(f) {
  d <- NA_character_
  if (requireNamespace("magick", quietly = TRUE)) d <- tryCatch({
    a <- magick::image_attributes(magick::image_read(f))
    v <- a$value[match(c("exif:DateTimeOriginal", "exif:DateTime"), a$property)]; substr(v[!is.na(v)][1], 1, 10)
  }, error = function(e) NA_character_)
  d <- as.Date(d, format = "%Y:%m:%d")
  if (is.na(d)) d <- as.Date(substr(capture.photo.stamp(f), 1, 8), format = "%Y%m%d")
  as.numeric(d)
}

#' A photo made ready for Word (internal): upright JPEG, at most 1600 px; NULL when unreadable
#' @keywords internal
#' @noRd
capture.photo.prep <- function(f, img.dir) {
  if (!requireNamespace("magick", quietly = TRUE)) stop("batz.generate_appendix.capture needs the 'magick' package for photos.", call. = FALSE)
  tryCatch({
    im <- magick::image_read(f)
    im <- if ("image_auto_orient" %in% getNamespaceExports("magick")) magick::image_auto_orient(im) else magick::image_orient(im)
    im <- magick::image_resize(im, "1600x1600>")
    o <- tempfile("photo", img.dir, ".jpg")
    magick::image_write(magick::image_background(im, "white"), o, format = "jpeg", quality = 85)
    i <- magick::image_info(im); rm(im); invisible(gc(verbose = FALSE))
    list(path = o, width = i$width, height = i$height)
  }, error = function(e) NULL)
}

#' Write the text settings into the template's styles (internal)
#' @keywords internal
#' @noRd
capture.text.styles <- function(doc, text.styles, W) {
  f <- file.path(doc$package_dir, "word", "styles.xml"); sx <- xml2::read_xml(f)
  for (id in names(text.styles)) {
    st <- xml2::xml_find_first(sx, sprintf("//w:style[@w:styleId='%s']", id), ns = W)
    if (inherits(st, "xml_missing")) next
    v <- text.styles[[id]]
    xml2::xml_remove(xml2::xml_find_all(st, "./w:rPr", ns = W))
    r <- xml2::xml_add_child(st, "w:rPr"); fn <- xml2::xml_add_child(r, "w:rFonts")
    font <- paste0(toupper(substr(v$font, 1, 1)), substring(v$font, 2))
    for (a in c("w:ascii", "w:hAnsi", "w:eastAsia", "w:cs")) xml2::xml_set_attr(fn, a, font)
    for (tg in c("b", "bCs", "i", "iCs"))
      xml2::xml_set_attr(xml2::xml_add_child(r, paste0("w:", tg)), "w:val", if (grepl(if (tg %in% c("b", "bCs")) "bold" else "italic", v$face)) "1" else "0")
    xml2::xml_set_attr(xml2::xml_add_child(r, "w:color"), "w:val", "000000")
    for (tg in c("sz", "szCs")) xml2::xml_set_attr(xml2::xml_add_child(r, paste0("w:", tg)), "w:val", as.character(round(v$size * 2)))
    if (grepl("underline", v$face)) xml2::xml_set_attr(xml2::xml_add_child(r, "w:u"), "w:val", "single")
  }
  xml2::write_xml(sx, f)
}

#' Convert a .docx to PDF (internal): Word through doconv, else LibreOffice
#' @keywords internal
#' @noRd
capture.to.pdf <- function(docx, pdf, W) {
  if (requireNamespace("doconv", quietly = TRUE)) {
    ok <- tryCatch({ doconv::to_pdf(docx, output = pdf); TRUE }, error = function(e) FALSE)
    if (ok && file.exists(pdf)) return(pdf)
  }
  so <- c(Sys.which(c("soffice", "libreoffice")), "C:/Program Files/LibreOffice/program/soffice.exe")
  so <- so[nzchar(so) & file.exists(so)]
  if (length(so)) {
    d <- tempfile("capture.pdf"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
    args <- c("--headless", "--convert-to", "pdf", "--outdir", shQuote(d), shQuote(docx))
    if (.Platform$OS.type == "unix") system2("env", c("-u", "LD_LIBRARY_PATH", shQuote(so[1]), args), stdout = FALSE, stderr = FALSE)
    else system2(so[1], args, stdout = FALSE, stderr = FALSE)
    p <- file.path(d, sub("\\.docx$", ".pdf", basename(docx)))
    if (file.exists(p)) { file.copy(p, pdf, overwrite = TRUE); return(pdf) }
  }
  warning("PDF not written for ", basename(docx), " - install the 'doconv' package (uses Word) or LibreOffice.", call. = FALSE)
  NA_character_
}

#' The default layout (internal)
#' @keywords internal
#' @noRd
capture.layout <- c("project info", "Habitat Assessment", "break", "site drawing", "capture locations", "break", "capture photos")
