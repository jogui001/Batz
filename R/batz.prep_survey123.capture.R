#' Merge the Survey123 bat capture forms, one workbook per project
#'
#' Reads the Survey123 exports of the bat capture forms (capture site
#' assessment, net metadata, additional nets, net ARUs, bat captures, bat
#' photos and telemetry), gives them the Batz headers, works out the
#' monitoring night of every record, and writes one workbook per project. It
#' adds a net list (one row per net and night) and a check tab listing what is
#' missing or does not fit, with a suggestion for each. Nothing is corrected
#' without being listed there.
#'
#' @param aru.list (optional, default = \code{NULL}) Data frame of the project's
#'   ARUs, or the path of a .csv or .xlsx file of it (e.g. an \verb{*arulist}
#'   file), with \code{$aru.name}, \code{$aru.label} and \code{$aru.site}.
#'   Gives each capture site its \code{$site.label} (see Details, "Site
#'   labels"); \code{NULL}: \code{$site.label} = \code{$site}.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) The
#'   project(s) to write: a vector, or one text with names separated by ";",
#'   matched ignoring case and spaces. Blank = every project in the forms. A
#'   name not in the forms stops the run, listing the projects found.
#' @param dir.load (optional, default = \code{getwd()}) Folder(s) searched for the
#'   Survey123 exports. Every folder must exist.
#' @param dir.sub (optional, default = \code{TRUE}) Also search sub-folders of
#'   \code{dir.load} (\code{Archive} folders are skipped).
#' @param load.pattern (optional, default = \code{c("*Capture*.xlsx", "*NetMetadata*.xlsx", "*Net_Metadata*.xlsx", "*Telemetry*.xlsx", "*Capture*.csv", "*NetMetadata*.csv", "*Net_Metadata*.csv", "*Telemetry*.csv")}) File-name
#'   pattern(s) of the forms (wildcards \code{*} and \code{?}, case ignored).
#'   Workbooks this function wrote are skipped.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the workbooks are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: printed, not saved. \code{"generate <number>"}: not saved;
#'   up to \code{<number>} outputs are created as objects in the R global
#'   environment.
#' @param dir.save (optional, default = \code{getwd()}) Folder the workbooks are written to
#'   (created if needed).
#' @param save.name (optional, default = \code{NULL}) Text used in the file name in place
#'   of \code{capture.metadata_<YYYYMMDDHHMMSS>}.
#' @param time.zone (optional, default = \code{"America/New_York"}) Time zone the
#'   Survey123 dates (stored in UTC) are read in.
#' @param beep.finished (optional, default = \code{"FALSE"}) Sounds played when
#'   the function finishes (needs the beepr package). A vector of 1 or 3
#'   elements (success, mixed, failure), each \code{"TRUE"} / \code{"T"},
#'   \code{"FALSE"} / \code{"F"} or a number from 0 to 11.
#'
#' @return Invisibly, a list of data frames, every project together:
#'   \code{$net.list}, \code{$capture.check}, \code{$capture.site},
#'   \code{$net.metadata}, \code{$additional.net}, \code{$net.acoustics},
#'   \code{$bat.capture}, \code{$bat.photo}, \code{$telemetry} (those with
#'   records), \code{$log} (one row per sheet read), then
#'   \code{$netting_aru.names} (the net ARUs, for
#'   \code{batz.prep_survey123.aru.list(netting_aru.names = )}) and
#'   \code{$file} (the workbooks written, named by project).
#'
#' @details
#' \strong{Workflow.} start: \code{batz.prep_survey123.capture()} ->
#' \code{\link{batz.generate_appendix.capture}()}, which reads this workbook or
#' the original forms.
#'
#' \strong{Forms.} A sheet is recognised by its name (e.g.
#' \verb{Bat_Capture_0}), else by its headers. The headers are in
#' Batz_reference_db, tab \code{DB_s123.forms.capture} (one column per form
#' version); a form header not in it is left out and named in a NOTE and the log.
#' A record found twice (the same GlobalID, or the same site, net and
#' coordinates in two Net_Metadata exports) is kept once.
#'
#' \strong{Site labels.} \code{$site.label} (tabs \code{capture.site} and
#' \code{net.list}) is the \code{$aru.site} of the \code{aru.list} rows whose
#' \code{$aru.name} matches the \code{$site} (\code{$aru.label} when
#' \code{$aru.site} is blank). An \code{$aru.name} matches when, in this order:
#' it is the site name; it is one of the net ARUs listed on the site's own
#' forms (Upper East: \verb{NET-UPEA-A}); or one of its parts is the site
#' name, ending number left out (CSTAT: \verb{CSTAT006}). Case, spaces and
#' punctuation are ignored. When the matching rows hold several labels the most
#' common one is used (NOTE). A site with no match keeps its \code{$site} as
#' \code{$site.label} (NOTE). \code{\link{batz.generate_appendix.capture}()}
#' prints it as the Site Label.
#'
#' \strong{Monitoring night.} \code{$date} is the date on the form.
#' \code{$date.monitoringnight} is the evening the night started: a bat caught
#' before noon belongs to the evening before. When the site was not trapped on
#' that evening but was on \code{$date}, \code{$date} is used.
#'
#' \strong{Times.} \code{$time.capture}, \code{$time.start} and
#' \code{$time.end} are written HH:MM, read from \code{21:47}, \code{21.48},
#' \code{1:13}, \code{9:47 PM} or an Excel time. Nets are not open at noon, so
#' \code{12:30} is read as \code{00:30} and listed in the check tab.
#'
#' \strong{Net names.} Written one way: \code{A}, \code{A2}, \code{Harp},
#' \code{Harp A}. \code{Harp} is the site's only harp trap whatever its letter.
#'
#' \strong{Net list.} One row per site, monitoring night and net or harp trap:
#' the nets A - D filled in on the capture site form, those of the additional
#' net sheet, and any other net with a bat caught. A form net whose feature
#' says "harp" is the harp trap. \code{$net.length}, \code{$net.height} (m),
#' \code{$net.feature} and the coordinates are from the net metadata;
#' \code{$net.panels} is the number of nets stacked (the form's Net Height).
#' \code{$hours.open} is \code{$time.start} to \code{$time.end}, blank when a
#' time is missing or not at night (17:00 - 08:00). \code{$net.records} says
#' which forms name the net.
#'
#' \strong{Check tab.} \code{$tab}, \code{$site}, \code{$date.monitoringnight},
#' \code{$record}, \code{$problem}, \code{$suggestion}, \code{$globalid}. It lists:
#' \itemize{
#'   \item Sites, nets and nights: a site name not on the capture site form;
#'     nets without metadata, or never up; length or stacked height that differs
#'     between the forms; net metadata entered twice with different places.
#'   \item Captures: the night's total differs from the bats recorded; a
#'     capture number used twice or missing; no trapping that night; the net was
#'     not up; the bat higher than the net; a time changed or not at night.
#'   \item Bats: a species code not in the reference database; bat mass not
#'     total minus bag; bands missing or used twice; the number of sample codes
#'     differs from the samples taken; the date in a sample code is another
#'     night; sample numbers written with different lengths.
#'   \item Net ARUs: serial numbers one or two characters off the usual one, or
#'     two in one cell; none listed though acoustics were deployed.
#'   \item Telemetry: a transmitter with no capture, another species or
#'     another capture date; a transmitter put on with no telemetry.
#' }
#'
#' \strong{File.} \verb{<project.name>_capture.metadata_<YYYYMMDDHHMMSS>.xlsx}:
#' tabs \code{net.list}, \code{capture.check}, one per form,
#' \code{function.inputs} and \code{log}.
#'
#' @seealso \code{\link{batz.generate_appendix.capture}},
#'   \code{\link{batz.prep_survey123.aru.list}}
#'
#' @examples
#' \dontrun{
#' m <- batz.prep_survey123.capture(project.name = "KAWW", dir.load = "C:/data/1Raw",
#'                                  dir.save = "C:/data/2Summary")
#' m$capture.check
#' ## full site names from the ARU list
#' m <- batz.prep_survey123.capture(aru.list = "C:/data/2Summary/KAWW_20261221222805.arulist.xlsx",
#'                                  project.name = "KAWW", dir.load = "C:/data/1Raw",
#'                                  dir.save = "C:/data/2Summary")
#' batz.generate_appendix.capture(m$file[["KAWW"]], photo.dir = "C:/data/1Raw")
#' }
#'
#' @export
batz.prep_survey123.capture <- function(aru.list = NULL,
                                        project.name = batz.util_session.default("project.name", ""),
                                        dir.load = getwd(),
                                        dir.sub = TRUE,
                                        load.pattern = c("*Capture*.xlsx", "*NetMetadata*.xlsx", "*Net_Metadata*.xlsx", "*Telemetry*.xlsx",
                                                         "*Capture*.csv", "*NetMetadata*.csv", "*Net_Metadata*.csv", "*Telemetry*.csv"),
                                        save.auto = TRUE,
                                        dir.save = getwd(),
                                        save.name = NULL,
                                        time.zone = "America/New_York",
                                        beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.prep_survey123.capture"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"
  if (!requireNamespace("readxl", quietly = TRUE)) stop("The readxl package is needed: install.packages(\"readxl\")", call. = FALSE)
  given <- function(x) { x <- trimws(as.character(unlist(x))); x[!is.na(x) & nzchar(x)] }
  pk <- function(x) tolower(gsub("\\s+", "", x))
  load.pattern <- given(load.pattern)
  if (!length(load.pattern)) stop(FN, ": load.pattern is blank.", call. = FALSE)
  if (!time.zone[1] %in% OlsonNames()) stop(FN, ": time.zone is not a time zone name: ", time.zone[1], call. = FALSE)

  aru.list <- vetted.read.arulist(aru.list, FN)

  ## --- 1. read the forms --------------------------------------------------------
  rd <- s123.capture.read(dir.load, dir.sub, load.pattern, time.zone[1], FN)
  x <- rd$tabs
  if (is.null(x$capture.site)) stop(FN, ": no Capture_Site sheet in the files read (found: ", paste(names(x), collapse = ", "), ").", call. = FALSE)

  ## --- 2. projects; sheets without a project take their parent's ------------------
  for (t in intersect(c("capture.site", "net.metadata", "bat.capture", "telemetry"), names(x))) {
    p <- x[[t]]$project.name; o <- x[[t]]$project.name_collated; if (is.null(o)) o <- x[[t]]$project.name_other
    use <- !is.null(o) & tolower(p) %in% c("", "other"); if (any(use)) p[use] <- o[use]
    p[!nzchar(p)] <- "unknown.check"; x[[t]]$project.name <- p
  }
  parent <- function(t, of) {
    if (is.null(x[[t]])) return(NULL)
    d <- x[[t]]; i <- if (is.null(x[[of]])) rep(NA_integer_, nrow(d)) else match(tolower(d$parentglobalid), tolower(x[[of]]$globalid))
    for (h in intersect(c("project.name", "site", "date", "date.monitoringnight", "capture.number", "species.code"), names(x[[of]]))) d[[h]] <- x[[of]][[h]][i]
    d$project.name[is.na(d$project.name)] <- "unknown.check"
    d
  }
  x$capture.site$date.monitoringnight <- x$capture.site$date
  if (!is.null(x$bat.capture)) x$bat.capture <- s123.capture.night(x$bat.capture, x$capture.site, pk)
  x$additional.net <- parent("additional.net", "capture.site"); x$net.acoustics <- parent("net.acoustics", "capture.site")
  x$bat.photo <- parent("bat.photo", "bat.capture")
  pj <- unique(unlist(lapply(x, function(d) d$project.name))); pj <- pj[!duplicated(pk(pj))]
  want <- given(strsplit(as.character(project.name), ";"))
  if (length(want)) {
    bad <- want[!pk(want) %in% pk(pj)]
    if (length(bad)) stop(FN, ": project.name not in the forms: ", paste(bad, collapse = ", "), " (projects: ", paste(pj, collapse = ", "), ").", call. = FALSE)
    pj <- pj[pk(pj) %in% pk(want)]
  }

  ## --- 3. each project: net list, check tab, workbook -------------------------------
  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  own <- if (length(given(save.name))) sub("\\.[^.]*$", "", given(save.name)[1]) else paste0("capture.metadata_", stamp)
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  file <- character(0); all <- list()
  first <- c("project.name", "site", "site.label", "date.monitoringnight", "date", "net", "capture.number")
  for (p in pj) {
    one <- lapply(x, function(d) { d <- d[pk(d$project.name) %in% pk(p), , drop = FALSE]; d <- d[, c(intersect(first, names(d)), setdiff(names(d), first)), drop = FALSE]; rownames(d) <- NULL; d })
    one <- one[vapply(one, nrow, integer(1)) > 0]
    if (is.null(one$capture.site)) { cat("NOTE: ", p, " - no capture site records: left out.\n", sep = ""); next }
    ord <- function(d) { k <- intersect(c("site", "date.monitoringnight", "date", "net", "capture.number"), names(d)); if ("capture.number" %in% k) k <- setdiff(k, c("net", "date"))
      d <- d[do.call(order, c(lapply(k, function(h) if (h == "capture.number") suppressWarnings(as.numeric(d[[h]])) else d[[h]]), list(na.last = TRUE))), , drop = FALSE]; rownames(d) <- NULL; d }
    one <- lapply(one, ord)
    lab <- s123.capture.sitelabel(one, aru.list, p)
    one$capture.site <- s123.capture.addlabel(one$capture.site, lab)
    nl <- s123.capture.addlabel(s123.capture.netlist(one), lab)
    ck <- s123.capture.check(one, nl)
    one <- c(list(net.list = nl, capture.check = ck), one)
    one[-2] <- lapply(one[-2], s123.capture.numeric)
    nights <- length(unique(paste(one$capture.site$site, one$capture.site$date.monitoringnight)))
    cat(p, ": ", length(unique(one$capture.site$site)), " site(s), ", nights, " trapping night(s), ", nrow(nl), " net night(s), ",
        NROW(one$bat.capture), " bat(s), ", NROW(one$telemetry), " telemetry record(s)\n", sep = "")
    if (nrow(ck)) { cat("NOTE: ", p, " - ", nrow(ck), " record(s) to check (tab capture.check):\n", sep = "")
      cat(sprintf("  %s | %s %s | %s | %s%s\n", ck$tab, ck$site, ck$date.monitoringnight, ck$record, ck$problem, ifelse(nzchar(ck$suggestion), paste0(" -> ", ck$suggestion), "")), sep = "") }
    f <- file.path(dir.save, paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", p)), "_", own, ".xlsx"))
    file[p] <- sv$xlsx(c(one, list(log = rd$log)), f, main = NA)          # tabs keep their names (read by name)
    for (t in names(one)) all[[t]] <- c(all[[t]], list(one[[t]]))
  }
  if (!length(all)) stop(FN, ": no project has capture site records.", call. = FALSE)
  out <- lapply(all, function(L) { H <- unique(unlist(lapply(L, names)))
    d <- do.call(rbind, lapply(L, function(d) { for (h in setdiff(H, names(d))) d[[h]] <- rep(NA, nrow(d)); d[, H, drop = FALSE] })); rownames(d) <- NULL; d })
  aru <- unique(out$net.acoustics$aru.name); aru <- sort(aru[!is.na(aru) & nzchar(aru)])
  invisible(c(out, list(log = rd$log, netting_aru.names = aru, file = file)))
  })
}


## ---- internal helpers --------------------------------------------------------

s123.capture.key <- function(x) tolower(gsub("[^A-Za-z0-9]+", "", as.character(x)))

#' Read the bat capture forms (internal)
#'
#' \code{list(tabs = , log = )}: one data frame per form tab, every column of
#' tab DB_s123.forms.capture as text ("" = blank), \code{$date} columns as
#' \code{"YYYY-MM-DD"} in \code{time.zone}, times and net names tidied
#' (\code{$.time.raw}: the capture time as entered, when changed).
#' @keywords internal
#' @noRd
s123.capture.read <- function(dir.load, dir.sub, load.pattern, time.zone, FN) {
  key <- s123.capture.key
  db <- batz.db("s123.forms.capture"); vers <- setdiff(names(db), c("tab", "sheet.name", "batz.headers"))
  fs <- util_files.list(dir.load, pattern = paste(utils::glob2rx(load.pattern), collapse = "|"), dir.sub = dir.sub, FN = FN)
  fs <- fs[grepl("\\.(xlsx?|csv)$", fs, ignore.case = TRUE) & !grepl("(^|/)archive(/|$)", tolower(gsub("\\\\", "/", dirname(fs))))]
  if (!length(fs)) stop(FN, ": no files in ", util_dir.label(dir.load), " match load.pattern: ", paste(load.pattern, collapse = ", "), call. = FALSE)
  tabs <- unique(db[, c("tab", "sheet.name")])
  got <- list(); log <- list()
  for (f in fs) {
    csv <- grepl("\\.csv$", f, ignore.case = TRUE)
    sh <- if (csv) tools::file_path_sans_ext(basename(f)) else tryCatch(readxl::excel_sheets(f), error = function(e)
      stop(FN, ": ", basename(f), " cannot be opened - close it if it is open in Excel, and re-run code.", call. = FALSE))
    if (all(c("net.list", "capture.check") %in% sh)) { cat("Skipped: ", basename(f), " (made by ", FN, ")\n", sep = ""); next }
    for (s in sh) {
      d <- if (csv) special.read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character") else
        as.data.frame(suppressMessages(readxl::read_excel(f, s, guess_max = 1e5, .name_repair = "minimal")), check.names = FALSE, stringsAsFactors = FALSE)
      ks <- key(s); i <- which(if (csv) vapply(key(tabs$sheet.name), grepl, logical(1), x = ks, fixed = TRUE) else startsWith(ks, key(tabs$sheet.name)))
      ## the form version, and for an unknown sheet name the form: the one knowing most of the sheet's headers
      hits <- expand.grid(tab = if (length(i)) tabs$tab[i] else tabs$tab, v = vers, stringsAsFactors = FALSE)
      kd <- unique(key(names(d))); kd <- kd[nzchar(kd)]
      hits$n <- mapply(function(t, v) { h <- key(db[[v]][db$tab == t]); sum(kd %in% h) }, hits$tab, hits$v); hits$share <- if (length(kd)) hits$n / length(kd) else 0
      b <- hits[order(-hits$share, -hits$n), ][1, ]
      if (if (length(i)) b$n < 3 else b$n < 5 || b$share < 0.7) {
        log[[length(log) + 1]] <- data.frame(file = basename(f), sheet = s, tab = "", form.version = "", rows = nrow(d), headers.not.used = "", note = "not a capture form: not read", stringsAsFactors = FALSE); next }
      m <- db[db$tab == b$tab & nzchar(db[[b$v]]), ]
      out <- as.data.frame(lapply(stats::setNames(m[[b$v]], m$batz.headers), function(h) {
        j <- which(key(names(d)) == key(h))                         # a header twice in the sheet: the first filled cell
        if (!length(j)) return(rep("", nrow(d)))
        v <- lapply(j, function(q) s123.capture.text(d[[q]], time.zone, grepl("date", key(h)) && !key(h) %in% c("creationdate", "editdate")))
        Reduce(function(a, z) ifelse(nzchar(a), a, z), v)
      }), check.names = FALSE, stringsAsFactors = FALSE)
      extra <- names(d)[nzchar(names(d)) & !key(names(d)) %in% key(m[[b$v]])]
      extra <- extra[vapply(extra, function(h) any(!is.na(d[[h]]) & nzchar(as.character(d[[h]]))), logical(1))]
      if (length(extra)) cat("NOTE: ", basename(f), ", ", s, " - header(s) not in Batz_reference_db tab DB_s123.forms.capture, left out: ", paste(extra, collapse = ", "), "\n", sep = "")
      keep <- rowSums(out[, setdiff(names(out), c("objectid", "creationdate", "creator", "editdate", "editor")), drop = FALSE] != "") > 0
      out <- out[keep, , drop = FALSE]
      out$.file <- rep(basename(f), nrow(out))
      cat("Read: ", basename(f), ", ", s, " -> ", b$tab, " (", nrow(out), " rows)\n", sep = "")
      got[[b$tab]] <- c(got[[b$tab]], list(out))
      log[[length(log) + 1]] <- data.frame(file = basename(f), sheet = s, tab = b$tab, form.version = b$v, rows = nrow(out), headers.not.used = paste(extra, collapse = "; "), note = "", stringsAsFactors = FALSE)
    }
  }
  if (!length(got)) stop(FN, ": none of the ", length(fs), " file(s) holds a capture form.", call. = FALSE)
  got <- lapply(got, function(L) { H <- unique(unlist(lapply(L, names)))
    do.call(rbind, lapply(L, function(d) { for (h in setdiff(H, names(d))) d[[h]] <- rep("", nrow(d)); d[, H, drop = FALSE] })) })
  ## net names and clock times written one way
  for (t in names(got)) {
    d <- got[[t]]
    if ("net" %in% names(d)) d$net <- s123.capture.net(d$net)
    for (h in intersect(c("time.capture", "time.start", "time.end"), names(d))) {
      v <- s123.capture.time(d[[h]]); d[[paste0(".raw.", h)]] <- ifelse(v$changed, d[[h]], ""); d[[h]] <- v$time }
    ## records read twice
    dup <- nzchar(d$globalid) & duplicated(tolower(d$globalid))
    if (t == "net.metadata") dup <- dup | duplicated(paste(key(d$project.name), key(d$site), key(d$net), round(as.numeric(d$longitude), 6), round(as.numeric(d$latitude), 6)))
    if (any(dup)) { cat("NOTE: ", t, " - ", sum(dup), " record(s) found twice, kept once (from ", paste(unique(d$.file[!dup]), collapse = ", "), ")\n", sep = "")
      log[[length(log) + 1]] <- data.frame(file = paste(unique(d$.file[dup]), collapse = "; "), sheet = "", tab = t, form.version = "", rows = sum(dup), headers.not.used = "", note = "found twice: kept once", stringsAsFactors = FALSE) }
    d <- d[!dup, setdiff(names(d), ".file"), drop = FALSE]; rownames(d) <- NULL
    got[[t]] <- d
  }
  got <- got[intersect(unique(db$tab), names(got))]
  list(tabs = got, log = do.call(rbind, log))
}

#' A form column as text: dates as YYYY-MM-DD in the time zone, other date-times in UTC (internal)
#' @keywords internal
#' @noRd
s123.capture.text <- function(v, time.zone, date) {
  if (inherits(v, "POSIXt")) {
    if (date) o <- format(v, tz = time.zone, "%Y-%m-%d")
    else o <- ifelse(!is.na(v) & as.numeric(format(v, "%Y")) < 1905, format(v, "%H:%M"), format(v, "%Y-%m-%d %H:%M:%S"))   # an Excel time has the date 1899-12-31
  } else if (date) { d <- sitevisit.to.date(v); o <- ifelse(is.na(d), as.character(v), format(d, "%Y-%m-%d")) }
  else if (is.numeric(v)) o <- vapply(v, function(z) if (is.na(z)) "" else format(z, digits = 15, trim = TRUE, scientific = FALSE), character(1))
  else o <- as.character(v)
  o <- trimws(o); o[is.na(o) | tolower(o) %in% c("na", "n/a")] <- ""
  o
}

#' Clock times as HH:MM (internal)
#'
#' Reads 21:47, 1:13, 21.48, 2147, 9:47 PM, 21:47:00 and an Excel fraction of
#' a day. 12:xx is 00:xx (nets are not open at noon). \code{$changed}: the
#' time is not just the entry with a leading zero.
#' @keywords internal
#' @noRd
s123.capture.time <- function(v) {
  v <- trimws(as.character(v)); v[is.na(v)] <- ""
  one <- function(s) {
    if (!nzchar(s)) return("")
    n <- suppressWarnings(as.numeric(s))
    if (!is.na(n) && n >= 0 && n < 1) { m <- round(n * 1440) %% 1440; return(sprintf("%02d:%02d", m %/% 60, m %% 60)) }
    m <- regmatches(s, regexec("^([0-9]{1,2})[:.;h]?([0-9]{2})(:[0-9]{2})?\\s*([AaPp])?\\.?[Mm]?\\.?$", s))[[1]]
    if (!length(m)) return(NA_character_)
    h <- as.integer(m[2]); mi <- as.integer(m[3]); ap <- tolower(m[5])
    if (ap == "p" && h < 12) h <- h + 12L
    if (ap == "a" && h == 12) h <- 0L
    if (h > 24 || mi > 59) return(NA_character_)
    if (h == 24 || (h == 12 && ap != "p")) h <- 0L
    sprintf("%02d:%02d", h, mi)
  }
  t <- vapply(v, one, character(1), USE.NAMES = FALSE)
  plain <- sub("^([0-9]):", "0\\1:", sub("^([0-9]{1,2}:[0-9]{2}):00$", "\\1", v))
  frac <- suppressWarnings(!is.na(as.numeric(v)) & as.numeric(v) < 1)       # an Excel time is the time typed
  list(time = ifelse(is.na(t), v, t), changed = nzchar(v) & !frac & (is.na(t) | t != plain))
}

#' Net names written one way: A, A2, Harp, Harp A (internal)
#' @keywords internal
#' @noRd
s123.capture.net <- function(x) {
  k <- toupper(gsub("[^A-Za-z0-9]+", " ", as.character(x)))
  harp <- grepl("HARP", k)
  l <- gsub("\\s+", "", gsub("HARP( ?TRAP)?|\\bNET\\b", " ", k))
  ifelse(harp, trimws(paste("Harp", l)), l)
}

#' Monitoring night of the bat captures (internal): see Details, "Monitoring night"
#' @keywords internal
#' @noRd
s123.capture.night <- function(b, cs, pk) {
  d <- as.Date(b$date, optional = TRUE); early <- grepl("^(0[0-9]|1[01]):", b$time.capture)
  n <- d - ifelse(early, 1, 0)
  at <- function(z) paste(pk(b$site), z) %in% paste(pk(cs$site), cs$date)
  back <- early & !at(n) & at(d); n[back] <- d[back]
  b$date.monitoringnight <- ifelse(is.na(n), "", format(n, "%Y-%m-%d"))
  b
}

#' Night hours: 17:00 to 08:00 (internal)
#' @keywords internal
#' @noRd
s123.capture.isnight <- function(t) { h <- suppressWarnings(as.numeric(sub(":.*", "", t))); grepl("^[0-9]{2}:[0-9]{2}$", t) & (h >= 17 | h < 8) }

#' The site's net a name means (internal): "Harp" is the only harp trap whatever its letter
#' @keywords internal
#' @noRd
s123.capture.resolve <- function(net, known) {
  if (net %in% known) return(net)
  h <- known[startsWith(known, "Harp")]
  if (startsWith(net, "Harp") && length(h) == 1 && (net == "Harp" || h == "Harp")) h else net
}

#' Net list: one row per net and night (internal)
#' @keywords internal
#' @noRd
s123.capture.netlist <- function(x) {
  key <- s123.capture.key; cs <- x$capture.site; nm <- x$net.metadata; an <- x$additional.net; ac <- x$net.acoustics; bc <- x$bat.capture
  rows <- list()
  for (i in seq_len(nrow(cs))) {
    s <- cs$site[i]; d <- cs$date.monitoringnight[i]; m <- nm[key(nm$site) == key(s), , drop = FALSE]
    a <- an[tolower(an$parentglobalid) == tolower(cs$globalid[i]), , drop = FALSE]
    b <- bc[key(bc$site) == key(s) & bc$date.monitoringnight == d, , drop = FALSE]
    r <- ac[tolower(ac$parentglobalid) == tolower(cs$globalid[i]), , drop = FALSE]
    known <- unique(m$net); if (!any(startsWith(known, "Harp"))) known <- c(known, unique(a$net))
    res <- function(n) vapply(n, s123.capture.resolve, character(1), known = known, USE.NAMES = FALSE)
    e <- data.frame(net = character(0), panels = character(0), length = character(0), feature = character(0), src = character(0), stringsAsFactors = FALSE)
    for (l in LETTERS[1:4]) {
      v <- vapply(c("panels", "length", "feature"), function(h) { z <- cs[[paste0("net.", tolower(l), "_", h)]]; if (is.null(z)) "" else z[i] }, character(1))
      if (!any(nzchar(v))) next
      harp <- grepl("harp", v[["feature"]], ignore.case = TRUE)
      e[nrow(e) + 1, ] <- list(if (harp) res("Harp") else l, v[["panels"]], v[["length"]], v[["feature"]], "capture.site")
    }
    if (NROW(a)) e <- rbind(e, data.frame(net = res(a$net), panels = a$net.panels, length = a$net.length, feature = a$net.feature, src = "additional.net", stringsAsFactors = FALSE))
    bn <- if (NROW(b)) res(b$net) else character(0); rn <- if (NROW(r)) res(r$net) else character(0)
    for (n in setdiff(unique(bn[nzchar(bn)]), e$net)) e[nrow(e) + 1, ] <- list(n, "", "", "", "bat.capture")
    if (!nrow(e)) next
    nets <- unique(e$net); nets <- nets[order(startsWith(nets, "Harp"), nets)]
    ts <- cs$time.start[i]; te <- cs$time.end[i]
    hrs <- if (s123.capture.isnight(ts) && s123.capture.isnight(te)) { q <- function(t) { z <- as.numeric(strsplit(t, ":")[[1]]); z[1] * 60 + z[2] }; round(((q(te) - q(ts)) %% 1440) / 60, 2) } else NA_real_
    rows <- c(rows, lapply(nets, function(n) {
      w <- e[e$net == n, , drop = FALSE]; g <- m[m$net == n, , drop = FALSE]; u <- r[rn == n, , drop = FALSE]
      f <- function(v) { v <- v[!is.na(v) & nzchar(v)]; if (length(v)) v[1] else "" }
      data.frame(project.name = cs$project.name[i], site = s, date.monitoringnight = d, net = n, net.type = if (startsWith(n, "Harp")) "harp" else "net",
                 net.length = f(c(g$net.length, w$length)), net.height = f(g$net.height), net.panels = f(w$panels), net.feature = f(c(g$net.feature, w$feature)),
                 longitude = f(g$longitude), latitude = f(g$latitude), time.start = ts, time.end = te, hours.open = hrs,
                 aru.name = paste(unique(u$aru.name), collapse = "; "), aru.serial = paste(unique(u$aru.serial), collapse = "; "), microphone.serial = paste(unique(u$microphone.serial), collapse = "; "),
                 captures.count = sum(bn == n), net.records = paste(c(unique(w$src), if (nrow(g)) "net.metadata"), collapse = "; "), stringsAsFactors = FALSE)
    }))
  }
  d <- do.call(rbind, rows)
  if (is.null(d)) d <- data.frame(project.name = character(0), site = character(0), date.monitoringnight = character(0), net = character(0), captures.count = integer(0), stringsAsFactors = FALSE)
  rownames(d) <- NULL
  d
}

#' $site.label of each capture site, from the ARU list (internal): see Details, "Site labels"
#'
#' Named by \code{$site}; prints a NOTE for sites without a match and for
#' sites whose rows hold several labels.
#' @keywords internal
#' @noRd
s123.capture.sitelabel <- function(x, al, project) {
  key <- s123.capture.key; sites <- unique(x$capture.site$site); lab <- stats::setNames(sites, sites)
  if (is.null(al)) { cat("NOTE: ", project, " - no aru.list given: $site.label is the $site name.\n", sep = ""); return(lab) }
  txt <- function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }
  value <- if ("aru.site" %in% names(al)) txt(al$aru.site) else rep("", nrow(al))
  value <- ifelse(nzchar(value), value, txt(al$aru.label))
  use <- nzchar(value) & nzchar(key(txt(al$aru.name))); value <- value[use]; name <- txt(al$aru.name)[use]
  parts <- lapply(strsplit(name, "[^A-Za-z0-9]+"), function(z) unique(c(key(z), sub("[0-9]+$", "", key(z)))))
  ac <- x$net.acoustics; none <- character(0)
  for (s in sites) {
    k <- key(s); own <- if (is.null(ac)) character(0) else key(ac$aru.name[key(ac$site) == k])
    i <- which(key(name) == k)
    if (!length(i)) i <- which(key(name) %in% own[nzchar(own)])
    if (!length(i) && nzchar(k)) i <- which(vapply(parts, function(z) k %in% z, logical(1)))
    if (!length(i)) { none <- c(none, s); next }
    n <- table(factor(value[i], levels = unique(value[i]))); lab[[s]] <- names(n)[which.max(n)]
    if (length(n) > 1) cat("NOTE: ", project, " - site ", s, ": the matching aru.list rows hold ", length(n), " labels (", paste(names(n), collapse = ", "), "); ", lab[[s]], " is used.\n", sep = "")
  }
  hit <- setdiff(sites, none)
  if (length(hit)) cat("$site.label from aru.list: ", paste0(hit, " = ", lab[hit], collapse = "; "), "\n", sep = "")
  if (length(none)) cat("NOTE: ", project, " - no aru.list $aru.name matches site(s) ", paste(none, collapse = ", "), ": $site copied to $site.label.\n", sep = "")
  lab
}

#' $site.label right after $site (internal)
#' @keywords internal
#' @noRd
s123.capture.addlabel <- function(d, lab) {
  d$site.label <- unname(lab[d$site]); h <- setdiff(names(d), "site.label"); i <- match("site", h)
  d[, append(h, "site.label", i), drop = FALSE]
}

#' Capture records that are missing or do not fit (internal): see Details, "Check tab"
#'
#' Takes the \code{$.raw.*} columns (times as entered) into account; they are
#' removed by \code{s123.capture.numeric()}.
#' @keywords internal
#' @noRd
s123.capture.check <- function(x, nl) {
  key <- s123.capture.key; cs <- x$capture.site; nm <- x$net.metadata; bc <- x$bat.capture; ac <- x$net.acoustics; tl <- x$telemetry
  out <- list(); num <- function(v) suppressWarnings(as.numeric(v)); fm <- function(v) format(v, drop0trailing = TRUE, trim = TRUE)
  add <- function(tab, site, night, record, problem, suggestion = "", id = "") out[[length(out) + 1]] <<- data.frame(tab = tab, site = site, date.monitoringnight = night, record = record,
    problem = problem, suggestion = suggestion, globalid = id, stringsAsFactors = FALSE)
  sites <- unique(cs$site); val <- function(v) if (is.null(v) || is.na(v)) "" else v
  ## --- sites, nets, nights
  for (t in intersect(c("net.metadata", "bat.capture"), names(x))) for (s in setdiff(unique(x[[t]]$site), sites)) {
    if (key(s) %in% key(sites)) next
    k <- utils::adist(key(s), key(sites))[1, ]; near <- sites[which.min(k)]
    add(t, s, "", paste(sum(x[[t]]$site == s), "record(s)"), "$site is not on the capture site form", if (min(k) <= 2) paste("same site as", near, "?") else "") }
  dup <- duplicated(paste(key(cs$site), cs$date.monitoringnight))
  for (i in which(dup)) add("capture.site", cs$site[i], cs$date.monitoringnight[i], "site form", "a second capture site record for this night", "delete one, or correct its $date", cs$globalid[i])
  for (i in seq_len(nrow(cs))) {
    for (h in c("time.start", "time.end")) { v <- val(cs[[h]][i]); raw <- val(cs[[paste0(".raw.", h)]][i])
      if (!nzchar(v)) add("capture.site", cs$site[i], cs$date.monitoringnight[i], paste0("$", h), "no time", "", cs$globalid[i])
      else if (!s123.capture.isnight(v)) add("capture.site", cs$site[i], cs$date.monitoringnight[i], paste0("$", h), paste(v, "is not at night: $hours.open left blank"),
        if (grepl("^(0[89]|1[0-1]):", v)) paste0(as.numeric(substr(v, 1, 2)) + 12, substr(v, 3, 5), "?") else "", cs$globalid[i])
      else if (nzchar(raw)) add("capture.site", cs$site[i], cs$date.monitoringnight[i], paste0("$", h), paste("entered as", raw), paste("read as", v), cs$globalid[i]) }
    if (tolower(val(cs$acoustics.deployed[i])) %in% c("yes", "y", "true") && !any(tolower(ac$parentglobalid) == tolower(cs$globalid[i])))
      add("capture.site", cs$site[i], cs$date.monitoringnight[i], "net ARUs", "acoustics deployed = yes, but no ARU is listed", "", cs$globalid[i])
  }
  if (!is.null(nm)) {
    k <- paste(key(nm$site), nm$net)
    for (i in which(duplicated(k))) add("net.metadata", nm$site[i], "", paste("net", nm$net[i]), "a second metadata record with other coordinates: the first is used", "delete one", nm$globalid[i])
    for (i in which(!duplicated(k) & key(nm$site) %in% key(sites) & !k %in% paste(key(nl$site), nl$net))) add("net.metadata", nm$site[i], "", paste("net", nm$net[i]), "in the metadata but up on no night", "add it to the site form, or delete it", nm$globalid[i])
  }
  u <- unique(nl[, c("site", "net")])
  for (i in seq_len(nrow(u))) {
    w <- nl[nl$site == u$site[i] & nl$net == u$net[i], , drop = FALSE]; nights <- paste(w$date.monitoringnight, collapse = ", "); g <- nm[key(nm$site) == key(u$site[i]) & nm$net == u$net[i], , drop = FALSE]
    if (!NROW(g)) { add("net.list", u$site[i], w$date.monitoringnight[1], paste("net", u$net[i]), paste0("no net metadata: no coordinates (up ", nights, ")"), "add it to the net metadata"); next }
    if (w$net.type[1] == "harp") next
    p <- unique(num(w$net.panels)); p <- p[!is.na(p)]; h <- num(g$net.height[1])
    for (q in p) if (!is.na(h) && abs(q * 2.6 - h) > 0.3) add("net.metadata", u$site[i], "", paste("net", u$net[i]), sprintf("%s net(s) stacked on the site form (about %s m), $net.height is %s m", fm(q), fm(q * 2.6), fm(h)), "check both", g$globalid[1])
    fl <- vapply(which(key(cs$site) == key(u$site[i])), function(j) val(cs[[paste0("net.", tolower(u$net[i]), "_length")]][j]), character(1)); fl <- unique(num(fl)); fl <- fl[!is.na(fl)]
    for (q in fl) if (!is.na(num(g$net.length[1])) && abs(q - num(g$net.length[1])) > 0.1) add("net.metadata", u$site[i], "", paste("net", u$net[i]), sprintf("length %s m on the site form, %s m in the metadata", fm(q), fm(num(g$net.length[1]))), "check both", g$globalid[1])
  }
  ## --- captures
  if (!is.null(bc)) {
    who <- paste0("bat ", bc$capture.number, " (", bc$species.code, ")"); at <- function(i, rec, prob, sug = "") add("bat.capture", bc$site[i], bc$date.monitoringnight[i], rec, prob, sug, bc$globalid[i])
    sn <- paste(key(bc$site), bc$date.monitoringnight); cn <- paste(key(cs$site), cs$date.monitoringnight); ns <- num(bc$capture.number)
    for (i in seq_len(nrow(cs))) { k <- sum(sn == cn[i]); tot <- num(cs$captures.count[i])
      if (!dup[i] && !is.na(tot) && tot != k) add("capture.site", cs$site[i], cs$date.monitoringnight[i], "$captures.count", sprintf("the site form has %s bat(s), %d are recorded", fm(tot), k), "", cs$globalid[i])
      miss <- setdiff(seq_len(max(c(0, tot, ns[sn == cn[i]]), na.rm = TRUE)), ns[sn == cn[i]])
      if (length(miss)) add("bat.capture", cs$site[i], cs$date.monitoringnight[i], paste("bat", paste(miss, collapse = ", ")), "no record with this capture number") }
    for (i in which(duplicated(paste(sn, ns)) & !is.na(ns))) {
      same <- which(sn == sn[i] & ns == ns[i]); d0 <- as.Date(bc$date.monitoringnight[i]); sug <- ""
      for (o in c(-1, 1)) { n2 <- paste(key(bc$site[i]), format(d0 + o, "%Y-%m-%d")); j <- match(n2, cn)
        if (!is.na(j) && !ns[i] %in% ns[sn == n2] && ns[i] <= max(c(0, num(cs$captures.count[j])), na.rm = TRUE)) sug <- paste0("number ", fm(ns[i]), " is missing on ", format(d0 + o, "%Y-%m-%d"), ": one of them belongs there?") }
      for (q in same) at(q, who[q], paste0("capture number used ", length(same), " times this night (caught ", bc$date[q], " ", bc$time.capture[q], ")"), sug) }
    for (i in seq_len(nrow(bc))) {
      t <- val(bc$time.capture[i]); raw <- val(bc$.raw.time.capture[i])
      if (!nzchar(t)) at(i, who[i], "no capture time") else if (!s123.capture.isnight(t)) at(i, who[i], paste0("capture time ", t, " is not at night"), "check the time") else if (nzchar(raw)) at(i, who[i], paste("capture time entered as", raw), paste("read as", t))
      if (key(bc$site[i]) %in% key(sites) && !sn[i] %in% cn) at(i, who[i], "the site was not trapped this night", "check $date and $time.capture")
      n <- nl[nl$site %in% cs$site[key(cs$site) == key(bc$site[i])] & nl$date.monitoringnight == bc$date.monitoringnight[i], , drop = FALSE]
      net <- s123.capture.resolve(bc$net[i], n$net); g <- n[n$net == net, , drop = FALSE]
      if (!nzchar(bc$net[i])) at(i, who[i], "no net") else if (nrow(g)) {
        if (!grepl("capture.site|additional.net", g$net.records[1])) at(i, who[i], paste("net", net, "is not on the site form this night"), paste("nets up:", paste(setdiff(n$net, net), collapse = ", ")))
        hb <- num(bc$net.capture.height[i]); hn <- num(g$net.height[1])
        if (g$net.type[1] == "net" && !is.na(hb) && !is.na(hn) && hb > hn) at(i, who[i], sprintf("caught at %s m, net %s is %s m high", fm(hb), net, fm(hn)), "check the net or the height") }
      m <- c(num(bc$mass.total[i]), num(bc$mass.bag[i]), num(bc$mass.bat[i]))
      if (all(!is.na(m)) && abs(m[1] - m[2] - m[3]) > 0.051) at(i, who[i], sprintf("$mass.bat %s is not total %s - bag %s", fm(m[3]), fm(m[1]), fm(m[2])), fm(m[1] - m[2]))
      new <- tolower(bc$band.status[i]); bn <- val(bc$band.number[i])
      if (new %in% c("new", "recapture") && !nzchar(bn)) at(i, who[i], paste0("$band.status = ", new, ", but no band number")) else if (new == "no_band" && nzchar(bn)) at(i, who[i], paste("no_band, but band", bn), "$band.status = new?")
      if (nzchar(bn) && new == "new" && sum(key(bc$band.number) == key(bn) & tolower(bc$band.status) == "new") > 1) at(i, who[i], paste("band", bn, "put on more than one bat"), "check the band numbers")
    }
    code <- toupper(c(batz.db("bat.ref.names")$code4, batz.db("bat.ref.names")$code6, batz.db("bat.ref.groups")$code4, batz.db("bat.ref.groups")$code6)); code <- unique(code[nzchar(code)])
    for (i in which(!toupper(bc$species.code) %in% code)) { k <- utils::adist(toupper(bc$species.code[i]), code[nchar(code) == 4])[1, ]
      at(i, who[i], if (nzchar(bc$species.code[i])) paste("species code", bc$species.code[i], "is not in Batz_reference_db") else "no species code", if (nzchar(bc$species.code[i]) && min(k) == 1) paste0(paste(utils::head(code[nchar(code) == 4][k == 1], 3), collapse = " / "), "?") else "") }
    ## sample codes: letter, number, initials, year, month, day (H001JMG2026JL20)
    sc <- lapply(strsplit(gsub("[[:space:]]", "", bc$sample.code), "[,;.]+"), function(z) z[nzchar(z)]); ty <- lapply(strsplit(gsub("[[:space:]]", "", bc$sample.type), "[,;]+"), function(z) z[nzchar(z) & tolower(z) != "none"])
    mon <- c("JA", "FE", "MR", "AP", "MY", "JN", "JL", "AU", "SE", "OC", "NO", "DE"); rx <- "^([A-Za-z]+)([0-9]+)([A-Za-z]+)([0-9]{4})([A-Za-z]{2})([0-9]{2})$"
    wide <- unlist(lapply(sc, function(z) nchar(sub(rx, "\\2", z[grepl(rx, z)])))); w <- if (length(wide)) as.numeric(names(which.max(table(wide)))) else NA
    for (i in seq_len(nrow(bc))) {
      if (length(sc[[i]]) != length(ty[[i]])) at(i, who[i], sprintf("%d sample(s) taken (%s), %d sample code(s)", length(ty[[i]]), paste(ty[[i]], collapse = ", "), length(sc[[i]])), "check $sample.type and $sample.code")
      z <- sc[[i]][grepl(rx, sc[[i]])]; if (!length(z)) next
      d <- as.Date(sprintf("%s-%02d-%s", sub(rx, "\\4", z), match(toupper(sub(rx, "\\5", z)), mon), sub(rx, "\\6", z)), optional = TRUE)
      off <- unique(d[!is.na(d) & format(d) != bc$date.monitoringnight[i]])
      if (length(off)) at(i, who[i], paste("the date in the sample code is", paste(format(off), collapse = ", ")), "$date or the sample code is wrong")
      odd <- z[nchar(sub(rx, "\\2", z)) != w]
      if (length(odd)) at(i, who[i], paste0("sample number not ", w, " digits: ", paste(odd, collapse = ", ")),
        paste(paste0(sub(rx, "\\1", odd), sprintf(paste0("%0", w, "d"), as.integer(sub(rx, "\\2", odd))), sub(rx, "\\3\\4\\5\\6", odd)), collapse = ", ")) }
  }
  ## --- net ARUs
  if (!is.null(ac)) for (h in c("aru.serial", "microphone.serial")) {
    v <- ac[[h]]; tb <- sort(table(v[nzchar(v) & !grepl("[/;,]", v)]), decreasing = TRUE); lab <- if (h == "aru.serial") "ARU serial" else "microphone serial"
    for (i in seq_len(nrow(ac))) { rec <- paste0(ac$aru.name[i], " (net ", ac$net[i], ")"); who2 <- function(p, s = "") add("net.acoustics", val(ac$site[i]), val(ac$date.monitoringnight[i]), rec, p, s, ac$globalid[i])
      if (!nzchar(v[i])) { who2(paste("no", lab)); next }
      if (grepl("[/;,]", v[i])) { pt <- trimws(strsplit(v[i], "[/;,]")[[1]]); pt <- ifelse(grepl("^[0-9]+$", pt), paste0(sub("[0-9].*$", "", v[i]), pt), pt); ok <- pt[pt %in% names(tb)]
        who2(paste0("two ", lab, "s: ", v[i]), if (length(ok) == 1) paste0(ok, "?") else ""); next }
      o <- names(tb)[tb >= 3 & names(tb) != v[i]]; if (tb[[v[i]]] > 1 || !length(o)) next
      k <- utils::adist(toupper(v[i]), toupper(o))[1, ]; if (min(k) <= 2) who2(paste(lab, v[i], "is used once"), paste0(o[which.min(k)], "?")) }
  }
  ## --- telemetry
  fq <- function(v) round(num(v), 3)
  if (!is.null(tl)) for (f in unique(fq(tl$transmitter.frequency))) {
    r <- which(fq(tl$transmitter.frequency) %in% f); b <- if (is.null(bc)) integer(0) else which(fq(bc$transmitter.frequency) %in% f); rec <- if (is.na(f)) "no frequency" else paste("transmitter", fm(f)); tx <- function(p, s = "") add("telemetry", if (length(b)) bc$site[b[1]] else "", tl$date[r[1]], rec, p, s, tl$globalid[r[1]])
    if (is.na(f) || !length(b)) { tx(paste(length(r), "telemetry record(s), no bat with this transmitter")); next }
    if (any(toupper(tl$species.code[r]) != toupper(bc$species.code[b[1]]))) tx(paste0("species ", paste(unique(tl$species.code[r]), collapse = ", "), ", the bat is ", bc$species.code[b[1]]), "check the species")
    dc <- unique(tl$date.capture[r]); dc <- dc[nzchar(dc) & !dc %in% c(bc$date[b], bc$date.monitoringnight[b])]
    if (length(dc)) tx(paste0("capture date ", paste(dc, collapse = ", "), ", the bat was caught ", bc$date[b[1]]), "check $date.capture") }
  if (!is.null(bc)) for (i in which(!is.na(fq(bc$transmitter.frequency)))) if (!fq(bc$transmitter.frequency[i]) %in% fq(tl$transmitter.frequency)) add("telemetry", bc$site[i], bc$date.monitoringnight[i], paste("transmitter", bc$transmitter.frequency[i]), "put on a bat, no telemetry record", "", bc$globalid[i])
  ## --- sheets whose parent record is missing
  for (t in intersect(c("additional.net", "net.acoustics", "bat.photo"), names(x))) for (i in which(is.na(x[[t]]$site))) add(t, "", "", paste("parent", x[[t]]$parentglobalid[i]), "its parent record is not in the forms", "", x[[t]]$globalid[i])
  d <- do.call(rbind, out)
  if (is.null(d)) return(data.frame(tab = character(0), site = character(0), date.monitoringnight = character(0), record = character(0), problem = character(0), suggestion = character(0), globalid = character(0), stringsAsFactors = FALSE))
  d <- d[!duplicated(d), , drop = FALSE]; d <- d[order(match(d$tab, c("capture.site", "net.list", "net.metadata", "additional.net", "net.acoustics", "bat.capture", "bat.photo", "telemetry")), d$site, d$date.monitoringnight), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' Number columns as numbers, working columns removed (internal)
#' @keywords internal
#' @noRd
s123.capture.numeric <- function(d) {
  d <- d[, !startsWith(names(d), "."), drop = FALSE]
  for (h in grep("length|height|mass|panels|_count|\\.count|temperature|illumination|capture\\.number|frequency|longitude|latitude|distance|^wind$|hours", names(d), value = TRUE)) {
    v <- as.character(d[[h]]); v[is.na(v)] <- ""; n <- suppressWarnings(as.numeric(v))
    if (!any(nzchar(v) & is.na(n))) d[[h]] <- n }
  d
}

#' Survey123 headers back on the tabs of a batz.prep_survey123.capture() workbook (internal)
#'
#' So \code{batz.generate_appendix.capture()} reads that workbook like the
#' original forms, also when \code{batz.prep_load.files()} loaded it (headers
#' with "_" for "."). A Survey123 header is left as it is.
#' @keywords internal
#' @noRd
s123.capture.unprep <- function(d, tab) {
  if (is.null(d)) return(d)
  key <- s123.capture.key; db <- batz.db("s123.forms.capture"); db <- db[db$tab == tab, , drop = FALSE]; form <- db[[ncol(db)]]
  i <- match(key(names(d)), key(db$batz.headers)); i[key(names(d)) %in% key(form)] <- NA
  names(d)[!is.na(i)] <- form[i[!is.na(i)]]
  d
}
