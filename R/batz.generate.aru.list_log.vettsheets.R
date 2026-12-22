#' ARU list worked out from log files and vetting sheets (no Survey123 forms)
#'
#' Makes the same ARU list as \code{batz.merge_sitevisit.acoustics(generate.arulist
#' = TRUE)} when the Survey123 site-visit forms were not done. The ARU names,
#' coordinates and deployment dates are worked out from the Song Meter log
#' files (\verb{*_A_Summary.txt}, \verb{*_B_Summary.txt}) and the vetting
#' sheets (\verb{*_FinalVetted.csv}). An ARU name with several deployments
#' gets one row for each.
#'
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. The project's name: first
#'   part of the file name, and \code{$sunregion} when \code{sunregion =
#'   "pooled"}. Blank = \code{"unknown.check"} (with a NOTE).
#' @param dir.load (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder searched for the
#'   log files and vetting sheets.
#'   \code{dir.load} may be one folder or several (e.g. \code{c(wd.in, wd.out)});
#'   every folder must exist, and a file found more than once is read once.
#' @param dir.sub (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Also search sub-folders of
#'   \code{dir.load}.
#' @param load.pattern (optional, default = \code{c("*A_Summary.txt", "*B_Summary.txt", "*_FinalVetted.csv")}) Character vector of file-name patterns (wildcards
#'   \code{*} and \code{?}), default \code{c("*A_Summary.txt",
#'   "*B_Summary.txt", "*_FinalVetted.csv")}; case ignored. Patterns for
#'   \code{.txt} files are read as log files, patterns for \code{.csv} files
#'   as vetting sheets; each pattern must end in one of the two.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the ARU list
#'   is written to (created if needed).
#' @param date.buffer (optional, default = \code{"1 month"}) \code{"1 month"} (default), \code{"none"},
#'   \code{"<N> month"} (e.g. \code{"2 month"}; \code{"month"} = \code{"1
#'   month"}) or \code{"year"}. Sets \code{$sunregion_date.start} and
#'   \code{$sunregion_date.end}. \code{"none"}: the row's own
#'   \code{$date.start} and \code{$date.end}. \code{"1 month"}: the first day
#'   of the month of the earliest \code{$date.start} in the list, and the last
#'   day of the month of the latest \code{$date.end}. \code{"<N> month"}: as
#'   \code{"1 month"}, extended by N - 1 more months at each end.
#'   \code{"year"}: January 1 of the year of the earliest \code{$date.start}
#'   and December 31 of the year of the latest \code{$date.end}.
#' @param netting_aru.names (optional, default = \code{NULL}) Character vector, default \code{NULL}. The
#'   \code{$aru.name}s of ARUs set up at the nets while capturing bats and
#'   taken down when capture finishes, e.g. \code{c("NET-LUNK-E",
#'   "NET-LUNK-W")} (case and outer spaces ignored). Their
#'   \code{$aru.schedule} is \code{"net.monitoring"}. A name not found in
#'   the files gives a NOTE.
#' @param netting_sheets (optional, default = \code{NULL}) Character vector, default \code{NULL}. File-name
#'   pattern(s) (wildcards \code{*} and \code{?}) of the vetting sheets that
#'   hold the net ARUs, e.g. \code{"*Acoustics_Net_*"}. Every ARU name in
#'   those sheets is added to \code{netting_aru.names}. Only files that also
#'   match a \code{.csv} \code{load.pattern} are looked at.
#' @param sunregion (optional, default = \code{"discrete"}) \code{"discrete"} (default) or \code{"pooled"}.
#'   \code{"discrete"}: \code{$sunregion} is the \code{$aru.name}, at the
#'   coordinates of its first deployment. \code{"pooled"}: \code{$sunregion}
#'   is the project name, at the central point (mean longitude and latitude)
#'   of all the ARU names.
#' @param time.zone (optional, default = \code{"America/New_York"}) Character, default \code{"America/New_York"}.
#'   \code{$time.zone} of every row.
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
#' @return Invisibly, a list: \code{$arulist} (the ARU list, with
#'   \code{$project.name} first), \code{$log} (one row per deployment:
#'   \code{$aru.name}, \code{$deployment} (1, 2, ... for each name),
#'   \code{$date.start}, \code{$date.end}, \code{$nights.count} (monitoring
#'   nights with a log or vetted record), \code{$data.source} (\code{"log
#'   file"}, \code{"vetting sheet"} or \code{"log file; vetting sheet"}),
#'   \code{$log.records}, \code{$vetted.records}, \code{$filepath} (its log
#'   files), \code{$aru.schedule}, \code{$schedule.nights} (nights that fit it
#'   of the nights compared, e.g. \code{"12 of 12"}) and
#'   \code{$schedule.from} (\code{"netting input"} or \code{"log file"})) and \code{$file.arulist} (the file written, \code{NA} when not
#'   saved).
#'
#' @details
#' \strong{Workflow.} \code{batz.generate.aru.list_log.vettsheets()} ->
#' \code{\link{batz.generate_suntimes.arulist}()} /
#' \code{\link{batz.merge_vetted.acoustics}()} ->
#' \code{\link{batz.generate.pltfr_bat.calls}()} -> \code{batz.plot.*}. Used
#' in place of \code{\link{batz.merge_sitevisit.acoustics}()} when there are
#' no Survey123 forms.
#'
#' \strong{Columns.} \code{$aru.name}, \code{$aru.label}, \code{$aru.site}
#' (the ARU name; see "Shared sites"), \code{$longitude}, \code{$latitude},
#' \code{$date.start}, \code{$date.end}, \code{$aru.schedule},
#' \code{$time.zone}, \code{$sunregion}, \code{$sunregion.longitude},
#' \code{$sunregion.latitude}, \code{$sunregion_date.start},
#' \code{$sunregion_date.end}. Dates are m/d/Y, e.g. \code{6/26/2026}.
#' \itemize{
#'   \item \code{$aru.name}: the file name up to the first \code{_} (log
#'     file name; recording name in the vetting sheet). Case is ignored when
#'     matching names.
#'   \item \code{$longitude}, \code{$latitude}: the coordinates recorded most
#'     often in the deployment's log files, else in the vetting sheet.
#'     Coordinates of 0, 0 are not used.
#'   \item \code{$date.start}: the first monitoring night (noon to noon) with
#'     a record.
#'   \item \code{$date.end}: the calendar date of the last record, so an ARU
#'     that last recorded at 05:14 on 6/23 ends 6/23.
#' }
#' These are the dates the ARU was recording. It may have been put out
#' earlier or picked up later than that.
#'
#' \strong{Several deployments.} Log files show every night an ARU ran, so
#' they decide the deployments:
#' \itemize{
#'   \item Two log files of one name are the same deployment when no night is
#'     missing between them and they are within 100 m (e.g. the A and B card,
#'     or a card change). Otherwise they are separate deployments.
#'   \item Within one log file, a new deployment starts after more than 7
#'     nights without a record, or when the coordinates move over 100 m. A
#'     shorter gap is taken as the ARU not running.
#'   \item Vetted recordings on the night before or after a deployment
#'     lengthen it. Vetted recordings on other nights without a log file are
#'     deployments of their own, split at gaps of more than 7 nights or moves
#'     over 100 m, and are named in a NOTE: a vetting sheet only shows nights
#'     with recordings, so their real dates may be wider.
#' }
#' Every row of one \code{$aru.name} has the same \code{$sunregion.longitude}
#' and \code{$sunregion.latitude} (its first deployment's), so
#' \code{\link{batz.generate_suntimes.arulist}} gives its deployments the
#' same sun times each night.
#' A NOTE names ARUs whose deployments are more than 1 km apart.
#'
#' \strong{Shared sites (\code{$aru.site}).} ARU names that were at the same
#' place at different times get the same \code{$aru.site}; each keeps its own
#' \code{$aru.label}. They must be within 100 m of each other, never deployed
#' at the same time, and have names starting with the same 3 characters; net
#' ARUs (\code{netting_aru.names}, \code{netting_sheets}) are left out. The
#' site is the first deployment's name without its ending number (e.g.
#' \code{VVIEW003} and \code{VVIEW013} = \code{VVIEW}), or its whole name when
#' an ARU at another place would give the same text. A NOTE lists them.
#'
#' \strong{Recording schedule (\code{$aru.schedule}).}
#' \itemize{
#'   \item Net ARUs (\code{netting_aru.names}, \code{netting_sheets}):
#'     \code{"net.monitoring"}.
#'   \item Other ARUs: the times in the deployment's log files are compared,
#'     night by night, with every schedule of the \code{aru.scheduals} tab of
#'     Batz_reference_db. A night fits a schedule when at least 90% of the
#'     minutes recorded or scheduled are in both. With 3 nights or more the
#'     first and last are left out (put out late, batteries running down). The
#'     schedule with the most fitting nights is used when it fits at least
#'     80% of them.
#'   \item Blank, with a NOTE, when no schedule fits, or when there is no log
#'     file: a vetting sheet shows when bats were recorded, not when the ARU
#'     was on.
#' }
#'
#' \strong{File.} \verb{<project.name>_<YYYYMMDDHHMMSS>.arulist.xlsx}, tabs
#' \code{data} (the ARU list), \code{function.inputs} (one row per input:
#' \code{$input}, \code{$value.entered}, \code{$value.used}) and \code{log}
#' (everything the function printed, then \code{$log}). Check the \code{log}
#' tab before using the list: a test recording made before the ARU went out
#' can appear as a deployment.
#'
#' Log files are read as in \code{\link{batz.merge_sm.logfiles}} (SM4 and
#' SM5) and vetting sheets as in \code{\link{batz.merge_vetted.acoustics}}.
#'
#' @seealso \code{\link{batz.merge_sitevisit.acoustics}},
#'   \code{\link{batz.generate_suntimes.arulist}}
#'
#' @examples
#' \dontrun{
#' al <- batz.generate.aru.list_log.vettsheets(
#'   project.name = "KAWW",
#'   dir.load = "C:/data/1Raw",
#'   dir.save = "C:/data/2Summary",
#'   netting_sheets = "*Acoustics_Net_*")
#' al$arulist
#' }
#'
#' @export
batz.generate.aru.list_log.vettsheets <- function(project.name = batz.util_session.default("project.name", ""),
                                                  dir.load = getwd(),
                                                  dir.sub = TRUE,
                                                  load.pattern = c("*A_Summary.txt",
                                                                   "*B_Summary.txt",
                                                                   "*_FinalVetted.csv"),
                                                  save.auto = TRUE,
                                                  dir.save = getwd(),
                                                  date.buffer = "1 month",
                                                  netting_aru.names = NULL,
                                                  netting_sheets = NULL,
                                                  sunregion = "discrete",
                                                  time.zone = "America/New_York",
                                                  beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.generate.aru.list_log.vettsheets"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"

  ## --- 1. inputs -------------------------------------------------------------
  nb <- sitevisit.date.buffer(date.buffer)                       # stops on an unusable value, before any work
  sunregion <- tolower(trimws(as.character(sunregion[1])))
  if (!sunregion %in% c("discrete", "pooled")) stop('sunregion must be "discrete" or "pooled".', call. = FALSE)
  if (length(project.name) > 1) stop(FN, ": project.name must be one project name - run the function once per project.", call. = FALSE)
  pj <- if (!length(project.name) || is.na(project.name)) "" else trimws(as.character(project.name))
  if (!nzchar(pj)) {
    pj <- "unknown.check"
    cat("NOTE: ", FN, ' - no project.name given, "unknown.check" used.\n', sep = "")
  }
  is.csv <- grepl("\\.csv\\*?$", load.pattern, ignore.case = TRUE)
  is.txt <- grepl("\\.txt\\*?$", load.pattern, ignore.case = TRUE)
  if (!length(load.pattern) || any(!is.csv & !is.txt))
    stop(FN, ": every load.pattern must end in .txt (log files) or .csv (vetting sheets) - not: ",
         paste(load.pattern[!is.csv & !is.txt], collapse = ", "), call. = FALSE)

  given <- function(x) { x <- trimws(as.character(unlist(x))); x[!is.na(x) & nzchar(x)] }
  netting_aru.names <- given(netting_aru.names); netting_sheets <- given(netting_sheets)

  ## --- 2. log files and vetting sheets -> one table of records each -----------
  lg <- if (any(is.txt)) arulist.read.logs(dir.load, dir.sub, load.pattern[is.txt], FN) else arulist.no.records()
  vt <- if (any(is.csv)) arulist.read.vetted(dir.load, dir.sub, load.pattern[is.csv], FN) else arulist.no.records()
  if (!nrow(lg) && !nrow(vt))
    stop(FN, ": no usable log file or vetting sheet in ", util_dir.label(dir.load), " for load.pattern: ",
         paste(load.pattern, collapse = ", "), call. = FALSE)

  ## --- 3. deployments of each ARU name ----------------------------------------
  key <- function(x) tolower(trimws(x))
  nm <- c(lg$aru.name, vt$aru.name); nm <- nm[!duplicated(key(nm))]
  nm <- nm[order(tolower(nm))]
  ## net ARUs: the names given, plus every name in the netting_sheets
  if (length(netting_sheets)) {
    vf <- unique(vt$filepath)
    hit <- vf[grepl(paste(utils::glob2rx(netting_sheets), collapse = "|"), basename(vf), ignore.case = TRUE)]
    if (length(hit)) {
      add <- unique(vt$aru.name[vt$filepath %in% hit])
      cat("Netting sheets: ", paste(basename(hit), collapse = "; "), " - ", length(add), " ARU name(s): ", paste(sort(add), collapse = ", "), "\n", sep = "")
      netting_aru.names <- c(netting_aru.names, add)
    } else cat("NOTE: no vetting sheet read matches netting_sheets (", paste(netting_sheets, collapse = ", "), ").\n", sep = "")
  }
  netting_aru.names <- netting_aru.names[!duplicated(key(netting_aru.names))]
  lost <- netting_aru.names[!key(netting_aru.names) %in% key(nm)]
  if (length(lost)) cat("NOTE: netting_aru.names not found in the files: ", paste(lost, collapse = ", "), "\n", sep = "")

  sch <- sitevisit.schedules()                                   # Batz_reference_db tab aru.scheduals
  dep <- do.call(rbind, lapply(nm, function(a) {
    d <- arulist.deployments(lg[key(lg$aru.name) == key(a), , drop = FALSE], vt[key(vt$aru.name) == key(a), , drop = FALSE])
    recs <- attr(d, "log.records")
    s <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) {
      if (key(a) %in% key(netting_aru.names)) return(data.frame(aru.schedule = "net.monitoring", schedule.nights = "", schedule.from = "netting input"))
      arulist.schedule(recs[[i]], d$latitude[i], d$longitude[i], time.zone[1], sch)
    }))
    data.frame(aru.name = a, deployment = seq_len(nrow(d)), d, s, stringsAsFactors = FALSE)
  }))
  rownames(dep) <- NULL

  ## --- 4. the ARU list ---------------------------------------------------------
  al <- data.frame(project.name = pj, aru.name = dep$aru.name, aru.label = dep$aru.name,
                   aru.site = arulist.sites(dep, key(netting_aru.names)),
                   longitude = round(dep$longitude, 8), latitude = round(dep$latitude, 8),
                   date.start = dep$date.start, date.end = dep$date.end,
                   aru.schedule = dep$aru.schedule, time.zone = time.zone[1], stringsAsFactors = FALSE)
  ## one sun region point per ARU name (its first deployment with coordinates), so sun times are not doubled
  xy <- !is.na(al$longitude) & !is.na(al$latitude)
  first <- vapply(al$aru.name, function(a) { i <- which(al$aru.name == a & xy); if (length(i)) i[1] else NA_integer_ }, integer(1))
  al <- sitevisit.arulist.region(al, sunregion, nb)
  if (sunregion == "discrete") {
    al$sunregion.longitude <- al$longitude[first]; al$sunregion.latitude <- al$latitude[first]
  } else {
    one <- unique(first[!is.na(first)])
    al$sunregion.longitude <- if (length(one)) round(mean(al$longitude[one]), 8) else NA_real_
    al$sunregion.latitude  <- if (length(one)) round(mean(al$latitude[one]), 8) else NA_real_
  }
  al <- al[, c("project.name", "aru.name", "aru.label", "aru.site", "longitude", "latitude", "date.start", "date.end", "aru.schedule",
               "time.zone", "sunregion", "sunregion.longitude", "sunregion.latitude", "sunregion_date.start", "sunregion_date.end")]

  i <- which(!duplicated(al$aru.name) & al$aru.site %in% al$aru.site[al$aru.site != al$aru.name])
  if (length(i)) cat("NOTE: ARU names at the same place at different times share an $aru.site (each keeps its own $aru.label) - check: ",
                     paste(vapply(split(al$aru.name[i], al$aru.site[i]), paste, "", collapse = ", "), "=", unique(sort(al$aru.site[i])), collapse = "; "), "\n", sep = "")

  ## --- 5. NOTEs ------------------------------------------------------------------
  show <- function(i) paste(sprintf("%s (%s to %s)", al$aru.name[i], al$date.start[i], al$date.end[i]), collapse = "; ")
  rp <- which(al$aru.name %in% al$aru.name[dep$deployment == 2])
  if (length(rp)) cat("NOTE: ", length(unique(al$aru.name[rp])), " ARU name(s) with several deployments, one row each: ", show(rp), "\n", sep = "")
  i <- which(dep$data.source == "vetting sheet")
  if (length(i)) cat("NOTE: no log file for ", length(i), " deployment(s) - dates are the first and last vetted recording, the ARU may have run longer: ",
                     show(i), "\n", sep = "")
  i <- which(dep$data.source == "log file" & nrow(vt) > 0)
  if (length(i)) cat("NOTE: no vetted recordings for ", length(i), " deployment(s) in the log files: ", show(i), "\n", sep = "")
  if (any(!xy)) cat("NOTE: no coordinates for ", sum(!xy), " deployment(s) - left blank: ", show(which(!xy)), "\n", sep = "")
  far <- which(xy & !is.na(first) & arulist.metres(al$latitude, al$longitude, al$latitude[first], al$longitude[first]) > 1000)
  if (length(far)) cat("NOTE: ", length(far), " deployment(s) over 1 km from the first deployment of the same ARU name - check the name: ",
                       show(far), "\n", sep = "")
  i <- which(dep$xy.differ)
  if (length(i)) cat("NOTE: log file and vetting sheet coordinates are over 100 m apart for ", length(i), " deployment(s), the log file's are used: ",
                     show(i), "\n", sep = "")

  i <- which(!nzchar(dep$aru.schedule) & dep$log.records == 0)
  if (length(i)) cat("NOTE: no $aru.schedule for ", length(i), " deployment(s) without a log file - left blank: ", show(i), "\n", sep = "")
  i <- which(!nzchar(dep$aru.schedule) & dep$log.records > 0)
  if (length(i)) cat("NOTE: no $aru.schedule for ", length(i), " deployment(s), the log file fits no schedule in aru.scheduals - left blank ",
                     "(net ARUs: give them in netting_aru.names or netting_sheets): ", show(i), "\n", sep = "")

  ## --- 6. save --------------------------------------------------------------------
  log <- dep[, c("aru.name", "deployment", "date.start", "date.end", "nights.count", "data.source", "log.records", "vetted.records",
                 "aru.schedule", "schedule.nights", "schedule.from", "filepath")]
  log$date.start <- al$date.start; log$date.end <- al$date.end
  cat(FN, ": ", nrow(al), " deployment(s) of ", length(nm), " ARU name(s)\n", sep = "")
  print(log[, setdiff(names(log), "filepath")], row.names = FALSE)
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  lead <- gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", pj))
  file <- file.path(dir.save, paste0(lead, "_", format(Sys.time(), "%Y%m%d%H%M%S"), ".arulist.xlsx"))
  file <- sv$xlsx(list(arulist = al[, setdiff(names(al), "project.name"), drop = FALSE], log = log), file)

  invisible(list(arulist = al, log = log, file.arulist = file))
  })
}


#' Records table used to work out deployments (internal)
#'
#' One row per log-file or vetted record: \code{$aru.name},
#' \code{$date} (calendar date), \code{$night} (monitoring night, noon to
#' noon), \code{$secs} (seconds from that noon, clock time), \code{$latitude},
#' \code{$longitude}, \code{$filepath}.
#' \code{arulist.no.records()} is the empty table and
#' \code{arulist.records()} builds it from date and time text; rows whose
#' date or time cannot be read (e.g. a header line repeated inside a log
#' file) are left out, coordinates of 0, 0 are blank.
#' @keywords internal
#' @noRd
arulist.no.records <- function() {
  data.frame(aru.name = character(0), date = as.Date(character(0)), night = as.Date(character(0)), secs = numeric(0), latitude = numeric(0),
             longitude = numeric(0), filepath = character(0), stringsAsFactors = FALSE)
}
arulist.records <- function(aru.name, date, time, latitude, longitude, filepath) {
  day <- sitevisit.to.date(date)
  hms <- gsub("[^0-9]", "", sub("^([0-9]):", "0\\1:", trimws(as.character(time))))      # 19:53:59 or 195359
  part <- function(i) suppressWarnings(as.integer(substr(hms, i, i + 1)))
  hr <- part(1); mi <- part(3); se <- part(5); mi[is.na(mi)] <- 0L; se[is.na(se)] <- 0L
  lat <- suppressWarnings(as.numeric(latitude)); lon <- suppressWarnings(as.numeric(longitude))
  none <- is.na(lat) | is.na(lon) | (lat == 0 & lon == 0)
  lat[none] <- NA; lon[none] <- NA
  d <- data.frame(aru.name = trimws(as.character(aru.name)), date = day, night = day - ifelse(!is.na(hr) & hr < 12, 1, 0),
                  secs = (hr * 3600 + mi * 60 + se - 43200) %% 86400,
                  latitude = lat, longitude = lon, filepath = as.character(filepath), stringsAsFactors = FALSE)
  d[!is.na(day) & !is.na(hr) & !is.na(d$aru.name) & nzchar(d$aru.name), , drop = FALSE]
}

#' Log files as a records table (internal)
#' @keywords internal
#' @noRd
arulist.read.logs <- function(dir.load, dir.sub, load.pattern, FN) {
  out <- sm.logfile.merge(dir.load, dir.sub, load.pattern, duplicates.remove = FALSE,
                          versions.keep = names(sm.logfile.schemas()), caller.name = FN)
  if (!nrow(out$log)) return(arulist.no.records())
  bad <- out$log[out$log$load.status != "Success", , drop = FALSE]
  if (nrow(bad)) cat("NOTE: ", nrow(bad), " log file(s) not read: ", paste0(bad$filename, " (", bad$reason, ")", collapse = "; "), "\n", sep = "")
  ok <- out$log[out$log$load.status == "Success", , drop = FALSE]
  d <- do.call(rbind, c(list(arulist.no.records()), lapply(names(out$data), function(v) {
    x <- out$data[[v]]
    if (!nrow(x)) return(NULL)
    f <- ok[ok$version == v, , drop = FALSE]                      # rows are merged in file order: file of each row
    arulist.records(x$aru.name, x$date, x$time, x$latitude, x$longitude, rep(f$filepath, f$records))
  })))
  rownames(d) <- NULL
  d
}

#' Vetting sheets as a records table (internal)
#'
#' Read with \code{batz.merge_vetted.acoustics()} (nothing saved, its
#' printed lines not shown), so every header layout it accepts works here.
#' @keywords internal
#' @noRd
arulist.read.vetted <- function(dir.load, dir.sub, load.pattern, FN) {
  files <- util_files.list(dir.load, pattern = paste(utils::glob2rx(load.pattern), collapse = "|"), dir.sub = dir.sub, FN = FN)
  if (!length(files)) { cat("No vetting sheets matching load.pattern found.\n"); return(arulist.no.records()) }
  ## one sheet at a time, so each record keeps its $filepath (? for any character a file pattern could misread)
  got <- lapply(files, function(f) {
    r <- NULL
    utils::capture.output(r <- batz.merge_vetted.acoustics(project.name = "", dir.load = dirname(f), dir.sub = FALSE,
                                                           load.pattern = gsub("[^A-Za-z0-9_. -]", "?", basename(f)),
                                                           save.auto = FALSE, log.file = TRUE, vetting.summary = FALSE))
    v <- r[["vetted.merged"]]
    if (is.data.frame(v) && nrow(v)) v$filepath <- f
    list(v = v, log = r$vetted.merged_log.file)
  })
  bad <- do.call(rbind, lapply(got, `[[`, "log"))
  if (is.data.frame(bad) && nrow(bad))
    cat("NOTE: ", nrow(bad), " vetting sheet(s) not read: ",
        paste0(basename(bad$filepath), " (", bad$reason, ifelse(bad$headers.missing == "none", "", paste0(": ", bad$headers.missing)), ")", collapse = "; "),
        "\n", sep = "")
  v <- do.call(rbind, Filter(function(z) is.data.frame(z) && nrow(z) > 0, lapply(got, `[[`, "v")))
  if (is.null(v)) v <- data.frame()
  if (nrow(v)) v <- v[!duplicated(v[setdiff(names(v), "filepath")]), , drop = FALSE]      # the same sheet in two folders counts once
  cat("Vetting sheets: ", length(files) - if (is.data.frame(bad)) nrow(bad) else 0, " of ", length(files), " read (", nrow(v), " rows)\n", sep = "")
  if (!nrow(v)) return(arulist.no.records())
  d <- arulist.records(v$aru.name, v$date, v$time, v[[intersect(c("latitude", "lat"), names(v))[1]]], v$longitude, v$filepath)
  if (nrow(d) < nrow(v)) cat("NOTE: ", nrow(v) - nrow(d), " vetted row(s) not used - no ARU name, date and time in the file name.\n", sep = "")
  d
}

#' Distance in metres between points (internal)
#' @keywords internal
#' @noRd
arulist.metres <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  h <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  2 * 6371000 * asin(pmin(1, sqrt(h)))
}

#' Deployments of one ARU name (internal)
#'
#' \code{lg} and \code{vt} are the ARU's log and vetted records
#' (\code{arulist.records()}). See \code{@details}, "Several deployments", of
#' \code{batz.generate.aru.list_log.vettsheets()}. Returns one row per
#' deployment in date order: \code{$date.start}, \code{$date.end},
#' \code{$longitude}, \code{$latitude}, \code{$nights.count},
#' \code{$data.source}, \code{$log.records}, \code{$vetted.records},
#' \code{$filepath}, \code{$xy.differ}; attribute \code{log.records}: the log
#' records of each row.
#' @keywords internal
#' @noRd
arulist.deployments <- function(lg, vt, gap.nights = 7, move.metres = 100) {
  ## coordinates recorded most often (lat, lon)
  usual <- function(d) {
    d <- d[!is.na(d$latitude) & !is.na(d$longitude), , drop = FALSE]
    if (!nrow(d)) return(c(NA_real_, NA_real_))
    k <- paste(d$latitude, d$longitude)
    i <- match(names(which.max(table(factor(k, levels = unique(k))))), k)
    c(d$latitude[i], d$longitude[i])
  }
  moved <- function(a, b) { m <- arulist.metres(a[1], a[2], b[1], b[2]); !is.na(m) && m > move.metres }
  ## records split at gaps of more than gap.nights nights and at moves
  split.run <- function(d) {
    nights <- sort(unique(d$night)); grp <- integer(length(nights)); g <- 1L; at <- c(NA_real_, NA_real_)
    for (i in seq_along(nights)) {
      here <- usual(d[d$night == nights[i], , drop = FALSE])
      if (i > 1 && (as.numeric(nights[i] - nights[i - 1]) - 1 > gap.nights || moved(at, here))) { g <- g + 1L; at <- c(NA_real_, NA_real_) }
      if (is.na(at[1])) at <- here
      grp[i] <- g
    }
    unname(split(d, grp[match(d$night, nights)]))
  }
  first.night <- function(L) vapply(L, function(d) as.numeric(min(d$night)), numeric(1))

  ## log files: split each, then join runs with no night missing between them at the same place
  runs <- list()
  if (nrow(lg)) for (f in unique(lg$filepath)) runs <- c(runs, split.run(lg[lg$filepath == f, , drop = FALSE]))
  runs <- runs[order(first.night(runs))]
  dep <- list()
  for (r in runs) {
    n <- 0L
    for (k in rev(seq_along(dep))) if (as.numeric(min(r$night) - max(dep[[k]]$night)) <= 1 && !moved(usual(dep[[k]]), usual(r))) { n <- k; break }
    if (n) dep[[n]] <- rbind(dep[[n]], r) else dep[[length(dep) + 1L]] <- r
  }
  dep <- lapply(dep, function(d) list(lg = d, vt = vt[0, , drop = FALSE], from = min(d$night), to = max(d$night)))

  ## vetted records: into the deployment of their night, or the one a night away
  left <- rep(TRUE, nrow(vt))
  for (pass in c(0, 1)) for (nt in unique(as.numeric(vt$night[left]))) {
    i <- which(left & as.numeric(vt$night) == nt)
    here <- usual(vt[i, , drop = FALSE])
    fit <- which(vapply(dep, function(p) nt >= as.numeric(p$from) - pass && nt <= as.numeric(p$to) + pass, logical(1)))
    if (length(fit) > 1) { same <- fit[!vapply(fit, function(k) moved(usual(dep[[k]]$lg), here), logical(1))]; if (length(same)) fit <- same }
    if (pass == 1) fit <- fit[!vapply(fit, function(k) moved(usual(dep[[k]]$lg), here), logical(1))]
    if (length(fit)) { dep[[fit[1]]]$vt <- rbind(dep[[fit[1]]]$vt, vt[i, , drop = FALSE]); left[i] <- FALSE }
  }
  if (any(left)) dep <- c(dep, lapply(split.run(vt[left, , drop = FALSE]), function(d) list(lg = lg[0, , drop = FALSE], vt = d)))

  out <- do.call(rbind, lapply(dep, function(p) {
    a <- usual(p$lg); b <- usual(p$vt); xy <- if (is.na(a[1])) b else a
    data.frame(date.start = min(c(p$lg$night, p$vt$night)), date.end = max(c(p$lg$date, p$vt$date)), longitude = xy[2], latitude = xy[1],
               nights.count = length(unique(c(p$lg$night, p$vt$night))),
               data.source = paste(c("log file", "vetting sheet")[c(nrow(p$lg) > 0, nrow(p$vt) > 0)], collapse = "; "),
               log.records = nrow(p$lg), vetted.records = nrow(p$vt), filepath = paste(unique(p$lg$filepath), collapse = "; "),
               xy.differ = moved(a, b), stringsAsFactors = FALSE)
  }))
  o <- order(out$date.start, out$date.end)
  out <- out[o, , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "log.records") <- lapply(dep, `[[`, "lg")[o]
  out
}

#' Site of each deployment (internal)
#'
#' \code{dep}: one row per deployment (\code{$aru.name}, \code{$date.start},
#' \code{$date.end}, \code{$latitude}, \code{$longitude}); \code{net}: lower-case
#' names of the net ARUs. See \code{@details}, "Shared sites", of
#' \code{batz.generate.aru.list_log.vettsheets()}.
#' @keywords internal
#' @noRd
arulist.sites <- function(dep, net = character(0), same.metres = 100) {
  nm <- unique(dep$aru.name[order(dep$date.start)])
  nm <- nm[!tolower(trimws(nm)) %in% net]
  base <- function(x) sub("[-_. ]*[0-9]+$", "", x)
  same <- function(a, b) {                                       # all deployments of a against all of b
    if (tolower(substr(a, 1, 3)) != tolower(substr(b, 1, 3))) return(FALSE)
    x <- dep[dep$aru.name == a, , drop = FALSE]; y <- dep[dep$aru.name == b, , drop = FALSE]
    g <- expand.grid(i = seq_len(nrow(x)), j = seq_len(nrow(y)))
    m <- arulist.metres(x$latitude[g$i], x$longitude[g$i], y$latitude[g$j], y$longitude[g$j])
    all(!is.na(m) & m <= same.metres) && !any(x$date.start[g$i] < y$date.end[g$j] & y$date.start[g$j] < x$date.end[g$i])
  }
  grp <- list()
  for (a in nm) {
    k <- which(vapply(grp, function(g) all(vapply(g, same, logical(1), b = a)), logical(1)))
    if (length(k)) grp[[k[1]]] <- c(grp[[k[1]]], a) else grp[[length(grp) + 1L]] <- a
  }
  out <- dep$aru.name
  for (g in grp) if (length(g) > 1) {
    b <- base(g[1]); other <- setdiff(unique(dep$aru.name), g)
    if (nchar(b) < 3 || tolower(b) %in% tolower(c(other, base(other)))) b <- g[1]
    out[dep$aru.name %in% g] <- b
  }
  out
}

#' Recording schedule of one deployment, from its log records (internal)
#'
#' \code{lg}: the deployment's log records (\code{arulist.records()});
#' \code{sch}: \code{sitevisit.schedules()}. See \code{@details}, "Recording
#' schedule", of \code{batz.generate.aru.list_log.vettsheets()}. Schedules
#' switched on and off by hand (\code{set.up} / \code{take.down}) fit any
#' ARU, so they are never picked here. Returns one row:
#' \code{$aru.schedule} (blank: none fits), \code{$schedule.nights},
#' \code{$schedule.from}.
#' @keywords internal
#' @noRd
arulist.schedule <- function(lg, lat, lon, time.zone, sch, fit.night = 0.9, fit.all = 0.8) {
  res <- function(a = "", n = "", f = "") data.frame(aru.schedule = a, schedule.nights = n, schedule.from = f, stringsAsFactors = FALSE)
  if (is.null(lg) || !nrow(lg) || !nrow(sch)) return(res())
  nights <- sort(unique(lg$night))
  if (length(nights) >= 3) nights <- nights[-c(1, length(nights))]
  ## minutes from noon (1 to 1440) the ARU was on: checks up to 5 minutes apart are one run
  on.min <- function(from, to) { m <- logical(1440); a <- max(0, floor(from)); b <- min(1440, ceiling(to)); if (b > a) m[(a + 1):b] <- TRUE; m }
  seen <- lapply(nights, function(n) {
    s <- sort(lg$secs[lg$night == n]) / 60
    g <- cumsum(c(0, diff(s) > 5))
    Reduce(`|`, lapply(split(s, g), function(v) on.min(min(v), max(v) + 1)))
  })
  ## sunset / sunrise as clock minutes from the noon of each night; days: night - 1 to night + 1
  clock <- function(t, n) (as.numeric(as.POSIXct(format(t, "%Y-%m-%d %H:%M:%S", tz = time.zone), tz = "UTC")) - as.numeric(as.POSIXct(paste(n, "12:00:00"), tz = "UTC"))) / 60
  at <- function(x, n, days) {
    x <- gsub("\\s+", "", tolower(x))
    m <- regmatches(x, regexec("^(sunset|sunrise)([+-][0-9]+)?$", x))[[1]]
    if (length(m)) {
      if (is.na(lat) || is.na(lon)) return(NULL)
      return(clock(wu.sun.utc(days, lat, lon)[[m[2]]], n) + if (nzchar(m[3])) as.numeric(m[3]) else 0)
    }
    m <- regmatches(x, regexec("^([0-9]{1,2}):([0-9]{2})$", x))[[1]]
    if (length(m)) return(as.numeric(days - n) * 1440 + as.numeric(m[2]) * 60 + as.numeric(m[3]) - 720)
    NULL
  }
  due <- function(rows, n) {
    m <- logical(1440); days <- n + (-1:2)
    for (r in seq_len(nrow(rows))) {
      if (tolower(rows$time.on[r]) == "deployment" && tolower(rows$time.off[r]) == "recovery") { m[] <- TRUE; next }
      a <- at(rows$time.on[r], n, days); b <- at(rows$time.off[r], n, days)
      if (is.null(a) || is.null(b)) return(NULL)                  # times this check cannot read
      cyc <- regmatches(tolower(rows$recording.interval[r]), regexec("^([0-9]+)on([0-9]+)off$", tolower(rows$recording.interval[r])))[[1]]
      for (s in a[!is.na(a)]) {
        e <- b[!is.na(b) & b > s]
        if (!length(e)) next
        e <- min(e)
        if (length(cyc)) { for (q in seq(s, e, by = sum(as.numeric(cyc[2:3])))) m <- m | on.min(q, min(e, q + as.numeric(cyc[2]))) }
        else m <- m | on.min(s, e)
      }
    }
    m
  }
  best <- c(0, 0); pick <- ""
  for (nm in unique(sch$aru.schedule)) {
    rows <- unique(sch[sch$aru.schedule == nm, c("time.on", "time.off", "recording.interval"), drop = FALSE])
    f <- vapply(seq_along(nights), function(i) { d <- due(rows, nights[i]); if (is.null(d) || !any(d | seen[[i]])) 0 else sum(d & seen[[i]]) / sum(d | seen[[i]]) }, numeric(1))
    now <- c(sum(f >= fit.night), mean(f))
    if (now[1] > best[1] || (now[1] == best[1] && now[1] > 0 && now[2] > best[2])) { best <- now; pick <- nm }
  }
  if (!nzchar(pick) || best[1] / length(nights) < fit.all) return(res())
  res(pick, sprintf("%d of %d", as.integer(best[1]), length(nights)), "log file")
}
