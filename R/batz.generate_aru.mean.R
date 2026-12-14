#' Bat passes per night for each species across a set of ARUs
#'
#' For each set of ARUs and each monitoring night, counts the passes of each
#' species, lists the ARUs that were deployed, active (recorded anything) and
#' detected the species that night, and gives the mean passes per active
#' ARU. Nights when an ARU was deployed but recorded nothing (it failed) are
#' left out of the mean, so a failed ARU does not lower it. Saves an Excel
#' file with the tabs \code{data} (the ARU means), \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log} (everything the function printed, then its own log rows), \code{aru.list} (a copy of \code{aru.list}, when one is given).
#'
#' @param data (required) Data frame, or the path of a .csv or .xlsx file (Excel: its
#'   \code{data} tab, else its first tab that is not \code{function.inputs} or \code{log}), of vetted detections,
#'   one row per file (pass), e.g. the merged acoustics made by
#'   \code{\link{batz.merge_vetted.acoustics}}. Needs the \code{aru.id} and
#'   \code{vet.type} columns, \code{$date.monitoringnight} (or
#'   \code{$call.datetime}) and \code{$filename} (or
#'   \code{$call.datetime}). Headers are matched ignoring case and "." /
#'   "_" / spaces.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aru.list (optional, default = \code{NULL}) Optional data frame, or the path of a .csv or .xlsx file,
#'   of the project's ARUs (e.g. an \verb{*arulist.xlsx}): a column with the same
#'   name as the \code{aru.id} column used, \code{$date.start} and
#'   \code{$date.end}. When an ARU of the set is listed, its rows' dates
#'   (both days included; several rows are added together) say which nights
#'   it was deployed. Default \code{NULL}: the deployment of each ARU is
#'   taken from the data (its first to its last night with records).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. Written in
#'   \code{$project.name} and put first in the file name.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: save the Excel file. \code{FALSE}:
#'   nothing is saved. \code{"BOTH"}: saved and printed. \code{"print"}:
#'   printed only. \code{"generate <number>"}: the tables are created as an
#'   object in the R global environment instead.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the Excel file
#'   is saved in (created if needed).
#' @param aru.id (optional, default = \code{c("aru.label", "aru.name", "aru.serial")}) Column that names the ARUs (and the ARUs in
#'   \code{aru.set}). Default \code{c("aru.label", "aru.name",
#'   "aru.serial")}: the first of these in \code{data} that has any value.
#'   Give one name to use another column, or several to set the order. A
#'   blank (\code{""}) gives the default.
#' @param aru.set (optional, default = \code{""}) The ARUs to put together:
#'   \describe{
#'     \item{\code{""} (default)}{all ARUs in \code{data}, as one set named
#'       \code{set.name};}
#'     \item{a character vector}{those ARUs (one value may hold several
#'       separated by \code{";"}), as one set named \code{set.name};
#'       \code{"all"} or \code{"All ARUs"} (any case) = every ARU in
#'       \code{data} (set name: \code{set.name}, else that text);}
#'     \item{a data frame}{(or the path of a .csv / .xlsx file) one set per
#'       column: the first row is the set's name and the rows below are its
#'       ARUs. For a data frame read with headers (e.g.
#'       \code{readxl::read_excel()}), the column names are the first row.
#'       \code{set.name} is not used.}
#'   }
#'   ARUs are matched to the \code{aru.id} values ignoring case and spaces at
#'   the ends. A data-frame column whose ARUs are \code{"all"} / \code{"All
#'   ARUs"} also means every ARU. When none of a single set's ARUs is in
#'   \code{data}, or no set gives any rows, the function stops (no empty
#'   workbook is saved).
#' @param set.name (optional, default = \code{""}) Character, default \code{""}. Name of the set when
#'   \code{aru.set} is blank or a vector (e.g. \code{"Mine Entrance"}).
#' @param vet.type (optional, default = \code{c("manid.sb", "manid.kp", "manid", "autoid.sb", "autoid.kp")}) Column that holds the species. Default
#'   \code{c("manid.sb", "manid.kp", "manid", "autoid.sb", "autoid.kp")}:
#'   the first of these, in this order, that is in \code{data} (a column
#'   that is blank on every row counts as not there). That one column is
#'   used for every record; columns are never mixed, so records blank in it
#'   are not counted as a species (log). Give one name to use another
#'   column, or several to set the order. A blank (\code{""}) gives the
#'   default.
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
#' @details
#' \strong{One row} per set, monitoring night and species. The nights of a
#' set run from its first to its last night on which any of its ARUs was
#' deployed; nights when none was deployed are left out. The species of a
#' set are all \code{vet.type} values recorded by its ARUs (blank values are
#' not a species, but those records still show the ARU was active). Every
#' species has a row on every night, with \code{0} when no ARU detected it,
#' and each night also has an \code{"All Detections"} row (every record
#' with a species, except \code{NoID} and \code{noise}, as in
#' \code{\link{batz.generate.pltfr_bat}}).
#'
#' \strong{Columns} (in this order): \code{$project.name},
#' \code{$set.name}, \code{$date.monitoringnight}, \code{$spp.id} (the
#' species ID, from the \code{vet.type} column),
#' \code{$species.count} (passes of the species that night, from the active
#' ARUs; \code{NA} when no ARU was active), \code{$aru.set} (every ARU in the
#' set), \code{$aru.deployed} (the set's ARUs deployed that night),
#' \code{$aru.active} (the deployed ARUs with any record that night),
#' \code{$aru.detected} (the active ARUs with the species that night),
#' \code{$date.time_min} and \code{$date.time_max} (earliest and latest
#' detection of the species in the set that night, \code{YYYY-MM-DD
#' HH:MM:SS}, taken from the date and time in \code{$filename}, else
#' \code{$call.datetime}), and \code{$species.mean}
#' (\code{$species.count / length(unique($aru.active))}: passes per active
#' ARU), then the headers the plot functions read (as in
#' \code{\link{batz.generate.pltfr_bat}}): \code{$aru.name} (=
#' \code{$set.name}), \code{$date} (= \code{$date.monitoringnight}),
#' \code{$observation.count} (= \code{$species.mean}) and
#' \code{$detectors} (the number of active ARUs). The table can be given
#' straight to \code{\link{batz.plot.barline_meancalls.weather}} as
#' \code{data}. ARU lists are separated by \code{"; "}.
#'
#' \strong{Deployed.} With \code{aru.list}, an ARU listed there is deployed
#' between its \code{$date.start} and \code{$date.end}; records outside those
#' dates are not counted (log). An ARU of the set that is not in
#' \code{aru.list}, or with blank dates, is deployed from its first to its
#' last night with records (log). Without \code{aru.list} every ARU is
#' taken from the data.
#'
#' \strong{log} lists: the \code{aru.id} and \code{vet.type} used; records
#' with a blank \code{aru.id} or night (not used); records with a blank
#' species; ARUs of a set not found in \code{data}; ARUs not in
#' \code{aru.list} (and those that are); ARUs found active outside their
#' \code{aru.list} dates; and the deployed nights on which each ARU recorded
#' nothing.
#'
#' @return Invisibly, a list: \code{$aru.means} (the output data frame),
#'   \code{$function.inputs}, \code{$log} (data frames of those tabs) and
#'   \code{$file} (the saved file, \code{NA} when not saved).
#'   \code{aru.means} is also created in the calling environment. File
#'   written: \verb{[<project.name>_]aru.mean_<YYYYMMDDHHMMSS>.xlsx} in
#'   \code{dir.save}.
#'
#' @seealso \code{\link{batz.merge_vetted.acoustics}},
#'   \code{\link{batz.datawrangler_rename_arulist}}
#'
#' @examples
#' \dontrun{
#' merged <- read.csv("Norcross_aru.merged.acoustics.csv", check.names = FALSE)
#' ## all ARUs as one set
#' batz.generate_aru.mean(merged, project.name = "Norcross", set.name = "All ARUs")
#' ## one set of ARUs
#' batz.generate_aru.mean(merged, aru.set = c("Times Square", "Vinica Vale"),
#'                        project.name = "Norcross", set.name = "Ridge")
#' ## several sets: one column per set, set name in the first row
#' sets <- readxl::read_excel("subset.xlsx")
#' batz.generate_aru.mean(merged, aru.list = "Norcross.arulist.csv",
#'                        aru.set = sets, project.name = "Norcross")
#' }
#'
#' @export
batz.generate_aru.mean <- function(data,
                                   aru.list = NULL,
                                   project.name = util_session.default("project.name", ""),
                                   save.auto = TRUE,
                                   dir.save = getwd(),
                                   aru.id = c("aru.label", "aru.name", "aru.serial"),
                                   aru.set = "",
                                   set.name = "",
                                   vet.type = c("manid.sb", "manid.kp", "manid", "autoid.sb", "autoid.kp"),
                                   beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.generate_aru.mean")
  if (util_is.layered(aru.list)) aru.list <- util_df.layer(aru.list, "aru.list", "batz.generate_aru.mean")
  FN <- "batz.generate_aru.mean"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"
  blank <- function(v) is.null(v) || !length(v) || all(is.na(v) | !nzchar(trimws(as.character(v))))
  txt <- function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }
  key <- function(v) tolower(txt(v))
  one <- function(v) if (blank(v)) "" else trimws(as.character(v)[1])
  join <- function(v) paste(v, collapse = "; ")
  log <- data.frame(type = character(0), set.name = character(0), aru = character(0), message = character(0),
                    stringsAsFactors = FALSE)
  add.log <- function(type, msg, set = "", aru = "", note = TRUE) {
    log[nrow(log) + 1, ] <<- c(type, set, aru, msg)
    if (note) cat(sprintf("NOTE: %s - %s\n", FN, msg))
  }
  read.any <- function(x, what) {
    if (is.character(x) && length(x) == 1 && !is.na(x) && grepl("\\.(csv|xlsx?)$", x, ignore.case = TRUE)) {
      if (!file.exists(x)) stop(FN, ": ", what, " file not found: ", x, call. = FALSE)
      if (grepl("\\.csv$", x, ignore.case = TRUE) || what != "aru.set")    # data / aru.list: first data tab, like a CSV
        return(special.read.csv(x, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character"))
      return(as.data.frame(readxl::read_excel(x, col_names = FALSE, col_types = "text", .name_repair = "minimal"),
                           stringsAsFactors = FALSE))
    }
    x
  }

  ## ---- data --------------------------------------------------------------
  data <- read.any(data, "data")
  if (!is.data.frame(data) || !nrow(data)) stop(FN, ": data must be a data frame (or a .csv / .xlsx path) with at least one row.", call. = FALSE)
  names(data)[!nzchar(names(data))] <- paste0(".blank", which(!nzchar(names(data))))
  std <- standardize.headers(names(data))
  col.of <- function(v) { i <- match(standardize.headers(v), std); if (is.na(i)) NA_character_ else names(data)[i] }

  ## aru.id: first column of the order that has any value
  id.order <- if (blank(aru.id)) c("aru.label", "aru.name", "aru.serial") else txt(aru.id)[nzchar(txt(aru.id))]
  id.ok <- vapply(id.order, function(h) { cc <- col.of(h); !is.na(cc) && any(nzchar(txt(data[[cc]]))) }, logical(1))
  if (!any(id.ok)) stop(FN, ": none of the aru.id column(s) ", paste0("$", id.order, collapse = ", "),
                        " is in data with values. Columns: ", paste(names(data), collapse = ", "), call. = FALSE)
  id.name <- id.order[which(id.ok)[1]]; id.col <- col.of(id.name)
  skipped.id <- id.order[seq_len(which(id.ok)[1] - 1)]
  add.log("setting", sprintf("aru.id: $%s used%s.", id.name,
          if (length(skipped.id)) sprintf(" (%s not in data or blank)", paste0("$", skipped.id, collapse = ", ")) else ""), note = FALSE)

  ## vet.type: by order - the first column of the order that is in data (one column for every record, never mixed)
  vt.order <- if (blank(vet.type)) c("manid.sb", "manid.kp", "manid", "autoid.sb", "autoid.kp") else txt(vet.type)[nzchar(txt(vet.type))]
  vt.fill <- vapply(vt.order, function(h) { cc <- col.of(h); if (is.na(cc)) -1 else sum(nzchar(txt(data[[cc]]))) }, numeric(1))
  if (all(vt.fill <= 0)) stop(FN, ": none of the vet.type column(s) ", paste0("$", vt.order, collapse = ", "),
                              " is in data with values.", call. = FALSE)
  pick <- which(vt.fill > 0)[1]                   # a column that is all blank is read as not in data
  vt.name <- vt.order[pick]; vt.col <- col.of(vt.name)
  vt.why <- vapply(vt.order[seq_len(pick - 1)], function(h) sprintf("$%s %s", h, if (vt.fill[[h]] < 0) "not in data" else "blank on every row"),
                   character(1))
  add.log("setting", sprintf("vet.type: $%s used%s.", vt.name, if (length(vt.why)) sprintf(" (%s)", paste(vt.why, collapse = "; ")) else ""),
          note = length(vt.why) > 0)

  ## night and date-time of each record
  night <- rep(as.Date(NA), nrow(data))
  if (!is.na(cc <- col.of("date.monitoringnight"))) night <- sitevisit.to.date(data[[cc]])
  dt <- rep(as.POSIXct(NA, tz = "UTC"), nrow(data))
  if (!is.na(cc <- col.of("filename"))) {
    m <- regmatches(txt(data[[cc]]), regexec("([0-9]{8})_([0-9]{6})", txt(data[[cc]])))
    s <- vapply(m, function(x) if (length(x) == 3) paste(x[2], x[3]) else NA_character_, character(1))
    dt <- as.POSIXct(s, format = "%Y%m%d %H%M%S", tz = "UTC")
  }
  if (any(is.na(dt)) && !is.na(cc <- col.of("call.datetime"))) {
    alt <- as.POSIXct(txt(data[[cc]]), tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y/%m/%d %H:%M:%OS", "%m/%d/%Y %H:%M:%OS", "%m/%d/%Y %H:%M"),
                      optional = TRUE)
    n.alt <- sum(is.na(dt) & !is.na(alt))
    if (n.alt) add.log("data", sprintf("%d record(s) with no date and time in $filename - $call.datetime used.", n.alt))
    dt[is.na(dt)] <- alt[is.na(dt)]
  }
  if (any(is.na(night))) {                         # no night: the date of the call, less one day before 12:00
    alt <- as.Date(format(dt - 12 * 3600, "%Y-%m-%d", tz = "UTC"))
    if (all(is.na(night))) add.log("data", "no $date.monitoringnight - nights taken from the date and time of each call (calls before 12:00 count with the night before).")
    night[is.na(night)] <- alt[is.na(night)]
  }
  aru <- txt(data[[id.col]]); spp <- txt(data[[vt.col]])
  bad <- !nzchar(aru) | is.na(night)
  if (any(bad)) {
    oth <- setdiff(intersect(names(data), vapply(c("aru.name", "aru.label", "aru.serial"), col.of, character(1))), id.col)
    who <- if (length(oth)) unique(do.call(paste, c(lapply(data[bad, oth, drop = FALSE], txt), sep = "/"))) else character(0)
    add.log("data", sprintf("%d record(s) with a blank $%s or no readable night were not used%s%s.", sum(bad), id.name,
                            if (length(who)) sprintf(" (%s: %s)", paste0("$", oth, collapse = "/"), paste(head(who, 10), collapse = ", ")) else "",
                            if (any(!is.na(night[bad]))) sprintf(", nights %s", paste(unique(format(sort(night[bad]))), collapse = ", ")) else ""))
  }
  rec <- data.frame(aru = aru, key = key(aru), night = night, dt = dt, species = spp, stringsAsFactors = FALSE)[!bad, , drop = FALSE]
  if (!nrow(rec)) stop(FN, ": no record has both a $", id.name, " and a night.", call. = FALSE)
  if (any(!nzchar(rec$species)))
    add.log("data", sprintf("%d record(s) with a blank $%s: they show the ARU was active but are not counted as a species.",
                            sum(!nzchar(rec$species)), vt.name))
  aru.names <- tapply(rec$aru, rec$key, function(v) names(sort(table(v), decreasing = TRUE))[1])   # display name per ARU
  span <- lapply(split(rec$night, rec$key), function(d) range(d))

  ## ---- aru.list --------------------------------------------------------------
  windows <- list()                                # key -> data frame of start / end
  if (!blank(aru.list)) {
    aru.list <- read.any(aru.list, "aru.list")
    if (!is.data.frame(aru.list)) stop(FN, ": aru.list must be a data frame or a CSV path.", call. = FALSE)
    ca <- canonicalize.headers(aru.list, c(id.name, "date.start", "date.end"))
    if (id.name %in% ca$missing) {
      add.log("aru.list", sprintf("aru.list has no $%s column (the aru.id used) - it is not used; deployment taken from the data.", id.name))
    } else {
      al <- ca$df
      if (any(c("date.start", "date.end") %in% ca$missing))
        add.log("aru.list", sprintf("aru.list has no %s - dates taken from the data.", paste0("$", intersect(c("date.start", "date.end"), ca$missing), collapse = " / ")))
      d0 <- if ("date.start" %in% names(al)) sitevisit.to.date(al$date.start) else as.Date(rep(NA, nrow(al)))
      d1 <- if ("date.end" %in% names(al)) sitevisit.to.date(al$date.end) else as.Date(rep(NA, nrow(al)))
      k <- key(al[[id.name]])
      for (i in which(nzchar(k))) windows[[k[i]]] <- rbind(windows[[k[i]]], data.frame(d0 = d0[i], d1 = d1[i]))
    }
  }

  ## ---- sets -------------------------------------------------------------------
  aru.set <- read.any(aru.set, "aru.set")
  sets <- list()
  all.arus <- unname(aru.names[order(names(aru.names))])
  is.all <- function(v) length(v) > 0 && all(grepl("^all( *(arus?|detectors?|sites?))?$", tolower(trimws(v))))   # "all", "All ARUs", ...
  if (is.data.frame(aru.set)) {
    if (!blank(set.name)) add.log("setting", sprintf("set.name '%s' not used - aru.set is a data frame, its first row names each set.", one(set.name)))
    nm <- names(aru.set)
    default.nm <- !length(nm) || all(grepl("^(\\.\\.\\.[0-9]+|V[0-9]+|X[0-9]*|)$", nm))
    for (j in seq_along(aru.set)) {
      v <- txt(aru.set[[j]])
      if (default.nm) { s.nm <- v[1]; v <- v[-1] } else s.nm <- txt(nm[j])
      v <- unique(v[nzchar(v)])
      if (!nzchar(s.nm)) s.nm <- sprintf("set%d", j)
      if (!length(v)) { add.log("set", sprintf("set '%s' has no ARUs - skipped.", s.nm), set = s.nm); next }
      if (is.all(v)) { add.log("setting", sprintf("set '%s': \"%s\" = every ARU in data.", s.nm, v[1]), set = s.nm); v <- all.arus }
      sets[[length(sets) + 1]] <- list(name = s.nm, arus = v)
    }
  } else if (blank(aru.set)) {
    sets[[1]] <- list(name = one(set.name), arus = unname(aru.names[order(names(aru.names))]))
  } else {
    v <- txt(unlist(strsplit(as.character(aru.set), ";", fixed = TRUE)))
    v <- unique(v[nzchar(v)])
    if (is.all(v)) {                                               # aru.set = "all" / "All ARUs": every ARU
      add.log("setting", sprintf("aru.set \"%s\" = every ARU in data.", v[1]))
      sets[[1]] <- list(name = if (blank(set.name)) v[1] else one(set.name), arus = all.arus)
    } else sets[[1]] <- list(name = one(set.name), arus = v)
  }
  if (!length(sets)) stop(FN, ": aru.set has no ARUs.", call. = FALSE)

  ## ---- one set at a time ------------------------------------------------------
  out <- list()
  not.listed <- character(0); listed <- character(0)
  for (st in sets) {
    s.nm <- st$name; sk <- key(st$arus)
    miss <- st$arus[!sk %in% names(aru.names)]
    if (length(miss)) {
      hint <- ""
      for (h in setdiff(c("aru.label", "aru.name", "aru.serial"), id.name)) {
        cc <- col.of(h)
        if (!is.na(cc) && any(key(miss) %in% key(data[[cc]]))) { hint <- sprintf(" - they match $%s: use aru.id = \"%s\"?", h, h); break }
      }
      add.log("set", sprintf("set '%s': ARU(s) not found in $%s of data: %s%s", s.nm, id.name, join(miss), hint), set = s.nm)
      if (length(miss) == length(st$arus) && length(sets) == 1)   # nothing of the set in data: stop, no empty workbook
        stop(FN, ": none of the ARUs in aru.set (", join(miss), ") is in $", id.name, " of data", hint,
             ". Use aru.set = \"\" (or \"all\") for every ARU, or the names in $", id.name, " (e.g. ",
             join(utils::head(all.arus, 3)), ").", call. = FALSE)
    }
    ## deployed nights of each ARU
    dep <- list()
    for (i in seq_along(sk)) {
      a <- st$arus[i]; k <- sk[i]
      w <- windows[[k]]
      has.list <- !is.null(w) && any(!is.na(w$d0) & !is.na(w$d1))
      if (!is.null(w)) listed <- union(listed, a) else if (length(windows) || !blank(aru.list)) not.listed <- union(not.listed, a)
      if (has.list) {
        w <- w[!is.na(w$d0) & !is.na(w$d1), , drop = FALSE]
        dep[[k]] <- sort(unique(do.call(c, Map(function(x, y) seq(x, y, by = "day"), w$d0, w$d1))))
        if (!is.null(span[[k]])) {
          dn <- sort(unique(rec$night[rec$key == k]))
          out.n <- dn[!dn %in% dep[[k]]]
          if (length(out.n))
            add.log("aru.list", sprintf("ARU %s was found active between %s and %s but the aru.list only had it active %s - %d record(s) on %d night(s) outside the aru.list dates are not counted (%s).",
                                        a, format(span[[k]][1]), format(span[[k]][2]),
                                        paste(sprintf("between %s and %s", format(w$d0), format(w$d1)), collapse = " and "),
                                        sum(rec$key == k & rec$night %in% out.n), length(out.n), paste(format(out.n), collapse = ", ")),
                    set = s.nm, aru = a)
        }
      } else if (!is.null(span[[k]])) {
        if (!is.null(w)) add.log("aru.list", sprintf("ARU %s has blank $date.start / $date.end in aru.list - deployed from its first to its last night with records (%s to %s).",
                                                     a, format(span[[k]][1]), format(span[[k]][2])), set = s.nm, aru = a)
        dep[[k]] <- seq(span[[k]][1], span[[k]][2], by = "day")
      } else dep[[k]] <- as.Date(character(0))
    }
    nights <- sort(unique(do.call(c, c(list(as.Date(character(0))), unname(dep)))))
    if (!length(nights)) { add.log("set", sprintf("set '%s': no ARU deployed on any night - no rows.", s.nm), set = s.nm); next }
    r <- rec[rec$key %in% sk, , drop = FALSE]
    r <- r[unlist(Map(function(k, d) d %in% dep[[k]], r$key, r$night)), , drop = FALSE]     # deployed nights only
    spp.set <- sort(unique(r$species[nzchar(r$species)]))
    if (!length(spp.set)) { add.log("set", sprintf("set '%s': no species recorded - no rows.", s.nm), set = s.nm); next }
    ## failed nights per ARU
    for (i in seq_along(sk)) {
      k <- sk[i]; if (!length(dep[[k]])) next
      act <- unique(r$night[r$key == k])
      none <- dep[[k]][!dep[[k]] %in% act]
      if (length(none))
        add.log("aru", sprintf("ARU %s: deployed %d night(s), recorded nothing on %d: %s.", st$arus[i], length(dep[[k]]), length(none),
                               paste(format(none), collapse = ", ")), set = s.nm, aru = st$arus[i], note = FALSE)
    }
    nm.of <- function(k) st$arus[match(k, sk)]
    rows <- vector("list", length(nights))
    for (n in seq_along(nights)) {
      d <- nights[n]
      dk <- sk[vapply(sk, function(k) d %in% dep[[k]], logical(1))]
      rn <- r[r$night == d, , drop = FALSE]
      ak <- dk[dk %in% rn$key]
      sp.rows <- lapply(c("All Detections", spp.set), function(s) {
        x <- if (s == "All Detections") rn[nzchar(rn$species) & !tolower(rn$species) %in% c("noid", "noise"), , drop = FALSE]
             else rn[rn$species == s, , drop = FALSE]
        cnt <- if (length(ak)) nrow(x) else NA_integer_
        data.frame(project.name = one(project.name), set.name = s.nm, date.monitoringnight = d, spp.id = s,
                   species.count = cnt, aru.set = join(st$arus), aru.deployed = join(nm.of(dk)), aru.active = join(nm.of(ak)),
                   aru.detected = join(nm.of(dk[dk %in% x$key])),
                   date.time_min = if (nrow(x) && any(!is.na(x$dt))) format(min(x$dt, na.rm = TRUE), "%Y-%m-%d %H:%M:%S") else NA_character_,
                   date.time_max = if (nrow(x) && any(!is.na(x$dt))) format(max(x$dt, na.rm = TRUE), "%Y-%m-%d %H:%M:%S") else NA_character_,
                   species.mean = if (length(ak)) cnt / length(unique(nm.of(ak))) else NA_real_,   # species.count / unique ARUs in aru.active
                   stringsAsFactors = FALSE)
      })
      rows[[n]] <- do.call(rbind, sp.rows)
    }
    res <- do.call(rbind, rows)
    cat(sprintf("Set '%s': %d ARU(s), %d night(s), %d species, %d row(s).\n", s.nm, length(sk), length(nights), length(spp.set), nrow(res)))
    out[[length(out) + 1]] <- res
  }
  if (length(not.listed))
    add.log("aru.list", sprintf("ARU(s) %s were not listed on the aru.list but ARU(s) %s were - deployment of the unlisted ARU(s) taken from the data.",
                                join(not.listed), if (length(listed)) join(listed) else "none"))
  if (!length(out)) stop(FN, ": no set gave any rows - see the log:\n", paste(log$message, collapse = "\n"), call. = FALSE)   # no empty workbook
  aru.means <- if (length(out)) do.call(rbind, out) else
    data.frame(project.name = character(0), set.name = character(0), date.monitoringnight = as.Date(character(0)), spp.id = character(0),
               species.count = integer(0), aru.set = character(0), aru.deployed = character(0), aru.active = character(0),
               aru.detected = character(0), date.time_min = character(0), date.time_max = character(0), species.mean = numeric(0))
  rownames(aru.means) <- NULL
  ## the headers the plot functions read (as batz.generate.pltfr_bat): $aru.name (the set), $date,
  ## $observation.count (the mean per active ARU) and $detectors (the active ARUs)
  aru.means$aru.name <- aru.means$set.name
  aru.means$date <- aru.means$date.monitoringnight
  aru.means$observation.count <- aru.means$species.mean
  aru.means$detectors <- vapply(strsplit(as.character(aru.means$aru.active), ";", fixed = TRUE), function(v) sum(nzchar(trimws(v))), numeric(1))

  ## ---- function.inputs ------------------------------------------------------
  setting <- sv$setting(data.frame(input = sprintf("aru.set: %s", vapply(sets, `[[`, "", "name")),
                                   value.entered = vapply(sets, function(s) join(s$arus), ""), value.used = "",
                                   stringsAsFactors = FALSE))
  use <- c(data = sprintf("%d row(s), %d used", nrow(data), nrow(rec)),
           aru.list = if (blank(aru.list)) "not given - deployment from the data" else sprintf("%d row(s)", NROW(aru.list)),
           aru.id = id.name, vet.type = vt.name, aru.set = sprintf("%d set(s)", length(sets)),
           project.name = one(project.name), set.name = if (is.data.frame(aru.set)) "(from aru.set)" else one(set.name))
  k <- match(names(use), setting$input)
  setting$value.used[k[!is.na(k)]] <- use[!is.na(k)]

  ## ---- save --------------------------------------------------------------------
  pj <- if (nzchar(one(project.name))) paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", one(project.name))), "_") else ""
  out.file <- NA_character_
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  f.out <- file.path(dir.save, paste0(pj, "aru.mean_", format(Sys.time(), "%Y%m%d%H%M%S"), ".xlsx"))
  tabs <- sv$std(list(aru.means = aru.means, log = log), inputs = setting)     # data, function.inputs, log, aru.list
  sv$out(tabs, f.out, function(.f) util_save_xlsx(tabs, .f))
  if (sv$save && file.exists(f.out)) out.file <- f.out
  assign("aru.means", aru.means, envir = parent.frame())
  invisible(list(aru.means = aru.means, function.inputs = setting, log = log, file = out.file))
  })
}
