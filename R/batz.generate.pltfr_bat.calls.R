#' Bat calls per species, ARU label and time period, ready to plot
#'
#' Turns a data frame of vetted bat-acoustic detections (the output of
#' \code{\link{batz.merge_vetted.acoustics}}) into a plot-ready summary,
#' \code{plfr.batsummary}. For each species, time period (by default one
#' monitoring night) and ARU label (by default each detector) it counts the
#' passes and gives the first and last call time as minutes from noon of the
#' monitoring night. It records the number of ARUs sampled, recording and
#' detecting the species, and lists the ARUs involved. ARU labels (or any
#' other heading, such as a site or habitat) come from an \verb{*arulist}
#' file.
#'
#' @section Workflow:
#' \code{batz.merge_vetted.acoustics()} -> \code{batz.generate.pltfr_bat.calls()}
#'
#' \code{batz.generate.pltfr_bat.calls()} -> \code{batz.plot.*}:
#' \code{\link{batz.plot.bar_activity.site}},
#' \code{\link{batz.plot.barfloat_detect.1st.last}},
#' \code{\link{batz.plot.barline_meancalls.weather}},
#' \code{\link{batz.plot.heatmap_activity.species}}.
#'
#' @param data (required) A data frame of vetted detections with the required columns
#'   listed in Details. Headers may use "." or "_" (e.g.
#'   \code{date_monitoringnight}); they are matched with
#'   \code{canonicalize.headers()} and renamed to the dot spelling in the
#'   function's local copy only.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param sm.logs (optional, default = \code{NULL}) Detector logs, to tell a night an ARU ran
#'   without a bat from a night it did not run: the output of
#'   \code{\link{batz.merge_sm.logfiles}}, or a folder of
#'   \verb{*_Summary*.txt} files. Every night an ARU ran then counts in
#'   \code{$aru.active_count} and \code{$aru.monitoringnights_count}, and a period
#'   an ARU label ran without a bat gets an "All Detections" row with 0 passes.
#'   Without it, only nights with a record count.
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. First part of the
#'   saved file name; \code{""} uses \code{"plotframe"}.
#' @param dir.load (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder(s) searched for
#'   the ARU list file(s) (\code{aru.list}). May be several folders (e.g.
#'   \code{c(wd.in, wd.out)}); every folder must exist, and a file found more
#'   than once is read once.
#' @param dir.sub (optional, default = \code{FALSE}) Logical, default \code{FALSE}. Also search subfolders of
#'   \code{dir.load}.
#' @param load.pattern (optional, default = \code{c("*.arulist.csv", "*.arulist.xlsx", "*.aru.list.csv", "*.aru.list.xlsx")}) Character vector,
#'   default \code{c("*.arulist.csv", "*.arulist.xlsx", "*.aru.list.csv", "*.aru.list.xlsx")}. Wildcard (glob) pattern(s) of the ARU list file(s),
#'   matched ignoring case; every matching file is used (an Excel file is
#'   read from its \code{data} tab, else its first tab that is not
#'   \code{function.inputs} or \code{log}). When no file matches, there is no
#'   aru.list (see \strong{ARU labels} in Details).
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the file is saved in \code{dir.save}.
#'   \code{FALSE}: no file is saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; the output is printed instead.
#'   \code{"generate <number>"} (e.g. \code{"generate 5"}): nothing is saved;
#'   the workbook is created as an object in the R global environment, named
#'   after the file it would have been saved as, without the extension and
#'   the time stamp; \code{"generate"} alone does the same.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the Excel file
#'   is saved in:
#'   \verb{<project.name>_bat.calls_<DATE1>to<DATE2>_<YYYYMMDDHHMMSS>.xlsx}
#'   (dates = first and last monitoring night, \code{YYYYMMDD}), with the
#'   tabs \code{data} (the output), \code{function.inputs} (one row per input:
#'   \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log}
#'   (everything the function printed, then its own log rows: records whose
#'   label could not be found in the aru.list) and \code{aru.list} (the ARU
#'   list file(s) as read, when one was found).
#' @param alldetections (optional, default = \code{TRUE}) Logical, default \code{TRUE}. If \code{TRUE}, adds
#'   \code{"All Detections"} rows (species combined) to the per-species rows.
#' @param duplicates.remove (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Drop exact duplicate
#'   rows from \code{data} before summarizing.
#' @param groupby.date (optional, default = \code{"date.monitoringnight"}) Character, default \code{"date.monitoringnight"}. The date
#'   column to use. If the name contains \code{"monitoringnight"}, each day
#'   runs noon to noon; otherwise midnight to midnight.
#' @param groupby.datestart (optional, default = \code{"observed"}) Character, default \code{"observed"}. Used only
#'   when \code{groupby.interval} is longer than one day and is not
#'   \code{"month"} or \code{"year"}: where the first period starts.
#'   \code{"observed"} = the earliest date in the data; a date
#'   \code{"YYYY-MM-DD"}; a month (\code{"\%m = 5"}, \code{"may"},
#'   \code{"May"}) = the 1st of that month each year; or \code{"julian"} =
#'   January 1st each year. With \code{groupby.interval = "month"} or
#'   \code{"year"}, monthly or yearly totals are used and this is ignored.
#' @param groupby.heading (optional, default = \code{"aru.label"}) Character, default \code{"aru.label"}. The heading of
#'   the aru.list the data are grouped by, e.g. \code{"aru.label"}, a site,
#'   a geographic region or a habitat. Matched ignoring case, spaces, "." and
#'   "_". Each record takes the value of the aru.list row with its
#'   \code{$aru.name} whose \code{$date.start} - \code{$date.end} holds its
#'   night; the value goes in the output \code{$aru.label}. A value listing
#'   several names separated by ";" (e.g. \code{"mine; water"}) puts the
#'   ARU's records in each of them. A heading that is not in the aru.list
#'   stops the function (see \strong{ARU labels} in Details).
#' @param groupby.interval (optional, default = \code{"1day"}) Character, default \code{"1day"}. Length of each time
#'   period that passes are counted over: a number plus a unit, with or
#'   without a space. Minutes (\code{"15 min"}, \code{"20min"}), hours
#'   (\code{"1 hour"}, \code{"2 hr"}), days (\code{"1day"}, \code{"2 day"}) or
#'   weeks (\code{"1 week"}). At least 1 minute; intervals under a day must be
#'   whole minutes, intervals over a day whole days. \code{"month"} gives
#'   monthly totals starting on the 1st of each month, \code{"year"} yearly
#'   totals starting on January 1st.
#' @param groupby.variables (optional, default = \code{""}) Character vector, default \code{""}. The values of
#'   \code{groupby.heading} to summarize by, e.g. \code{c("water", "mine")}.
#'   Blank (\code{""}) uses every value found. Matched ignoring case and
#'   outer spaces; records with none of these values are left out (NOTE).
#' @param snake_case (optional, default = \code{FALSE}) Logical, default \code{FALSE}. If \code{TRUE}, every "."
#'   in the output column names is replaced by "_" (e.g.
#'   \code{$mins2.noon.min} becomes \code{$mins2_noon_min}). Applied as the
#'   last step.
#' @param spp.id (optional, default = \code{"manid.sb"}) Character, default \code{"manid.sb"}. Name of the column
#'   holding the species ID. Blank values (empty, \code{NA} or spaces only)
#'   become \code{"NOID"}. Exception: when \code{spp.id} is \code{"manid.sb"}
#'   and \code{trim.noid = TRUE}, rows with a blank value are removed from
#'   \code{data} instead.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. If \code{TRUE}, accented
#'   letters and common symbols are simplified (accented letters to plain
#'   letters, the multiplication sign to \code{X}, curly quotes to straight
#'   quotes) and other non-ASCII characters are removed from column names and
#'   values of \code{data} (local copy) and of each aru.list file.
#' @param trim.noid (optional, default = \code{FALSE}) Logical, default \code{FALSE}. When
#'   \code{alldetections = TRUE}, leave records whose species ID is
#'   \code{"NoID"} (any case) out of the \code{"All Detections"} rows. When
#'   \code{TRUE} and \code{spp.id} is \code{"manid.sb"}, records with a blank
#'   species ID are also removed from \code{data} entirely.
#' @param trim.noise (optional, default = \code{TRUE}) Logical, default \code{TRUE}. When
#'   \code{alldetections = TRUE}, leave records whose species ID is
#'   \code{"noise"} (any case) out of the \code{"All Detections"} rows. They
#'   still appear in the per-species rows.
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
#' \strong{Required columns in data.} \code{$filename},
#' \code{$date.monitoringnight}, \code{$manid}, \code{$autoid.kp},
#' \code{$autoid.sb}, \code{$lat}, \code{$aru.serial}, \code{$longitude},
#' \code{$aru.name}, \code{$date}, \code{$time} and \code{$call.datetime}.
#' The function stops and lists any that are missing. The columns named by
#' \code{spp.id} and \code{groupby.date} must also exist.
#'
#' \strong{Serial numbers.} The old header \code{$serial} is still accepted:
#' \itemize{
#'   \item Both \code{$aru.serial} and \code{$serial} present: blank
#'     \code{$aru.serial} values are filled from \code{$serial}; where both
#'     have data and differ, \code{$aru.serial} is used (WARNING).
#'     \code{$serial} is then dropped.
#'   \item Only \code{$serial} present: it is used as \code{$aru.serial}, with
#'     a WARNING.
#'   \item Neither present: \code{$aru.serial} is added with the value
#'     \code{"missing"}, with a WARNING.
#' }
#'
#' \strong{aru.list.} Every file in \code{dir.load} matching
#' \code{load.pattern} is read (as text) and the files are stacked; each needs
#' an ARU-name column (\code{$aru.name}, \code{$aru_name} or \code{$aru}),
#' others are skipped (NOTE). \code{$date.start} / \code{$date.end} give each
#' row's deployment (both days included; a blank date is open). Exact
#' duplicate rows are kept once. When an \code{$aru.name} is listed in more
#' than one file for overlapping dates, the rows of the file with the most
#' recent date stamp (the \verb{YYYYMMDDHHMMSS} or \verb{YYYYMMDD} in its
#' name, else when it was saved) are used (NOTE).
#'
#' \strong{ARU labels.} The output \code{$aru.label} of each record:
#' \itemize{
#'   \item No aru.list found: \code{$aru.label} is \code{$aru.name}. If
#'     \code{data} already has an \code{$aru.label} (e.g. from
#'     \code{\link{batz.merge_vetted.acoustics}} with an \code{aru.list}),
#'     it is kept; blank ones take \code{$aru.name} (NOTE).
#'   \item aru.list found, \code{groupby.heading = "aru.label"}: the
#'     \code{$aru.label} of the aru.list row with the record's
#'     \code{$aru.name} (case and outer spaces ignored) whose
#'     \code{$date.start} - \code{$date.end} holds the record's night
#'     (\code{groupby.date}). With no such row, \code{$aru.name} is used and
#'     the records are listed in the \code{log} tab (one row per ARU and
#'     problem: \code{$aru.name}, \code{$date.start}, \code{$date.end} (first
#'     and last night of those records), \code{$number.records},
#'     \code{$problem}). An aru.list with no \code{$aru.label} column is used
#'     as if none was found (NOTE).
#'   \item \code{groupby.heading} another heading of the aru.list (e.g.
#'     \code{"habitat"}): the same, with that heading's value.
#'   \item \code{groupby.heading} not a heading of the aru.list (or another
#'     heading with no aru.list found): the function stops with "aru.list
#'     does not have the heading called by groupby.heading, check file and
#'     function settings."
#' }
#' An aru.list \code{$aru.name} cell may list several ARUs separated by ";"
#' (e.g. \code{"NWS03;NWS01;NWS02"} with \code{$aru.label = "All ARUs"}): the
#' row applies to each of them. A record that falls in more than one row
#' (e.g. NWS03's own row \code{"Gulf Dam"} and the \code{"All ARUs"} row)
#' is counted under each row's label (NOTE), so \code{"All ARUs"} sums the
#' ARUs for each species and night.
#' A value listing several names separated by ";" puts the record in each
#' of them; \code{groupby.variables} keeps only the names asked for. For
#' example, with \code{groupby.heading = "habitat"} and
#' \code{groupby.variables = c("water", "mine")}, the three ARUs with
#' "water" in \code{$habitat} are summarized together under
#' \code{$aru.label = "water"} and the two with "mine" under
#' \code{"mine"} (an ARU with \code{"mine; water"} is in both). Values that
#' differ only in case are one label, shown with the spelling used most
#' often.
#'
#' \strong{Steps.}
#' \enumerate{
#'   \item Drop exact duplicate rows (if \code{duplicates.remove = TRUE}).
#'   \item Give each record its \code{$aru.label} (above).
#'   \item Calculate each call's minutes from noon of its \code{groupby.date}
#'     night. \code{$call.datetime} may be \code{Y-m-d H:M(:S)},
#'     \code{m/d/Y H:M(:S)} or \code{m/d/y H:M(:S)}; the first format that
#'     matches every non-blank value is used, otherwise the function stops.
#'   \item Put each record in a time period: a one-day period is the
#'     \code{groupby.date} night; shorter periods split each day into equal
#'     bins from the day start (\code{"2 hour"} on a monitoring night gives
#'     12:00-14:00, 14:00-16:00, ...); longer periods are blocks of whole
#'     days counted from \code{groupby.datestart} (with a month or
#'     \code{"julian"} start the count restarts each year and the last
#'     period before the restart is cut short); \code{"month"} and
#'     \code{"year"} are calendar months and years.
#'   \item Count the ARUs of each label and period from every record
#'     (all species, noise and NoID included): \code{$aru.deployed_count},
#'     \code{$aru.active_count}, \code{$aru.monitoringnights_count},
#'     \code{$aru.name}, \code{$aru.serial}. For periods shorter than a day
#'     these are for the whole night the period sits in.
#'   \item Build one row per species, label and period with at least one
#'     pass. If \code{alldetections = TRUE}, drop \code{"noise"} /
#'     \code{"NoID"} records (per \code{trim.noise} / \code{trim.noid}) from a
#'     copy and add its rows with \code{$species = "All Detections"}.
#'   \item Sort by \code{$aru.label}, \code{$date}, \code{$period.start} and
#'     \code{$species}.
#' }
#'
#' @return The output data frame (\code{data} tab), one row per species
#'   (plus \code{"All Detections"}), ARU label and time period:
#'   \describe{
#'     \item{\code{$date}}{The night (\code{groupby.date} value) for periods
#'       of a day or less; the first day of the period for longer ones.}
#'     \item{\code{$period.start}}{Only when \code{groupby.interval} is under a
#'       day: start of the period, \code{"HH:MM"} (recorder clock time).}
#'     \item{\code{$species}}{Species ID from the \code{spp.id} column, or
#'       \code{"All Detections"}.}
#'     \item{\code{$aru.label}}{The label (see \strong{ARU labels}).}
#'     \item{\code{$aru.name}}{Every ARU name with data for this label and
#'       period, sorted and separated by \code{"; "}.}
#'     \item{\code{$aru.serial}}{Every ARU serial with data for this label
#'       and period, separated by \code{"; "}.}
#'     \item{\code{$aru.deployed_count}}{Number of ARUs deployed for this
#'       label in the period: the ARUs of every aru.list row with this label
#'       whose \code{$date.start} - \code{$date.end} covers a night of the
#'       period (an ARU that also has aru.list rows of its own counts only on
#'       the nights those rows cover), plus any ARU with records that is not
#'       listed. With no aru.list: the ARUs with records.}
#'     \item{\code{$aru.active_count}}{Number of those ARUs with any record
#'       (any species, noise or NoID) in the period:
#'       \code{$aru.deployed_count} minus the ARUs with no records.}
#'     \item{\code{$aru.monitoringnights_count}}{Number of ARU-nights
#'       recording in the period: the active ARUs of each night added up
#'       (\code{groupby.interval = "7 days"} with 2 ARUs active 7 nights and 1
#'       ARU active 4 nights gives 18). For periods of a day or less it equals
#'       \code{$aru.active_count}.}
#'     \item{\code{$aru.detected_count}}{Number of ARUs that detected this
#'       species in the period (each ARU counted once).}
#'     \item{\code{$passes.total}}{Total number of passes.}
#'     \item{\code{$mins2.noon.min}, \code{$mins2.noon.max}}{Earliest and
#'       latest call of the species, in minutes from noon of its monitoring
#'       night, over every night in the period (always a 24-hour night: for
#'       periods under a day, the first and last call of that whole night).}
#'   }
#'   Column names use "_" instead of "." if \code{snake_case = TRUE}.
#'
#' @examples
#' \dontrun{
#' # one row per species, ARU label and night (aru.list file in the working directory)
#' plfr.batsummary <- batz.generate.pltfr_bat.calls(vetted.merged)
#'
#' # aru.list in another folder; summarize by habitat, water and mine only
#' plfr.batsummary <- batz.generate.pltfr_bat.calls(vetted.merged,
#'   dir.load = "C:/path/to/arulist/folder",
#'   groupby.heading = "habitat", groupby.variables = c("water", "mine"))
#'
#' # weekly totals starting May 1st each year; monthly totals
#' plfr.batsummary <- batz.generate.pltfr_bat.calls(vetted.merged,
#'   groupby.interval = "1 week", groupby.datestart = "May")
#' plfr.batsummary <- batz.generate.pltfr_bat.calls(vetted.merged, groupby.interval = "month")
#'
#' # 15-minute periods for batz.plot.heatmap_activity.species(), not saved
#' plfr.batsummary <- batz.generate.pltfr_bat.calls(vetted.merged,
#'   groupby.interval = "15 min", save.auto = FALSE)
#' }
#'
#' @seealso \code{\link{batz.merge_vetted.acoustics}},
#'   \code{\link{batz.generate.pltfr_bat.group}},
#'   \code{\link{batz.generate_suntimes.arulist}}
#'
#' @export
batz.generate.pltfr_bat.calls <- function(data,
                                          sm.logs = NULL,
                                          project.name = batz.util_session.default("project.name", ""),
                                          dir.load = getwd(),
                                          dir.sub = FALSE,
                                          load.pattern = c("*.arulist.csv", "*.arulist.xlsx", "*.aru.list.csv", "*.aru.list.xlsx"),
                                          save.auto = TRUE,
                                          dir.save = getwd(),
                                          alldetections = TRUE,
                                          duplicates.remove = TRUE,
                                          groupby.date = "date.monitoringnight",
                                          groupby.datestart = "observed",
                                          groupby.heading = "aru.label",
                                          groupby.interval = "1day",
                                          groupby.variables = "",
                                          snake_case = FALSE,
                                          spp.id = "manid.sb",
                                          strip.special = TRUE,
                                          trim.noid = FALSE,
                                          trim.noise = TRUE,
                                          beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.generate.pltfr_bat.calls"
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", FN)
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  groupby.date <- util_headers.name(groupby.date)
  groupby.heading <- util_headers.name(groupby.heading)
  spp.id <- util_headers.name(spp.id)
  if (!is.data.frame(data)) stop("`data` must be a data frame.")
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "print" / "generate <n>"

  ## ---- time period: "month" / "year", else a number and a unit ----------
  gi <- tolower(gsub("\\s+", "", as.character(groupby.interval)))
  cal <- if (length(gi) == 1 && gi %in% c("month", "1month", "months", "monthly")) "month" else
         if (length(gi) == 1 && gi %in% c("year", "1year", "years", "yearly")) "year" else ""
  pool.mins <- if (nzchar(cal)) Inf else plotframe.parse.interval(groupby.interval, "groupby.interval")
  anchor.hour <- if (grepl("monitoringnight", groupby.date, ignore.case = TRUE)) 12 else 0

  data <- special.strip(data, strip.special)$df
  data <- plotframe.reconcile.serial(data)
  required.headers <- c("filename", "date.monitoringnight", "manid", "autoid.kp", "autoid.sb", "lat",
                        "aru.serial", "longitude", "aru.name", "date", "time", "call.datetime")
  data.canon <- canonicalize.headers(data, required.headers)
  if (length(data.canon$missing) > 0) stop("`data` is missing required header(s): ", paste(data.canon$missing, collapse = ", "))
  data <- data.canon$df
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  for (nm in c("spp.id", "groupby.date")) {
    v <- get(nm)
    if (!(v %in% names(data))) {
      hit <- names(data)[key(names(data)) == key(v)]
      if (!length(hit)) stop("`", v, "` (", nm, ") is not a column of `data`.")
      assign(nm, hit[1])
    }
  }

  ## blank species: "NOID", or removed (spp.id = "manid.sb" with trim.noid = TRUE)
  spp.vals <- as.character(data[[spp.id]])
  is.blank.spp <- is.na(spp.vals) | !nzchar(trimws(spp.vals))
  if (identical(spp.id, "manid.sb") && isTRUE(trim.noid)) {
    data <- data[!is.blank.spp, , drop = FALSE]; spp.vals <- spp.vals[!is.blank.spp]
  } else spp.vals[is.blank.spp] <- "NOID"
  data[[spp.id]] <- spp.vals
  if (duplicates.remove) data <- data[!duplicated(data), , drop = FALSE]
  if (!nrow(data)) stop("`data` has no rows to summarize.")

  ## ---- nights and minutes from noon --------------------------------------
  noon.anchor <- as.POSIXct(batz.prep_call.datetime(date = as.character(data[[groupby.date]]),
                                                             time = rep("120000", nrow(data))), tz = "UTC")
  night <- as.Date(format(noon.anchor, "%Y-%m-%d"))
  call.dt <- calls.parse.datetime(data$call.datetime)
  mins2.noon <- as.numeric(difftime(call.dt, noon.anchor, units = "mins"))

  ## ---- aru.list and $aru.label (see Details, "ARU labels") ---------------
  arulist.regex <- paste(utils::glob2rx(load.pattern), collapse = "|")
  files <- util_files.list(dir.load, pattern = arulist.regex, dir.sub = dir.sub, FN = FN)
  al <- calls.arulist.read(files, strip.special, FN)
  lab <- calls.label(data, night, al, groupby.heading, FN)
  own.log <- lab$log

  ## ---- one row per record and label (a "a; b" value is in both) ----------
  parts <- strsplit(lab$label, ";", fixed = TRUE)
  parts <- lapply(seq_along(parts), function(i) { p <- trimws(parts[[i]]); p <- p[nzchar(p)]; if (length(p)) p else as.character(data$aru.name[i]) })
  n.each <- lengths(parts)
  idx <- rep(seq_len(nrow(data)), n.each)
  rec <- data.frame(spp = as.character(data[[spp.id]])[idx], label = unlist(parts, use.names = FALSE),
                    aru = trimws(as.character(data$aru.name))[idx], serial = trimws(as.character(data$aru.serial))[idx],
                    date.str = as.character(data[[groupby.date]])[idx], night = night[idx], call = call.dt[idx],
                    mins = mins2.noon[idx], .log = FALSE, stringsAsFactors = FALSE)
  ## sm.logs: every night an ARU ran without a record is a monitoring night too
  lg <- util_sm.log_nights(sm.logs, FN)
  if (!is.null(lg)) rec <- rbind(rec, calls.log_nights(lg, data, night, al, groupby.heading, groupby.date, rec, lab$deploy))
  ## labels that differ only in case: one label, the spelling used most often
  lk <- tolower(rec$label); tab <- table(lk, rec$label)
  pick <- stats::setNames(colnames(tab)[apply(tab, 1, which.max)], rownames(tab))
  merged <- rownames(tab)[rowSums(tab > 0) > 1]
  if (length(merged)) cat(sprintf("NOTE: %s - $aru.label values that differ only in case are one label: %s.\n", FN,
                                  paste(vapply(merged, function(m) paste(colnames(tab)[tab[m, ] > 0], collapse = " = "), ""), collapse = "; ")))
  rec$label <- unname(pick[lk])
  ## groupby.variables: only those labels
  gv <- trimws(as.character(groupby.variables)); gv <- gv[!is.na(gv) & nzchar(gv)]
  if (length(gv)) {
    found <- tolower(gv) %in% tolower(rec$label)
    if (any(!found)) cat(sprintf("NOTE: %s - groupby.variables not found in $%s: %s.\n", FN, lab$heading, paste(gv[!found], collapse = ", ")))
    keep <- tolower(rec$label) %in% tolower(gv)
    if (any(!keep)) {
      dropped <- unique(rec$aru[!keep & !(rec$aru %in% rec$aru[keep])])
      cat(sprintf("NOTE: %s - %d record(s) with no $%s value in groupby.variables left out%s.\n", FN, sum(!keep), lab$heading,
                  if (length(dropped)) paste0(" (ARUs: ", paste(sort(dropped), collapse = ", "), ")") else ""))
    }
    rec <- rec[keep, , drop = FALSE]
    rec$label <- gv[match(tolower(rec$label), tolower(gv))]
    if (!nrow(rec)) stop(FN, ": no records have a $", lab$heading, " value in groupby.variables (", paste(gv, collapse = ", "), ").", call. = FALSE)
  }

  ## ---- time period of each record -----------------------------------------
  day.anchor <- as.POSIXct(paste(rec$night, sprintf("%02d:00:00", anchor.hour)), tz = "UTC")
  sub.day <- !nzchar(cal) && pool.mins < 1440
  rec$period.start <- NA_character_
  if (nzchar(cal)) {
    p0 <- if (cal == "month") as.Date(format(rec$night, "%Y-%m-01")) else as.Date(format(rec$night, "%Y-01-01"))
    nx <- as.POSIXlt(p0); if (cal == "month") nx$mon <- nx$mon + 1L else nx$year <- nx$year + 1L
    rec$p0 <- p0; rec$p1 <- as.Date(nx) - 1
    rec$pool <- as.character(p0); rec$date <- as.character(p0); rec$effort <- rec$pool
  } else if (pool.mins == 1440) {
    rec$p0 <- rec$night; rec$p1 <- rec$night
    rec$pool <- rec$date.str; rec$date <- rec$date.str; rec$effort <- rec$pool
  } else if (sub.day) {
    bin <- floor(as.numeric(difftime(rec$call, day.anchor, units = "mins")) / pool.mins)
    rec$period.start <- format(day.anchor + bin * pool.mins * 60, "%H:%M", tz = "UTC")
    rec$pool <- paste(rec$date.str, bin); rec$date <- rec$date.str
    rec$effort <- rec$date.str                                            # ARUs counted over the whole night
    rec$p0 <- rec$night; rec$p1 <- rec$night
  } else {
    n.days <- pool.mins / 1440
    origin <- plotframe.pool.origin(groupby.datestart, rec$night)
    k <- floor(as.numeric(rec$night - origin$origin) / n.days)
    p0 <- origin$origin + k * n.days
    p1 <- p0 + n.days - 1
    if (!is.null(origin$cycle.end)) p1 <- pmin(p1, origin$cycle.end - 1)     # last period of a year cut short
    rec$p0 <- p0; rec$p1 <- p1
    rec$pool <- as.character(p0); rec$date <- as.character(p0); rec$effort <- rec$pool
  }

  ## ---- ARUs of each label and period (every record) -----------------------
  ek <- paste(rec$label, rec$effort, sep = "\r")
  coll <- function(v) { v <- sort(unique(v[!is.na(v) & nzchar(v) & tolower(v) != "missing"])); if (length(v)) paste(v, collapse = "; ") else NA_character_ }
  eff <- data.frame(ek = unique(ek), stringsAsFactors = FALSE)
  eff$aru.name    <- as.character(tapply(rec$aru, ek, coll)[eff$ek])
  eff$aru.serial  <- as.character(tapply(rec$serial, ek, coll)[eff$ek])
  ## active: ARUs with any record; deployed: ARUs whose aru.list row(s) for the label cover any night of the
  ## period, plus any active ARU not listed; monitoring nights: each night an ARU has any record counts 1
  eff$aru.active_count <- as.integer(tapply(tolower(rec$aru), ek, function(v) length(unique(v)))[eff$ek])
  eff$aru.monitoringnights_count <- as.numeric(tapply(paste(tolower(rec$aru), rec$night), ek, function(v) length(unique(v)))[eff$ek])
  dep <- lab$deploy
  if (!is.null(dep) && nrow(dep)) {
    dparts <- strsplit(dep$value, ";", fixed = TRUE)
    dk <- rep(seq_len(nrow(dep)), lengths(dparts))
    dep <- data.frame(aru = dep$aru[dk], label = tolower(trimws(unlist(dparts, use.names = FALSE))), lo = dep$lo[dk], hi = dep$hi[dk],
                      single = dep$single[dk], stringsAsFactors = FALSE)
  }
  ef1 <- !duplicated(ek)
  e.lab <- tolower(rec$label[ef1]); e.p0 <- as.numeric(rec$p0[ef1]); e.p1 <- as.numeric(rec$p1[ef1])
  names(e.lab) <- names(e.p0) <- names(e.p1) <- ek[ef1]
  act <- tapply(tolower(rec$aru), ek, unique)
  rec0 <- rec[rec$.log, , drop = FALSE]                          # nights known only from sm.logs: counted above, no records
  ## an ARU that also has rows of its own (e.g. NWS03 in "NWS03;NWS01;NWS02") counts only on the nights those rows cover
  own <- if (!is.null(dep) && nrow(dep)) unique(dep[dep$single, c("aru", "lo", "hi")]) else NULL
  deployed.on <- function(a, p0, p1) {
    o <- own[own$aru == a, , drop = FALSE]
    !nrow(o) || any(o$lo <= p1 & o$hi >= p0)
  }
  eff$aru.deployed_count <- vapply(eff$ek, function(e) {
    d <- if (!is.null(dep) && nrow(dep)) unique(dep$aru[dep$label == e.lab[[e]] & dep$lo <= e.p1[[e]] & dep$hi >= e.p0[[e]]]) else character(0)
    lo <- max(e.p0[[e]], -Inf); hi <- e.p1[[e]]
    d <- d[vapply(d, function(a) {
      r <- dep[dep$label == e.lab[[e]] & dep$aru == a, , drop = FALSE]
      any(vapply(seq_len(nrow(r)), function(i) deployed.on(a, max(r$lo[i], lo), min(r$hi[i], hi)), TRUE))
    }, TRUE)]
    length(union(d, act[[e]]))
  }, 0L)

  ## ---- one row per species, label and period --------------------------------
  build <- function(r, spp.override = NULL) {
    if (!nrow(r)) return(NULL)
    sp <- if (is.null(spp.override)) r$spp else rep(spp.override, nrow(r))
    k <- paste(sp, r$label, r$pool, sep = "\r")
    first <- !duplicated(k)
    out <- data.frame(date = r$date[first], period.start = r$period.start[first], species = sp[first], aru.label = r$label[first],
                      ek = paste(r$label, r$effort, sep = "\r")[first], stringsAsFactors = FALSE)
    kk <- k[first]
    out$aru.detected_count <- as.integer(tapply(tolower(r$aru), k, function(v) length(unique(v)))[kk])
    out$passes.total <- as.numeric(table(k)[kk])
    ## first / last call: whole nights (24 hours), then over the nights in the period
    nk <- paste(sp, r$label, r$night, sep = "\r")
    n.min <- tapply(r$mins, nk, function(v) if (all(is.na(v))) NA_real_ else min(v, na.rm = TRUE))
    n.max <- tapply(r$mins, nk, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))
    rmin <- as.numeric(n.min[nk]); rmax <- as.numeric(n.max[nk])
    out$mins2.noon.min <- as.numeric(tapply(rmin, k, function(v) if (all(is.na(v))) NA_real_ else min(v, na.rm = TRUE))[kk])
    out$mins2.noon.max <- as.numeric(tapply(rmax, k, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))[kk])
    out
  }
  rec <- rec[!rec$.log, , drop = FALSE]
  if (!nrow(rec)) stop(FN, ": no records left to summarize.", call. = FALSE)
  res <- build(rec)
  if (alldetections) {
    s <- tolower(trimws(rec$spp)); keep <- rep(TRUE, nrow(rec))
    if (trim.noise) keep <- keep & s != "noise"
    if (trim.noid) keep <- keep & s != "noid"
    res <- rbind(res, build(rec[keep, , drop = FALSE], "All Detections"))
    if (nrow(rec0) && !sub.day) {                                  # monitored, no bats: an "All Detections" row of 0
      z <- rec0[!duplicated(paste(rec0$label, rec0$effort, sep = "\r")), , drop = FALSE]
      z <- z[!paste(z$label, z$effort, sep = "\r") %in% res$ek[res$species == "All Detections"], , drop = FALSE]
      if (nrow(z)) {
        res <- rbind(res, data.frame(date = z$date, period.start = NA_character_, species = "All Detections", aru.label = z$label,
                                     ek = paste(z$label, z$effort, sep = "\r"), aru.detected_count = 0L, passes.total = 0,
                                     mins2.noon.min = NA_real_, mins2.noon.max = NA_real_, stringsAsFactors = FALSE))
        cat(sprintf("NOTE: %s - sm.logs: %d row(s) with 0 passes added for period(s) an ARU ran without a bat.\n", FN, nrow(z)))
      }
    }
  }
  m <- match(res$ek, eff$ek)
  out <- data.frame(date = res$date, period.start = res$period.start, species = res$species, aru.label = res$aru.label,
                    aru.name = eff$aru.name[m], aru.serial = eff$aru.serial[m], aru.deployed_count = eff$aru.deployed_count[m],
                    aru.active_count = eff$aru.active_count[m], aru.monitoringnights_count = eff$aru.monitoringnights_count[m],
                    aru.detected_count = res$aru.detected_count, passes.total = res$passes.total,
                    mins2.noon.min = res$mins2.noon.min, mins2.noon.max = res$mins2.noon.max, stringsAsFactors = FALSE)
  sd <- sitevisit.to.date(out$date)
  out <- out[order(tolower(out$aru.label), sd, out$date, out$period.start, out$species), , drop = FALSE]
  if (!sub.day) out$period.start <- NULL
  rownames(out) <- NULL
  if (snake_case) names(out) <- snake.headers(names(out))

  ## ---- save -------------------------------------------------------------------
  nd <- range(rec$night, na.rm = TRUE)
  token <- if (all(is.finite(nd))) sprintf("%sto%s", format(nd[1], "%Y%m%d"), format(nd[2], "%Y%m%d")) else "nodata"
  base <- if (is.null(project.name) || !nzchar(trimws(project.name))) "plotframe" else project.name
  tabs <- list(data = out, log = own.log)
  if (!is.null(al)) tabs$aru.list <- al$raw
  sv$xlsx(tabs, file.path(dir.save, sprintf("%s_bat.calls_%s_%s.xlsx", base, token, format(Sys.time(), "%Y%m%d%H%M%S"))))
  out
  })
}


#' Rows for the nights an ARU ran without a record (internal)
#'
#' From util_sm.log_nights(): only ARUs of data or the aru.list, and only
#' nights inside an aru.list row (any night of a data ARU without an aru.list).
#' Labelled and dated as the records are.
#' @keywords internal
#' @noRd
calls.log_nights <- function(lg, data, night, al, heading, groupby.date, rec, dep) {
  k <- function(v) tolower(trimws(as.character(v)))
  da <- trimws(as.character(data$aru.name))
  lg <- lg[!paste(lg$aru, lg$night) %in% paste(k(da), night), , drop = FALSE]
  if (!is.null(dep) && nrow(dep)) {
    n <- as.numeric(lg$night)
    lg <- lg[vapply(seq_len(nrow(lg)), function(i) any(dep$aru == lg$aru[i] & dep$lo <= n[i] & dep$hi >= n[i]), TRUE), , drop = FALSE]
  } else lg <- lg[lg$aru %in% k(da), , drop = FALSE]
  if (!nrow(lg)) return(rec[0, , drop = FALSE])
  spell <- c(da, if (!is.null(al)) trimws(unlist(strsplit(as.character(al$aru), ";", fixed = TRUE))))
  an <- spell[match(lg$aru, k(spell))]
  ## serial and own label: the ARU's nearest record
  near <- vapply(seq_along(an), function(i) { j <- which(k(da) == lg$aru[i]); if (length(j)) j[which.min(abs(as.numeric(night[j] - lg$night[i])))] else NA_integer_ }, 1L)
  dd <- data.frame(aru.name = an, stringsAsFactors = FALSE)
  j <- which(gsub("[^a-z0-9]", "", tolower(names(data))) == "arulabel")
  if (length(j)) dd$aru.label <- ifelse(is.na(near), an, as.character(data[[j[1]]])[near])
  utils::capture.output(lb <- calls.label(dd, lg$night, al, heading, "sm.logs"))
  ## dates written as data writes them
  ds <- as.character(data[[groupby.date]]); f <- ds[!is.na(ds) & nzchar(ds)][1]
  known <- ds[match(lg$night, night)]
  txt <- if (grepl("^[0-9]{4}-", f)) format(lg$night) else if (grepl("^0[0-9]/|/0[0-9]/", f)) format(lg$night, "%m/%d/%Y") else
    sprintf("%d/%d/%s", as.integer(format(lg$night, "%m")), as.integer(format(lg$night, "%d")), format(lg$night, if (grepl("/[0-9]{2}$", f)) "%y" else "%Y"))
  txt[!is.na(known)] <- known[!is.na(known)]
  parts <- lapply(strsplit(lb$label, ";", fixed = TRUE), function(p) { p <- trimws(p); p[nzchar(p)] })
  ix <- rep(seq_along(parts), lengths(parts))
  data.frame(spp = NA_character_, label = unlist(parts, use.names = FALSE), aru = an[ix],
             serial = trimws(as.character(data$aru.serial))[near][ix], date.str = txt[ix], night = lg$night[ix],
             call = as.POSIXct(NA, tz = "UTC"), mins = NA_real_, .log = TRUE, stringsAsFactors = FALSE)
}

#' $call.datetime read with the first format that fits every value (internal)
#' @keywords internal
#' @noRd
calls.parse.datetime <- function(x) {
  cand <- list(
    c("%Y-%m-%d %H:%M:%S", "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2} [0-9]{1,2}:[0-9]{1,2}:[0-9]{1,2}$"),
    c("%Y-%m-%d %H:%M",    "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2} [0-9]{1,2}:[0-9]{1,2}$"),
    c("%m/%d/%Y %H:%M:%S", "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4} [0-9]{1,2}:[0-9]{1,2}:[0-9]{1,2}$"),
    c("%m/%d/%Y %H:%M",    "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4} [0-9]{1,2}:[0-9]{1,2}$"),
    c("%m/%d/%y %H:%M:%S", "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2} [0-9]{1,2}:[0-9]{1,2}:[0-9]{1,2}$"),
    c("%m/%d/%y %H:%M",    "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2} [0-9]{1,2}:[0-9]{1,2}$"))
  x <- trimws(as.character(x))
  present <- x[!is.na(x) & nzchar(x)]
  if (!length(present)) return(as.POSIXct(rep(NA_character_, length(x)), tz = "UTC"))
  for (cd in cand) {
    if (!all(grepl(cd[2], present))) next
    p <- as.POSIXct(present, format = cd[1], tz = "UTC")
    if (any(is.na(p))) next
    return(as.POSIXct(x, format = cd[1], tz = "UTC"))
  }
  stop("Could not auto-detect the format of $call.datetime - none of the built-in formats (",
       paste(vapply(cand, `[`, "", 1), collapse = ", "), ") matched every non-blank value.", call. = FALSE)
}

#' The aru.list file(s), stacked (internal)
#'
#' Reads every file (as text), keeps those with an ARU-name column, stacks
#' them (columns joined by name; a column missing from a file is blank).
#' Exact duplicate rows are kept once. An \code{$aru.name} listed in more
#' than one file for overlapping dates keeps the rows of the newest file
#' (\code{util_file.stamp()}).
#' @return \code{NULL} when no file was read, else a list: \code{$raw} (the
#'   rows as read, original headers), \code{$aru} (ARU name), \code{$d0},
#'   \code{$d1} (Date, \code{NA} = open).
#' @keywords internal
#' @noRd
calls.arulist.read <- function(files, strip.special, FN) {
  if (!length(files)) {
    cat(sprintf("NOTE: %s - no aru.list file found (dir.load / load.pattern).\n", FN))
    return(NULL)
  }
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  stamps <- util_file.stamp(files)
  got <- list(); skipped <- character(0)
  for (i in seq_along(files)) {
    tmp <- tryCatch(special.read.csv(files[i], stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character"),
                    error = function(e) NULL)
    if (is.null(tmp)) { skipped <- c(skipped, paste0(basename(files[i]), " (could not read)")); next }
    tmp <- special.strip(tmp, strip.special)$df
    a <- which(key(names(tmp)) %in% c("aruname", "aru"))
    if (!length(a)) { skipped <- c(skipped, paste0(basename(files[i]), " (no $aru.name column)")); next }
    names(tmp)[a[1]] <- "aru.name"
    for (h in c("date.start", "date.end")) { j <- which(key(names(tmp)) == key(h)); if (length(j)) names(tmp)[j[1]] <- h }
    if (!nrow(tmp)) next
    tmp[] <- lapply(tmp, function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v })
    attr(tmp, "stamp") <- stamps[i]; attr(tmp, "file") <- files[i]
    got[[length(got) + 1]] <- tmp
  }
  if (length(skipped)) cat(sprintf("NOTE: %s - aru.list file(s) skipped: %s.\n", FN, paste(skipped, collapse = "; ")))
  if (!length(got)) { cat(sprintf("NOTE: %s - no aru.list file could be used.\n", FN)); return(NULL) }
  got <- got[order(-vapply(got, function(g) as.numeric(attr(g, "stamp")), 0))]          # newest file first
  cols <- unique(unlist(lapply(got, names)))
  raw <- do.call(rbind, lapply(seq_along(got), function(i) {
    g <- got[[i]]; for (h in setdiff(cols, names(g))) g[[h]] <- ""
    g <- g[cols]; g$.file <- i; g }))
  d0 <- if ("date.start" %in% cols) sitevisit.to.date(raw$date.start) else as.Date(rep(NA, nrow(raw)))
  d1 <- if ("date.end" %in% cols) sitevisit.to.date(raw$date.end) else as.Date(rep(NA, nrow(raw)))
  ds <- if ("date.start" %in% cols) raw$date.start else rep("", nrow(raw))
  de <- if ("date.end" %in% cols) raw$date.end else rep("", nrow(raw))
  bad <- (nzchar(ds) & is.na(d0)) | (nzchar(de) & is.na(d1))
  if (any(bad)) stop(FN, ": aru.list $date.start / $date.end not read as dates (m/d/yyyy, yyyy-mm-dd, yyyymmdd or an Excel date number): ",
                     paste(sprintf("%s (%s to %s)", raw$aru.name[bad], ds[bad], de[bad]), collapse = "; "), call. = FALSE)
  dup <- duplicated(raw[cols])
  if (any(dup)) cat(sprintf("NOTE: %s - %d duplicate aru.list row(s) removed.\n", FN, sum(dup)))
  keep <- !dup
  ak <- tolower(raw$aru.name)
  lo <- ifelse(is.na(d0), -Inf, as.numeric(d0)); hi <- ifelse(is.na(d1), Inf, as.numeric(d1))
  gone <- character(0)
  for (i in which(keep)) {
    older <- which(keep & ak == ak[i] & raw$.file < raw$.file[i] & lo <= hi[i] & lo[i] <= hi)
    if (length(older)) { keep[i] <- FALSE; gone <- c(gone, sprintf("%s (%s)", raw$aru.name[i], basename(attr(got[[raw$.file[i]]], "file")))) }
  }
  if (length(gone)) cat(sprintf("NOTE: %s - $aru.name listed in more than one aru.list file for the same dates - the most recent file is used; not used: %s.\n",
                                FN, paste(gone, collapse = "; ")))
  raw <- raw[keep, , drop = FALSE]; d0 <- d0[keep]; d1 <- d1[keep]
  cat(sprintf("NOTE: %s - aru.list: %d row(s) from %d file(s).\n", FN, nrow(raw), length(unique(raw$.file))))
  raw$.file <- NULL; rownames(raw) <- NULL
  list(raw = raw, aru = raw$aru.name, d0 = d0, d1 = d1)
}

#' $aru.label of each record from the aru.list heading (internal)
#'
#' See "ARU labels" in the Details of \code{batz.generate.pltfr_bat.calls()}.
#' @return list: \code{$label} (one per row of \code{data}; may list several
#'   names separated by ";"), \code{$heading} (the heading used) and
#'   \code{$log} (records with no aru.list value: \code{$aru.name},
#'   \code{$date.start}, \code{$date.end}, \code{$number.records},
#'   \code{$problem}; \code{NULL} when none).
#' @keywords internal
#' @noRd
calls.label <- function(data, night, al, heading, FN) {
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  an <- trimws(as.character(data$aru.name))
  if (!is.character(heading) || length(heading) != 1 || blank(heading)) stop(FN, ": groupby.heading must be one heading name, e.g. \"aru.label\".", call. = FALSE)
  is.label <- key(heading) == "arulabel"
  hcol <- if (!is.null(al)) names(al$raw)[key(names(al$raw)) == key(heading)][1] else NA_character_
  if (is.label && (is.null(al) || is.na(hcol))) {
    if (!is.null(al)) cat(sprintf("NOTE: %s - the aru.list has no $aru.label column - $aru.label is $aru.name.\n", FN))
    lab <- an
    j <- which(key(names(data)) == "arulabel")
    if (length(j)) {
      dl <- trimws(as.character(data[[j[1]]])); ok <- !blank(dl); lab[ok] <- dl[ok]
      cat(sprintf("NOTE: %s - $aru.label taken from data%s.\n", FN,
                  if (any(!ok)) sprintf("; %d record(s) with a blank $aru.label take their $aru.name", sum(!ok)) else ""))
    } else if (is.null(al)) cat(sprintf("NOTE: %s - no aru.list: $aru.label is $aru.name.\n", FN))
    return(list(label = lab, heading = "aru.label", log = NULL))
  }
  if (is.null(al) || is.na(hcol)) stop("aru.list does not have the heading called by groupby.heading , check file and function settings.",
                                       if (is.null(al)) " (no aru.list file found in dir.load)" else sprintf(" (groupby.heading = \"%s\")", heading),
                                       call. = FALSE)
  ## one row per ARU of each aru.list row ("NWS03;NWS01;NWS02" -> three ARUs with that row's value and dates)
  val <- trimws(al$raw[[hcol]])
  nm <- strsplit(as.character(al$aru), ";", fixed = TRUE)
  k <- rep(seq_along(nm), lengths(nm))
  dep <- data.frame(aru = tolower(trimws(unlist(nm, use.names = FALSE))), value = val[k],
                    lo = ifelse(is.na(al$d0), -Inf, as.numeric(al$d0))[k], hi = ifelse(is.na(al$d1), Inf, as.numeric(al$d1))[k],
                    stringsAsFactors = FALSE)
  dep$single <- (lengths(nm) == 1)[k]                                  # an aru.list row for this ARU alone
  dep <- dep[nzchar(dep$aru), , drop = FALSE]
  vk <- tolower(an); nt <- as.numeric(night)
  lab <- an; why <- rep("", length(an)); n.multi <- 0L; multi.ex <- character(0)
  for (kk in unique(vk)) {
    recs <- which(vk == kk); rows <- which(dep$aru == kk)
    if (!length(rows)) { why[recs] <- "no matching aru.name in aru.list by date/time"; next }
    for (i in recs) {
      if (is.na(nt[i])) { why[i] <- "no readable night"; next }
      h <- rows[dep$lo[rows] <= nt[i] & nt[i] <= dep$hi[rows]]
      if (!length(h)) { why[i] <- "no matching aru.name in aru.list by date/time"; next }
      v <- unique(dep$value[h][!blank(dep$value[h])])
      if (!length(v)) { why[i] <- sprintf("blank $%s in aru.list", hcol); next }
      if (length(v) > 1) { n.multi <- n.multi + 1L; if (length(multi.ex) < 3) multi.ex <- unique(c(multi.ex, sprintf("%s: %s", an[i], paste(v, collapse = " + ")))) }
      lab[i] <- paste(v, collapse = ";")
    }
  }
  if (n.multi) cat(sprintf("NOTE: %s - %d record(s) fall in more than one aru.list row and are counted under each row's $%s (e.g. %s).\n",
                           FN, n.multi, hcol, paste(multi.ex, collapse = "; ")))
  log <- NULL
  if (any(nzchar(why))) {
    i <- which(nzchar(why)); g <- paste(an[i], why[i], sep = "\r")
    log <- do.call(rbind, lapply(split(i, factor(g, levels = unique(g))), function(r) {
      d <- night[r]; d <- d[!is.na(d)]
      data.frame(aru.name = an[r[1]], date.start = if (length(d)) format(min(d)) else NA_character_,
                 date.end = if (length(d)) format(max(d)) else NA_character_, number.records = length(r),
                 problem = why[r[1]], stringsAsFactors = FALSE)
    }))
    rownames(log) <- NULL
    cat(sprintf("NOTE: %s - %d record(s) with no $%s in the aru.list take their $aru.name as $aru.label (listed in the log tab): %s.\n", FN,
                length(i), hcol, paste(sprintf("%s (%s, %d)", log$aru.name, log$problem, log$number.records), collapse = "; ")))
  }
  list(label = lab, heading = hcol, log = log, deploy = dep)
}


#' Pooling helpers for batz.generate.pltfr_bat.calls() (internal)
#'
#' \code{plotframe.parse.interval()} turns text such as \code{"1day"},
#' \code{"2 day"}, \code{"1 hour"}, \code{"2hr"}, \code{"15 min"},
#' \code{"20min"} or \code{"1 week"} into minutes, and stops on a value that
#' is not recognized, under 1 minute, or not whole minutes/days.
#' \code{plotframe.interval.label()} turns minutes back into a label
#' (\code{"1 day"}, \code{"2 hour"}, \code{"15 min"}).
#' \code{plotframe.pool.origin()} turns \code{groupby.datestart} into the date
#' multi-day pools are counted from (and, for a month or \code{"julian"}, the
#' yearly restart date).
#' @keywords internal
#' @noRd
plotframe.parse.interval <- function(x, arg = "groupby.interval") {
  if (!is.character(x) || length(x) != 1 || is.na(x)) stop("`", arg, "` must be one text value, e.g. \"1day\", \"2 hour\" or \"15 min\".")
  s <- tolower(gsub("\\s+", "", x))
  m <- regmatches(s, regexec("^([0-9]*\\.?[0-9]+)?(minutes|minute|mins|min|m|hours|hour|hrs|hr|h|days|day|d|weeks|week|wks|wk|w)$", s))[[1]]
  if (length(m) == 0) stop("`", arg, "` = \"", x, "\" not recognized - use a number and a unit, e.g. \"1day\", \"2 day\", \"1 hour\", \"15 min\" or \"1 week\".")
  n <- if (nzchar(m[2])) as.numeric(m[2]) else 1
  unit <- substr(m[3], 1, 1)
  mins <- n * switch(unit, m = 1, h = 60, d = 1440, w = 10080)
  if (!is.finite(mins) || mins <= 0) stop("`", arg, "` must be greater than zero.")
  if (mins < 1) stop("`", arg, "` = \"", x, "\" may not be less than \"1 minute\".")
  if (mins > 1440 && mins %% 1440 != 0) stop("`", arg, "` = \"", x, "\": intervals longer than a day must be whole days (e.g. \"2 day\", \"1 week\").")
  if (mins < 1440 && abs(mins - round(mins)) > 1e-9) stop("`", arg, "` = \"", x, "\": intervals shorter than a day must be whole minutes.")
  mins
}

#' @keywords internal
#' @noRd
plotframe.interval.label <- function(mins) {
  if (mins %% 1440 == 0) paste(mins / 1440, "day")
  else if (mins %% 60 == 0) paste(mins / 60, "hour")
  else paste(mins, "min")
}

#' @keywords internal
#' @noRd
plotframe.pool.origin <- function(pool.start, d, arg = "groupby.datestart") {
  if (!is.character(pool.start) || length(pool.start) != 1 || is.na(pool.start)) stop("`", arg, "` must be one text value.")
  ps <- trimws(pool.start); low <- tolower(ps)
  if (all(is.na(d))) stop("No usable dates to pool.")
  if (low == "observed") return(list(origin = min(d, na.rm = TRUE)))
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", ps)) {
    o <- as.Date(ps)
    if (is.na(o)) stop("`", arg, "` = \"", ps, "\" is not a valid date.")
    return(list(origin = o))
  }
  month <- NA_integer_
  if (low == "julian") month <- 1L
  mm <- regmatches(low, regexec("^%m\\s*=\\s*<?\\s*([0-9]{1,2})\\s*>?$", low))[[1]]
  if (length(mm) == 2) month <- as.integer(mm[2])
  if (is.na(month)) {
    hit <- which(substr(tolower(month.name), 1, 3) == substr(low, 1, 3) &
                 startsWith(tolower(month.name), low))
    if (length(hit) == 1 && nchar(low) >= 3) month <- hit
  }
  if (is.na(month) || month < 1 || month > 12) {
    stop("`", arg, "` = \"", ps, "\" not recognized - use \"observed\", a date \"YYYY-MM-DD\", ",
         "a month (\"%m = 1\", \"jan\" or \"January\") or \"julian\".")
  }
  ## restart every year on the 1st of that month
  y <- as.integer(format(d, "%Y"))
  start.this <- as.Date(sprintf("%04d-%02d-01", y, month))
  y <- ifelse(!is.na(d) & d < start.this, y - 1L, y)
  origin <- as.Date(sprintf("%04d-%02d-01", y, month))
  cycle.end <- as.Date(sprintf("%04d-%02d-01", y + 1L, month))
  list(origin = origin, cycle.end = cycle.end)
}


#' $aru.serial / old $serial reconciliation for batz.generate.pltfr_bat.calls() (internal)
#'
#' \code{$aru.serial} is the current header; \code{$serial} is the old one.
#' Returns \code{data} with exactly one \code{$aru.serial} column (and no
#' \code{$serial}), printing a WARNING for each case - see "Serial numbers" in
#' the Details of \code{batz.generate.pltfr_bat.calls()}.
#' @keywords internal
#' @noRd
plotframe.reconcile.serial <- function(data) {
  std <- standardize.headers(names(data))
  new.idx <- which(std == "aru_serial")
  old.idx <- which(std == "serial")
  is.blank <- function(x) is.na(x) | !nzchar(trimws(x))

  if (length(new.idx) > 0 && length(old.idx) > 0) {
    new.vals <- as.character(data[[new.idx[1]]])
    old.vals <- as.character(data[[old.idx[1]]])
    new.blank <- is.blank(new.vals)
    old.blank <- is.blank(old.vals)
    n.missing.new <- sum(new.blank & !old.blank)
    n.missing.old <- sum(old.blank & !new.blank)
    n.diff <- sum(!new.blank & !old.blank & trimws(new.vals) != trimws(old.vals))

    if (n.missing.new > 0 || n.missing.old > 0) {
      cat(sprintf(paste0("WARNING: Check input file, it has both $aru.serial & $serial headers.\n",
                         "  %d row(s) of data are missing from $aru.serial\n",
                         "  %d row(s) of data are missing from $serial\n"),
                  n.missing.new, n.missing.old))
    }
    if (n.diff > 0) {
      cat(sprintf(paste0("WARNING: Check input file, it has both $aru.serial & $serial headers. There were\n",
                         "  %d row(s) of data which did not match between the two, defaulted to $aru.serial for those records.\n"),
                  n.diff))
    }
    if (n.missing.new == 0 && n.missing.old == 0 && n.diff == 0) {
      cat("WARNING: Check input file, it has both $aru.serial & $serial headers (their values match - $aru.serial was used).\n")
    }

    ## fill each blank $aru.serial from $serial; where both have data,
    ## $aru.serial wins
    new.vals[new.blank] <- old.vals[new.blank]
    data[[new.idx[1]]] <- new.vals
    names(data)[new.idx[1]] <- "aru.serial"
    data <- data[, -old.idx, drop = FALSE]
  } else if (length(old.idx) > 0) {
    names(data)[old.idx[1]] <- "aru.serial"
    cat("WARNING: Check input file, $aru.serial was absent, but the old header $serial was present - that was used instead.\n")
  } else if (length(new.idx) > 0) {
    names(data)[new.idx[1]] <- "aru.serial"
  } else {
    data$aru.serial <- rep("missing", nrow(data))
    cat("WARNING: input file was missing $aru.serial - added it with the value \"missing\" as a placeholder. ",
        "Check input file to allow later QA/QC.\n", sep = "")
  }

  vals <- as.character(data$aru.serial)
  n.no.serial <- sum(is.blank(vals) | tolower(trimws(vals)) == "missing")
  if (n.no.serial > 0) {
    cat(sprintf("WARNING: %d row(s) of data did not have a serial number.\n", n.no.serial))
  }

  data
}

