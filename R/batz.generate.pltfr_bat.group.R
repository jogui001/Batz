#' Summarize bat-acoustic detections per community (conservancy) into a plotting-ready frame
#'
#' Builds one row per project x year x community x species giving the total
#' number of observations, how many sites (\code{$aru.name}) were sampled in
#' that community and how many of them detected the species, and the matching
#' site-night counts. A second run pools every year together per project with
#' \code{$year = "all"}. Species on \code{species.list} that were never
#' detected in a community get zeros, so every community/year has a row for
#' every species.
#'
#' @param data (required) Data frame of vetted detections, one row per recording (see
#'   Details for required columns).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param family.ref (optional, default = \code{NULL}) Data frame, default \code{NULL}. Used to fill
#'   \code{$family}: a \code{family} column and a \code{species} and/or
#'   \code{genus} column (headers matched with \code{canonicalize.headers()}).
#'   \code{NULL} uses only the built-in genus table. See \strong{Family} in
#'   Details.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}: start of the output
#'   file name. \code{""} uses \code{"plotframe"}.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the output Excel file is
#'   written to when \code{write.output = TRUE}.
#' @param duplicates.remove (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Drop exact
#'   duplicate rows from \code{data} before counting; the number dropped is
#'   reported with \code{message()}.
#' @param groupby.date (optional, default = \code{"date.monitoringnight"}) Character, default \code{"date.monitoringnight"}.
#'   Name of the monitoring-night date column (same as in
#'   \code{\link{batz.generate.pltfr_bat.calls}}).
#' @param snake_case (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{TRUE} replaces every
#'   \code{"."} in the output column names with \code{"_"} and changes nothing
#'   else (\code{snake.headers()}), e.g. \code{$date_monitoringnight_sampled}.
#' @param species.list (optional, default = \code{NULL}) Character vector, default \code{NULL}. Every species to
#'   report; each gets a row for every project/year/community, zero-filled
#'   where not detected. \code{NULL} uses the unique species in \code{data}
#'   (sorted).
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Simplifies accented
#'   letters and removes other non-ASCII characters from \code{data} (this
#'   function's local copy only) before matching.
#' @param write.output (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Write the output Excel file
#'   to \code{dir.save} as
#'   \verb{<project.name>_bat.group_<DATE1>to<DATE2>_<timestamp>.xlsx}
#'   (dates = first/last monitoring night, \code{YYYYMMDD}, or \code{nodata}
#'   when the nights can't be read as dates; timestamp = save time,
#'   \code{YYYYMMDDHHMMSS}), with the tabs
#'   \code{data} (the bat.group table), \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log} (everything the function printed, then its own log rows). The saved name is printed.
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
#' @return A data frame with columns \code{$year} (text, because of
#'   \code{"all"}), \code{$community}, \code{$species}, \code{$family},
#'   \code{$observation.count}, \code{$sites_sampled}, \code{$sites_detected},
#'   \code{$date.monitoringnight_sampled},
#'   \code{$date.monitoringnight_detected}, \code{$project} (snake_case if
#'   \code{snake_case = TRUE}), sorted by project, year (numeric, \code{"all"}
#'   last), community and \code{species.list} order. With
#'   \code{write.output = TRUE} it is also saved as an Excel file.
#'
#' @details
#' \strong{Required input columns} (matched with \code{canonicalize.headers()},
#' so dot-, underscore-, space- or mixed-case spellings are all accepted -
#' e.g. \code{aru.name}/\code{aru_name}/\code{ARU Name}): \code{year},
#' \code{project}, \code{community}, \code{aru.name}, \code{species}, and
#' the monitoring-night date column named by \code{groupby.date}. A raw
#' Kaleidoscope-style export usually has the monitoring night as
#' \code{DATE-12} (the date of the recording minus 12 hours); pass
#' \code{groupby.date = "date-12"} for that, or rename it first. A missing
#' column stops the function.
#'
#' \strong{Definitions} (each row = one project/year/community/species):
#' \itemize{
#'   \item \code{$observation.count} - number of records (rows) of that
#'     species. Each row of the input is one observation (one recording
#'     file).
#'   \item \code{$sites_sampled} - number of unique \code{$aru.name} in the
#'     community, counting every record (including noise/NoID and species
#'     not on \code{species.list}).
#'   \item \code{$sites_detected} - number of unique \code{$aru.name} in the
#'     community where the species was recorded.
#'   \item \code{$date.monitoringnight_sampled} - for every \code{$aru.name}
#'     in the community, its number of unique monitoring nights, summed
#'     (i.e. the number of unique ARU-nights).
#'   \item \code{$date.monitoringnight_detected} - the same, counting only
#'     nights where that ARU recorded the species.
#' }
#'
#' \strong{Sampling effort comes from the records themselves.} A night when
#' an ARU was running but saved no recordings at all is not in the data, so
#' it is not counted in \code{$date.monitoringnight_sampled}.
#'
#' \strong{\code{$year = "all"}.} The pooled run counts unique ARUs and
#' unique ARU-nights across all years of a project. An ARU name reused in
#' two years counts as one site in the pooled row.
#'
#' \strong{Species not on \code{species.list}.} Their records still count
#' toward sampling effort (\code{$sites_sampled},
#' \code{$date.monitoringnight_sampled}) but get no row of their own; a
#' \code{warning()} lists them with record counts, so a spelling mismatch
#' (e.g. \code{"Rhinilophus"} vs \code{"Rhinolophus"}) is easy to spot.
#'
#' \strong{Family.} Each species is matched, in this order, to: (1) a
#' \code{species} row in \code{family.ref}; (2) a \code{genus} row in
#' \code{family.ref}; (3) a built-in table of East African bat genera (first
#' word of the species name, case ignored). Non-bat classes (names starting
#' with insect, noise, NoID, Unid or Unk) are left blank. Any other species
#' that finds no family is left blank and named in a \code{warning()} - this
#' also catches misspelt genera (e.g. \code{"Rhinilophus"}); fix the data,
#' or pass \code{family.ref = data.frame(genus = "Rhinilophus", family =
#' "Rhinolophidae")}.
#'
#' \strong{Incomplete rows.} A record with a blank \code{year},
#' \code{project}, \code{community}, \code{aru.name} or monitoring night
#' cannot be placed and is dropped with a \code{warning()}. A record with a
#' blank \code{species} still counts toward sampling effort but is never a
#' species row.
#'
#' \strong{File dates.} The monitoring nights in the file name are read as
#' \code{m/d/Y}, \code{Y-m-d}, \code{m/d/y} or \code{Y/m/d} (the first format
#' that reads every night).
#'
#' @seealso \code{\link{batz.generate.pltfr_bat.calls}}
#'
#' @examples
#' \dontrun{
#' vetted <- read.csv("Complete_Acoustic_Amboseli_Bat_Survey_SKvetted.csv",
#'                    check.names = FALSE)
#' spp <- c("Mops condylurus/pumilus", "Otomops harrisoni", "Coleura afra")
#' plfr.bat.group <- batz.generate.pltfr_bat.group(
#'   vetted, species.list = spp, groupby.date = "date-12",
#'   project.name = "south")
#' }
#'
#' @export
batz.generate.pltfr_bat.group <- function(data,
                                              family.ref = NULL,
                                              project.name = batz.util_session.default("project.name", ""),
                                              save.auto = TRUE,
                                              dir.save = getwd(),
                                              duplicates.remove = TRUE,
                                              groupby.date = "date.monitoringnight",
                                              snake_case = FALSE,
                                              species.list = NULL,
                                              strip.special = TRUE,
                                              write.output = TRUE,
                                              beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.generate.pltfr_bat.group")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  groupby.date <- util_headers.name(groupby.date)
  if (util_is.layered(family.ref)) family.ref <- util_df.layer(family.ref, "family.ref", "batz.generate.pltfr_bat.group")
  family.ref <- util_headers.std(family.ref)   # headings with "." or "_"
  sv <- util_saver(save.auto, "batz.generate.pltfr_bat.group")   # TRUE save / FALSE / "print" / "generate <n>"

  if (!is.data.frame(data)) stop("`data` must be a data frame.")
  if (!is.null(species.list) && !is.character(species.list)) {
    stop("`species.list` must be a character vector (or NULL to use every species in `data`).")
  }

  ## ---- special characters + header check ---------------------------------
  data <- special.strip(data, strip.special)$df
  required.headers <- c("year", "project", "community", "aru.name", "species", groupby.date)
  data.canon <- canonicalize.headers(data, required.headers)
  if (length(data.canon$missing) > 0) {
    stop("`data` is missing these headers: ", paste(data.canon$missing, collapse = ", "))
  }
  data <- data.canon$df

  if (duplicates.remove) {
    dup <- duplicated(data)
    if (any(dup)) {
      message(sum(dup), " exact duplicate row(s) removed from `data`.")
      data <- data[!dup, , drop = FALSE]
    }
  }

  clean <- function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }
  d <- data.frame(year      = clean(data$year),
                  project   = clean(data$project),
                  community = clean(data$community),
                  aru.name  = clean(data$aru.name),
                  species   = clean(data$species),
                  night     = clean(data[[groupby.date]]),
                  stringsAsFactors = FALSE)

  ## ---- drop records that can't be placed ---------------------------------
  incomplete <- !nzchar(d$year) | !nzchar(d$project) | !nzchar(d$community) |
    !nzchar(d$aru.name) | !nzchar(d$night)
  if (any(incomplete)) {
    warning(sum(incomplete), " record(s) dropped: blank year, project, community, ",
            "aru.name or ", groupby.date, ".")
    d <- d[!incomplete, , drop = FALSE]
  }
  if (nrow(d) == 0) stop("No usable records left in `data`.")

  ## ---- species list -------------------------------------------------------
  if (is.null(species.list)) {
    species.list <- sort(unique(d$species[nzchar(d$species)]))
  } else {
    species.list <- unique(trimws(species.list))
    species.list <- species.list[!is.na(species.list) & nzchar(species.list)]
    if (length(species.list) == 0) stop("`species.list` is empty.")
  }
  off.list <- d$species[nzchar(d$species) & !(d$species %in% species.list)]
  if (length(off.list) > 0) {
    tab <- sort(table(off.list), decreasing = TRUE)
    warning("Species in `data` but not on `species.list` (counted toward sampling effort only): ",
            paste0(names(tab), " (", as.integer(tab), ")", collapse = "; "))
  }

  ## ---- add the pooled all-years run ---------------------------------------
  d <- rbind(d, transform(d, year = "all"))
  sep <- "\r"
  d$grp      <- paste(d$project, d$year, d$community, sep = sep)
  d$aru.key  <- paste(d$grp, d$aru.name, sep = sep)
  d$night.key <- paste(d$aru.key, d$night, sep = sep)

  ## ---- sampling effort per project/year/community -------------------------
  effort <- data.frame(grp = sort(unique(d$grp)), stringsAsFactors = FALSE)
  effort$sites_sampled <- as.integer(tapply(d$aru.key, d$grp, function(x) length(unique(x)))[effort$grp])
  effort$date.monitoringnight_sampled <-
    as.integer(tapply(d$night.key, d$grp, function(x) length(unique(x)))[effort$grp])

  ## ---- detections per project/year/community/species ----------------------
  det <- d[d$species %in% species.list, , drop = FALSE]
  det$key <- paste(det$grp, det$species, sep = sep)
  if (nrow(det) > 0) {
    det.sum <- data.frame(key = sort(unique(det$key)), stringsAsFactors = FALSE)
    det.sum$observation.count <- as.integer(table(det$key)[det.sum$key])
    det.sum$sites_detected <- as.integer(tapply(det$aru.key, det$key, function(x) length(unique(x)))[det.sum$key])
    det.sum$date.monitoringnight_detected <-
      as.integer(tapply(det$night.key, det$key, function(x) length(unique(x)))[det.sum$key])
  } else {
    det.sum <- data.frame(key = character(0), observation.count = integer(0),
                          sites_detected = integer(0), date.monitoringnight_detected = integer(0))
  }

  ## ---- full grid: every group x every listed species, zero-filled ---------
  grid <- expand.grid(species = species.list, grp = effort$grp, stringsAsFactors = FALSE)
  grid$key <- paste(grid$grp, grid$species, sep = sep)
  m <- match(grid$key, det.sum$key)
  fill0 <- function(v) { v[is.na(v)] <- 0L; v }
  parts <- strsplit(grid$grp, sep, fixed = TRUE)
  e <- match(grid$grp, effort$grp)

  out <- data.frame(
    year                          = vapply(parts, `[`, "", 2),
    community                     = vapply(parts, `[`, "", 3),
    species                       = grid$species,
    family                        = NA_character_,
    observation.count             = fill0(det.sum$observation.count[m]),
    sites_sampled                 = effort$sites_sampled[e],
    sites_detected                = fill0(det.sum$sites_detected[m]),
    date.monitoringnight_sampled  = effort$date.monitoringnight_sampled[e],
    date.monitoringnight_detected = fill0(det.sum$date.monitoringnight_detected[m]),
    project                       = vapply(parts, `[`, "", 1),
    stringsAsFactors = FALSE, check.names = FALSE
  )

  ## ---- family -----------------------------------------------------------------
  fam <- bat.group.lookup.family(species.list, family.ref)
  out$family <- fam[match(out$species, species.list)]

  ## ---- sort: project, year (numeric, "all" last), community, species order
  yr.num <- suppressWarnings(as.numeric(out$year))
  out <- out[order(out$project, is.na(yr.num), yr.num, out$year, out$community,
                   match(out$species, species.list)), , drop = FALSE]
  rownames(out) <- NULL

  if (snake_case) names(out) <- snake.headers(names(out))

  ## ---- write --------------------------------------------------------------
  if (write.output) {
    nights <- unique(d$night)
    parsed <- NULL
    for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y", "%Y/%m/%d")) {
      p <- as.Date(nights, format = fmt)
      if (!any(is.na(p))) { parsed <- p; break }
    }
    daterange.token <- if (!is.null(parsed)) {
      sprintf("%sto%s", format(min(parsed), "%Y%m%d"), format(max(parsed), "%Y%m%d"))
    } else "nodata"
    base.name <- if (identical(project.name, "")) "plotframe" else project.name
    file.name <- sprintf("%s_bat.group_%s_%s.xlsx", base.name, daterange.token,
                         format(Sys.time(), "%Y%m%d%H%M%S"))
    sv$xlsx(list(bat.group = out), file.path(dir.save, file.name))
  }

  out
  })
}


#' Built-in genus -> family table for batz.generate.pltfr_bat.group() (internal)
#'
#' East African bat genera (Kenya and neighbours), current family
#' placements. Genus-level so it is not affected by species-name spelling
#' or species-group labels like \code{"Mops condylurus/pumilus"}. Checked
#' with \code{stopifnot()} so the two columns can never drift apart.
#' @keywords internal
#' @noRd
bat.group.genus.family <- function() batz.db("bat.group.genus.family")   # table: Batz_reference_db, tab DB_bat.group.genus.family

#' Family of each species: family.ref species, then family.ref genus, then
#' the built-in genus table; blank ("") when not found (internal)
#' @keywords internal
#' @noRd
bat.group.lookup.family <- function(species, family.ref = NULL) {
  key <- function(x) tolower(trimws(as.character(x)))
  genus <- key(sub("\\s.*$", "", trimws(species)))
  out <- rep(NA_character_, length(species))

  if (!is.null(family.ref)) {
    if (!is.data.frame(family.ref)) stop("`family.ref` must be a data frame.")
    ref <- canonicalize.headers(family.ref, c("species", "genus", "family"))$df
    if (!"family" %in% names(ref) || !any(c("species", "genus") %in% names(ref))) {
      stop("`family.ref` needs a `family` column and a `species` and/or `genus` column.")
    }
    ok <- !is.na(ref$family) & nzchar(trimws(ref$family))
    if ("species" %in% names(ref)) {
      i <- match(key(species), key(ref$species[ok]))
      out[is.na(out)] <- trimws(ref$family[ok])[i][is.na(out)]
    }
    if ("genus" %in% names(ref)) {
      i <- match(genus, key(ref$genus[ok]))
      out[is.na(out)] <- trimws(ref$family[ok])[i][is.na(out)]
    }
  }
  tab <- bat.group.genus.family()
  i <- match(genus, key(tab$genus))
  out[is.na(out)] <- tab$family[i][is.na(out)]

  non.bat <- grepl("^(noid|unid|unk|insect|noise)", key(species))
  miss <- is.na(out) & !non.bat
  if (any(miss)) {
    warning("No $family found for: ", paste(species[miss], collapse = ", "),
            " - check the genus spelling or add it with `family.ref`.")
  }
  out[is.na(out)] <- ""
  out
}
