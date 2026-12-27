#' Tidy a vetted acoustic detection file before it goes into other batz functions
#'
#' Applies the usual clean-up steps for vetted detection files: lower-case
#' headers, rename the site and manual-ID columns to \code{$aru.name} and
#' \code{$species}, recode ARU names, add a \code{$community} column (taken
#' from the letters at the start of each ARU name) and a \code{$project}
#' column, and force the sign of the latitude/longitude (e.g. all latitudes
#' south of the equator). Each step can be switched off. Returns the tidied
#' data frame and, by default, writes it to an Excel file.
#'
#' @param data (required) Data frame of vetted detections, one row per recording.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aru.recode (optional, default = \code{NULL}) Data frame, default \code{NULL} (no recoding). Recodes
#'   ARU names: column 1 = name in the file, column 2 = new name (read by
#'   position, like \code{\link{batz.prep_rename}}). Matching ignores
#'   case and outer spaces.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param community.recode (optional, default = \code{NULL}) Data frame, default \code{NULL}. Column 1 =
#'   community code as derived, column 2 = community to use (by position,
#'   case ignored). Applied after \code{community.suffix.drop}.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}: start of the file
#'   name. \code{""} uses \code{project} if given, otherwise \code{"vetted"}.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the Excel file is
#'   written to (created if needed).
#' @param community.add (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Fill \code{$community}
#'   from \code{$aru.name} (see \code{community.pattern},
#'   \code{community.suffix.drop}, \code{community.recode}).
#' @param community.overwrite (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{FALSE}
#'   only fills blank \code{$community} values (or creates the column);
#'   \code{TRUE} replaces every value.
#' @param community.pattern (optional, default = \code{"^[A-Za-z]+"}) Character, default \code{"^[A-Za-z]+"}. Regular
#'   expression for the part of \code{$aru.name} that is the community
#'   code - by default the letters before the first digit or other
#'   character (\code{"OLMN3"} gives \code{"OLMN"}, \code{"ES902"} gives
#'   \code{"ES"}).
#' @param community.suffix.drop (optional, default = \code{"BC"}) Character vector, default \code{"BC"}.
#'   Endings removed from the community code (case ignored), so base-camp
#'   ARUs join their community (\code{"KABC_06"} gives \code{"KABC"}, then
#'   \code{"KA"}). Use \code{character(0)} to keep them separate.
#' @param duplicates.remove (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{TRUE}
#'   drops exact duplicate rows (reported). Off by default so the tidied
#'   file keeps every record; \code{\link{batz.generate.pltfr_bat.group}}
#'   and \code{\link{batz.plot.heatmap_activity.site}} remove duplicates
#'   themselves.
#' @param headers.lower (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Lower-case every
#'   header (spaces and punctuation are kept, e.g. \code{"DATE-12"} becomes
#'   \code{"date-12"}, \code{"IN FILE"} becomes \code{"in file"}).
#' @param headers.rename (optional, default = \code{c(site = "aru.name", `manual id` = "species")}) Named character vector, default
#'   \code{c("site" = "aru.name", "manual id" = "species")}: old header =
#'   new header. Old headers are matched ignoring case, spaces and
#'   punctuation (\code{"MANUAL ID"}, \code{"Manual_ID"} and
#'   \code{"manual.id"} all match \code{"manual id"}). A rename is skipped,
#'   with a NOTE, when the new header already exists. \code{NULL} = no
#'   renaming. Duplicate headers after renaming stop the function.
#' @param latitude.sign (optional, default = \code{"asis"}) Character, default \code{"asis"}. \code{"south"}
#'   makes every latitude negative, \code{"north"} positive, \code{"asis"}
#'   leaves them. The column is found as \code{$latitude} or \code{$lat}.
#' @param longitude.sign (optional, default = \code{"asis"}) Character, default \code{"asis"}. \code{"west"}
#'   makes every longitude negative, \code{"east"} positive, \code{"asis"}
#'   leaves them. Found as \code{$longitude}, \code{$long} or \code{$lon}.
#' @param project (optional, default = \code{""}) Character, default \code{""}. Value written to
#'   \code{$project} for every row (e.g. \code{"South"}). \code{""} leaves
#'   \code{$project} as it is (or absent).
#' @param snake_case (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{TRUE} replaces every
#'   \code{"."} in the output headers with \code{"_"} and changes nothing else
#'   (\code{snake.headers()}), so \code{"aru.name"} becomes \code{"aru_name"}
#'   and \code{"date-12"} stays \code{"date-12"}.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Simplifies accented
#'   letters and removes other non-ASCII characters (headers and values).
#' @param write.output (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Write the result as
#'   \verb{<project.name>_vetted.format_<DATE1>to<DATE2>_<timestamp>.xlsx}
#'   (dates = earliest/latest value of \code{$date-12} or, failing that,
#'   \code{$date.monitoringnight}, read as \code{m/d/Y}, \code{Y-m-d},
#'   \code{m/d/y} or \code{Y/m/d}; \code{nodata} when there is no such
#'   column or the dates can't be read; timestamp = \code{YYYYMMDDHHMMSS}).
#'   The workbook has the tabs \code{data} (the formatted data), \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log} (everything the function printed, then its own log rows) (the format log rows). The saved name is printed.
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
#' @return The tidied data frame. Columns are those of \code{data}, renamed
#'   as above, plus \code{$community} (placed straight after \code{$species})
#'   and \code{$project} (straight after \code{$community}, else
#'   \code{$species}) when added; at the end if there is no such column. A
#'   one-row-per-step summary is attached as \code{attr(result,
#'   "format.log")} with columns \code{$step}, \code{$rows.changed},
#'   \code{$note}; each entry is also printed. With \code{write.output =
#'   TRUE} the data frame is also saved (see \code{write.output}).
#'
#' @details
#' Steps run in this order: special characters, lower-case headers,
#' header renames, duplicate removal, ARU recode, community, project,
#' latitude/longitude sign, snake_case, write. A step that needs a column
#' the data doesn't have (e.g. \code{$aru.name} for the community step) is
#' skipped with a NOTE rather than stopping the run.
#'
#' \strong{Community.} By default every \code{$community} is the letters at
#' the start of \code{$aru.name}, with the base-camp \code{"BC"} ending
#' removed (\code{ILBC_08} gives \code{IL}, \code{KABC_06} gives \code{KA}).
#' Records whose \code{$aru.name} doesn't match \code{community.pattern} get
#' no community (NOTE). Base-camp ARU names that need recoding first (e.g.
#' \code{"Basecamp 6"}) are handled with \code{aru.recode}.
#'
#' \strong{Coordinates.} Only the sign is changed. Non-numeric values in the
#' latitude/longitude column become \code{NA} (the count is in the log).
#'
#' @examples
#' \dontrun{
#' raw <- read.csv("Complete_Acoustic_Amboseli_Bat_Survey_SKvetted.csv",
#'                 check.names = FALSE)
#' basecamp <- data.frame(old = c("Basecamp 6", "Basecamp 7"),
#'                        new = c("KABC_06", "KABC_07"))
#' south <- batz.prep_format.vetted(raw, aru.recode = basecamp,
#'                                          project = "South",
#'                                          latitude.sign = "south")
#' }
#'
#' @export
batz.prep_format.vetted <- function(data,
                                            aru.recode = NULL,
                                            community.recode = NULL,
                                            project.name = batz.util_session.default("project.name", ""),
                                            save.auto = TRUE,
                                            dir.save = getwd(),
                                            community.add = TRUE,
                                            community.overwrite = FALSE,
                                            community.pattern = "^[A-Za-z]+",
                                            community.suffix.drop = "BC",
                                            duplicates.remove = FALSE,
                                            headers.lower = TRUE,
                                            headers.rename = c("site" = "aru.name", "manual id" = "species"),
                                            latitude.sign = "asis",
                                            longitude.sign = "asis",
                                            project = "",
                                            snake_case = FALSE,
                                            strip.special = TRUE,
                                            write.output = TRUE,
                                            beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.prep_format.vetted")
  if (util_is.layered(aru.recode)) aru.recode <- util_df.layer(aru.recode, "aru.recode", "batz.prep_format.vetted")
  aru.recode <- util_headers.std(aru.recode)   # headings with "." or "_"
  if (util_is.layered(community.recode)) community.recode <- util_df.layer(community.recode, "community.recode", "batz.prep_format.vetted")
  community.recode <- util_headers.std(community.recode)   # headings with "." or "_"
  sv <- util_saver(save.auto, "batz.prep_format.vetted")   # TRUE save / FALSE / "print" / "generate <n>"

  FN <- "batz.prep_format.vetted"
  if (!is.data.frame(data)) stop(FN, ": `data` must be a data frame.", call. = FALSE)
  latitude.sign <- match.arg(tolower(latitude.sign), c("asis", "south", "north"))
  longitude.sign <- match.arg(tolower(longitude.sign), c("asis", "west", "east"))
  if (!is.null(headers.rename) && (is.null(names(headers.rename)) || any(!nzchar(names(headers.rename))))) {
    stop(FN, ": `headers.rename` must be a named vector, old header = new header.", call. = FALSE)
  }

  log <- data.frame(step = character(0), rows.changed = integer(0), note = character(0),
                    stringsAsFactors = FALSE)
  add.log <- function(step, n, note) {
    log[nrow(log) + 1, ] <<- list(step, as.integer(n), note)
    cat(sprintf("%s: %s\n", step, note))
  }
  find.col <- function(df, candidates) {
    hit <- match(standardize.headers(candidates), standardize.headers(names(df)))
    hit <- hit[!is.na(hit)]
    if (length(hit) == 0) NA_integer_ else hit[1]
  }
  key <- function(v) tolower(trimws(as.character(v)))
  ## put a newly added column straight after column `after` (if present)
  place.after <- function(df, col, after) {
    a <- find.col(df, after)
    if (is.na(a)) return(df)
    others <- setdiff(names(df), col)
    df[, append(others, col, after = match(names(df)[a], others)), drop = FALSE]
  }

  ## ---- special characters ---------------------------------------------------
  s <- special.strip(data, strip.special)
  data <- s$df
  if (isTRUE(strip.special) && length(s$headers) > 0) {
    add.log("strip.special", NA, paste("special characters removed in:", paste(s$headers, collapse = ", ")))
  }

  ## ---- headers --------------------------------------------------------------
  if (isTRUE(headers.lower)) {
    n <- sum(names(data) != tolower(names(data)))
    names(data) <- tolower(names(data))
    add.log("headers.lower", n, sprintf("%d header(s) lower-cased", n))
  }
  if (!is.null(headers.rename) && length(headers.rename) > 0) {
    for (old in names(headers.rename)) {
      new <- headers.rename[[old]]
      i <- find.col(data, old)
      if (is.na(i)) next
      if (names(data)[i] == new) next
      if (new %in% names(data)) {
        add.log("headers.rename", 0, sprintf("NOTE '%s' not renamed - '%s' already exists", names(data)[i], new))
        next
      }
      add.log("headers.rename", 0, sprintf("'%s' -> '%s'", names(data)[i], new))
      names(data)[i] <- new
    }
  }
  dup.names <- unique(names(data)[duplicated(names(data))])
  if (length(dup.names) > 0) {
    stop(FN, ": duplicate header(s) after renaming: ", paste(dup.names, collapse = ", "), call. = FALSE)
  }

  ## ---- duplicates -----------------------------------------------------------
  if (isTRUE(duplicates.remove)) {
    dup <- duplicated(data)
    data <- data[!dup, , drop = FALSE]
    add.log("duplicates.remove", sum(dup), sprintf("%d exact duplicate row(s) removed", sum(dup)))
  }

  aru.col <- find.col(data, "aru.name")

  ## ---- ARU recode -------------------------------------------------------------
  if (!is.null(aru.recode)) {
    if (!is.data.frame(aru.recode) || ncol(aru.recode) < 2) {
      stop(FN, ": `aru.recode` must be a data frame with at least two columns (old, new).", call. = FALSE)
    }
    if (is.na(aru.col)) {
      add.log("aru.recode", 0, "NOTE skipped - no $aru.name column")
    } else {
      old <- as.character(data[[aru.col]])
      m <- match(key(old), key(aru.recode[[1]]))
      hit <- !is.na(m)
      data[[aru.col]][hit] <- trimws(as.character(aru.recode[[2]][m[hit]]))
      unused <- setdiff(key(aru.recode[[1]]), key(old))
      add.log("aru.recode", sum(hit), sprintf("%d record(s) recoded across %d ARU name(s)%s", sum(hit),
              length(unique(old[hit])),
              if (length(unused) > 0) paste0("; not found in data: ", paste(unused, collapse = ", ")) else ""))
    }
  }

  ## ---- community ---------------------------------------------------------------
  if (isTRUE(community.add)) {
    if (is.na(aru.col)) {
      add.log("community", 0, "NOTE skipped - no $aru.name column")
    } else {
      aru <- trimws(as.character(data[[aru.col]]))
      code <- regmatches(aru, regexpr(community.pattern, aru))
      comm <- rep(NA_character_, length(aru))
      comm[regexpr(community.pattern, aru) > 0 & !is.na(aru)] <- code
      for (suf in community.suffix.drop[nzchar(community.suffix.drop)]) {
        ends <- !is.na(comm) & nchar(comm) > nchar(suf) &
          toupper(substring(comm, nchar(comm) - nchar(suf) + 1)) == toupper(suf)
        comm[ends] <- substring(comm[ends], 1, nchar(comm[ends]) - nchar(suf))
      }
      if (!is.null(community.recode)) {
        if (!is.data.frame(community.recode) || ncol(community.recode) < 2) {
          stop(FN, ": `community.recode` must be a data frame with at least two columns.", call. = FALSE)
        }
        m <- match(key(comm), key(community.recode[[1]]))
        comm[!is.na(m)] <- trimws(as.character(community.recode[[2]][m[!is.na(m)]]))
      }
      com.col <- find.col(data, "community")
      if (is.na(com.col)) {
        data$community <- comm
        data <- place.after(data, "community", "species")
        n <- sum(!is.na(comm))
        add.log("community", n, sprintf("$community added: %s", paste(sort(unique(comm[!is.na(comm)])), collapse = ", ")))
      } else {
        cur <- as.character(data[[com.col]])
        fill <- if (isTRUE(community.overwrite)) rep(TRUE, length(cur)) else (is.na(cur) | !nzchar(trimws(cur)))
        fill <- fill & !is.na(comm)
        changed <- fill & (is.na(cur) | cur != comm)
        data[[com.col]][fill] <- comm[fill]
        add.log("community", sum(changed), sprintf("%d $community value(s) %s", sum(changed),
                if (isTRUE(community.overwrite)) "replaced" else "filled where blank"))
      }
      if (any(is.na(comm))) {
        add.log("community", 0, sprintf("NOTE %d record(s) have an $aru.name that doesn't match community.pattern", sum(is.na(comm))))
      }
    }
  }

  ## ---- project -----------------------------------------------------------------
  if (!is.null(project) && length(project) == 1 && !is.na(project) && nzchar(trimws(project))) {
    p.col <- find.col(data, "project")
    if (is.na(p.col)) {
      data$project <- trimws(project)
      data <- place.after(data, "project", c("community", "species"))
      add.log("project", nrow(data), sprintf("$project added = '%s'", trimws(project)))
    } else {
      changed <- sum(is.na(data[[p.col]]) | as.character(data[[p.col]]) != trimws(project))
      data[[p.col]] <- trimws(project)
      add.log("project", changed, sprintf("$project set to '%s' (%d value(s) changed)", trimws(project), changed))
    }
  }

  ## ---- coordinate signs ---------------------------------------------------------
  set.sign <- function(cands, sign.word, neg.word, label) {
    if (sign.word == "asis") return(invisible(NULL))
    i <- find.col(data, cands)
    if (is.na(i)) {
      add.log(label, 0, "NOTE skipped - no column found")
      return(invisible(NULL))
    }
    v <- suppressWarnings(as.numeric(as.character(data[[i]])))
    bad <- !is.na(data[[i]]) & nzchar(trimws(as.character(data[[i]]))) & is.na(v)
    want.neg <- sign.word == neg.word
    flip <- !is.na(v) & ((want.neg & v > 0) | (!want.neg & v < 0))
    v[flip] <- -v[flip]
    data[[i]] <<- v
    add.log(label, sum(flip), sprintf("%d value(s) of $%s made %s%s", sum(flip), names(data)[i],
            if (want.neg) "negative" else "positive",
            if (any(bad)) sprintf("; %d non-numeric value(s) set to NA", sum(bad)) else ""))
  }
  set.sign(c("latitude", "lat"), latitude.sign, "south", "latitude.sign")
  set.sign(c("longitude", "long", "lon"), longitude.sign, "west", "longitude.sign")

  ## ---- output ----------------------------------------------------------------------
  rownames(data) <- NULL
  if (isTRUE(snake_case)) names(data) <- snake.headers(names(data))

  if (isTRUE(write.output)) {
    d.col <- find.col(data, c("date-12", "date.monitoringnight"))
    token <- "nodata"
    if (!is.na(d.col)) {
      x <- as.character(data[[d.col]])
      x <- x[!is.na(x) & nzchar(trimws(x))]
      for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y", "%Y/%m/%d")) {
        p <- as.Date(x, format = fmt)
        if (length(p) > 0 && !any(is.na(p))) {
          token <- sprintf("%sto%s", format(min(p), "%Y%m%d"), format(max(p), "%Y%m%d"))
          break
        }
      }
    }
    base <- if (nzchar(project.name)) project.name else if (nzchar(trimws(project))) trimws(project) else "vetted"
    fname <- sprintf("%s_vetted.format_%s_%s.xlsx", base, token, format(Sys.time(), "%Y%m%d%H%M%S"))
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    sv$xlsx(list(vetted.format = data, log = log), file.path(dir.save, fname))
  }

  attr(data, "format.log") <- log
  data
  })
}
