#' Internal engine shared by the SM log-file merge functions
#'
#' Used by \code{batz.merge_sm4.logfiles()}, \code{batz.merge_sm5.logfiles()}
#' and \code{batz.merge_sm.logfiles()}, so all three find, read, identify,
#' convert and log Song Meter summary files the same way.
#' \code{sm.logfile.schemas()} returns the three known header sets,
#' \code{sm.logfile.detect.version()} picks the version of one file and
#' \code{sm.logfile.merge()} does the merge and
#' \code{sm.logfile.save.arulist()} saves one workbook per \code{aru.list}
#' \code{$aru.name} / \code{$aru.label}.
#'
#' @details
#' \strong{Version detection.} After \code{standardize.headers()}, each
#' file's headers are compared with the three header sets:
#' \itemize{
#'   \item \code{"SM4"}: \code{date, time, lat, ns, lon, ew, power_v,
#'     temp_c, files, scrubbed, mic0_type}
#'   \item \code{"SM5.1.5"} (SM5, firmware 1.5 or earlier): \code{date,
#'     time, lat, ns, lon, ew, power_v, temp_c, acfiles, fs1files,
#'     fs2files, zc1files, zc2files, scrub1, scrub2}
#'   \item \code{"SM5.1.6"} (SM5, firmware 1.6 or later): \code{date, time,
#'     lat, ns, lon, ew, power_v, temp_c, acfiles, acl, acr}
#' }
#' A file with every header of a set is that version (if it has every
#' header of more than one set, the larger set wins). A file matching no
#' set completely is assigned the version whose \emph{distinguishing}
#' headers it has the most of (SM4: \code{files}/\code{scrubbed}/
#' \code{mic0_type}; SM5.1.5: \code{fs1files}...\code{scrub2}; SM5.1.6:
#' \code{acl}/\code{acr}; \code{acfiles} only counts when another
#' distinguishing header of that set is present) and fails with
#' "These headers are missing: ..." for that version. No distinguishing
#' header at all, or a tie, gives \code{"unknown"}.
#'
#' \strong{Loading.} Files are found with \code{list.files()} (glob
#' \code{load.pattern}, case-insensitive, recursive when \code{dir.sub =
#' TRUE}). The ARU name is the file name up to the first \code{_}. Each file
#' is read with \code{special.read.csv()} (UTF-8, falling back to Latin-1)
#' and, when \code{strip.special = TRUE}, cleaned with \code{special.strip()}
#' (accented letters simplified, other non-ASCII symbols removed) before its
#' headers are checked. A file fails (logged, not loaded) when it can't be
#' read, its version is unknown, its version is not in \code{versions.keep},
#' headers are missing, or it has no rows.
#'
#' \strong{Output columns.} \code{$aru.name}, then the version's headers
#' with \code{lat} -> \code{$latitude}, \code{lon} -> \code{$longitude},
#' \code{power_v} -> \code{$power.v},
#' \code{temp_c} -> \code{$temperature.c}, \code{mic0_type} ->
#' \code{$mic0.type}. \code{$latitude} is negative when \code{ns = "S"} and
#' \code{$longitude} negative when \code{ew = "W"} (signed decimal degrees;
#' \code{$ns}/\code{$ew} are kept). Dates such
#' as \code{2026-Jun-05} are converted to \code{2026-06-05}. With
#' \code{duplicates.remove = TRUE}, exact duplicate rows are dropped per
#' version.
#'
#' \strong{Return.} \code{sm.logfile.merge()} returns \code{list(data, log)}:
#' \code{data} is a named list with one data frame per version in
#' \code{versions.keep} (empty data frame when nothing loaded); \code{log}
#' has one row per file: \code{aru.name, filename, version, date.start,
#' date.end, date.unique, date.range, records, load.status, reason,
#' filepath}, then \code{$strip.special} (\code{"FALSE"}, \code{"TRUE NONE"}
#' or \code{"TRUE ; <header>; ..."}) and the four count columns
#' \code{$accented.letters.header}, \code{$removed.symbols.header},
#' \code{$accented.letters.data}, \code{$removed.symbols.data} (\code{NA}
#' when \code{strip.special = FALSE} or the file couldn't be read).
#'
#' @keywords internal
#' @noRd
sm.logfile.schemas <- function() {
  common <- c("date", "time", "lat", "ns", "lon", "ew", "power_v", "temp_c")
  list(
    "SM4"     = c(common, "files", "scrubbed", "mic0_type"),
    "SM5.1.5" = c(common, "acfiles", "fs1files", "fs2files", "zc1files", "zc2files", "scrub1", "scrub2"),
    "SM5.1.6" = c(common, "acfiles", "acl", "acr")
  )
}

#' Identify the SM version of one log file from its standardized headers
#' ("SM4", "SM5.1.5", "SM5.1.6" or "unknown").
#' @keywords internal
#' @noRd
sm.logfile.detect.version <- function(hdrs) {
  schemas <- sm.logfile.schemas()
  full <- vapply(schemas, function(s) all(s %in% hdrs), logical(1))
  if (any(full)) {
    cand <- names(schemas)[full]
    return(cand[which.max(lengths(schemas[cand]))])
  }
  distinct <- list(
    "SM4"     = c("files", "scrubbed", "mic0_type"),
    "SM5.1.5" = c("acfiles", "fs1files", "fs2files", "zc1files", "zc2files", "scrub1", "scrub2"),
    "SM5.1.6" = c("acfiles", "acl", "acr")
  )
  ## acfiles alone can't tell SM5.1.5 from SM5.1.6 - score it for neither
  ## on its own; it only tips the balance toward "SM5" when paired with
  ## that version's other distinguishing headers.
  score <- vapply(distinct, function(d) {
    hits <- d %in% hdrs
    if (sum(hits[d != "acfiles"]) == 0) 0 else sum(hits)
  }, numeric(1))
  if (max(score) == 0 || sum(score == max(score)) > 1) return("unknown")
  names(score)[which.max(score)]
}

#' Find, read, check and merge SM log files; returns \code{list(data, log)}.
#' @keywords internal
#' @noRd
sm.logfile.merge <- function(dir.load, dir.sub, load.pattern, duplicates.remove,
                             versions.keep, caller.name, strip.special = TRUE) {

  ## special characters (per Josh, 2026-09-30): headers where non-ASCII
  ## characters were removed in the file currently being processed - read by
  ## make.log.row() for the log's $strip.special column.
  cur.strip <- character(0)
  cur.counts <- NULL

  schemas <- sm.logfile.schemas()

  pattern.regex <- function(p) paste(vapply(p, utils::glob2rx, character(1)), collapse = "|")

  month.lookup <- c(jan = "01", feb = "02", mar = "03", apr = "04", may = "05", jun = "06",
                     jul = "07", aug = "08", sep = "09", oct = "10", nov = "11", dec = "12")

  convert.date <- function(x) {
    m <- regmatches(x, regexpr("^([0-9]{4})-([A-Za-z]{3})-([0-9]{2})$", x))
    out <- x
    has.match <- nzchar(m)
    if (any(has.match)) {
      parts <- regmatches(x[has.match], regexec("^([0-9]{4})-([A-Za-z]{3})-([0-9]{2})$", x[has.match]))
      converted <- vapply(parts, function(p) {
        mm <- month.lookup[tolower(p[3])]
        if (is.na(mm)) return(NA_character_)
        paste(p[2], mm, p[4], sep = "-")
      }, character(1))
      out[has.match] <- ifelse(is.na(converted), x[has.match], converted)
    }
    out
  }

  make.log.row <- function(aru.name, filename, filepath, version, load.status, reason,
                            date.start = NA_character_, date.end = NA_character_,
                            date.unique = NA_integer_, date.range = NA_integer_,
                            records = NA_integer_) {
    data.frame(aru.name = aru.name, filename = filename, version = version,
               date.start = date.start, date.end = date.end,
               date.unique = date.unique, date.range = date.range,
               records = records, load.status = load.status, reason = reason,
               filepath = filepath,
               special.log.cols(strip.special, cur.strip, cur.counts)[rep(1L, length(aru.name)), , drop = FALSE],
               stringsAsFactors = FALSE, row.names = NULL)
  }

  other.fn <- function(v) {
    if (v == "SM4") "batz.merge_sm4.logfiles() or batz.merge_sm.logfiles()"
    else "batz.merge_sm5.logfiles() or batz.merge_sm.logfiles()"
  }

  process.one.file <- function(f) {
    base.name <- basename(f)
    file.aru.name <- sub("_.*$", "", base.name)

    cur.strip <<- character(0)
    cur.counts <<- NULL
    raw <- tryCatch(
      special.read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, strip.white = TRUE),
      error = function(e) NULL
    )
    if (!is.null(raw)) {
      s.strip <- special.strip(raw, strip.special)
      raw <- s.strip$df
      cur.strip <<- standardize.headers(s.strip$headers)
      cur.counts <<- s.strip$counts
    }
    if (is.null(raw)) {
      return(list(data = NULL, version = "unknown",
                  log = make.log.row(file.aru.name, base.name, f, "unknown",
                                     "Failure", "could not read file")))
    }

    names(raw) <- standardize.headers(names(raw))
    version <- sm.logfile.detect.version(names(raw))

    if (version == "unknown") {
      return(list(data = NULL, version = version,
                  log = make.log.row(file.aru.name, base.name, f, version, "Failure",
                                     "could not identify SM version from headers")))
    }
    if (!(version %in% versions.keep)) {
      return(list(data = NULL, version = version,
                  log = make.log.row(file.aru.name, base.name, f, version, "Failure",
                                     paste0(version, " file - not loaded by ", caller.name,
                                            " (use ", other.fn(version), ")"))))
    }

    expected <- schemas[[version]]
    present <- expected %in% names(raw)
    headers.missing <- !all(present)
    no.data <- nrow(raw) == 0

    if (headers.missing || no.data) {
      missing.list <- paste(expected[!present], collapse = ", ")
      reason <- if (headers.missing && no.data) {
        paste0("no data and These headers are missing: ", missing.list)
      } else if (headers.missing) {
        paste0("These headers are missing: ", missing.list)
      } else {
        "no data"
      }
      return(list(data = NULL, version = version,
                  log = make.log.row(file.aru.name, base.name, f, version, "Failure", reason)))
    }

    output <- expected
    output[output == "lat"] <- "latitude"
    output[output == "lon"] <- "longitude"
    output[output == "power_v"] <- "power.v"
    output[output == "temp_c"] <- "temperature.c"
    output[output == "mic0_type"] <- "mic0.type"
    tmp <- raw[expected]
    names(tmp) <- output
    for (cn in names(tmp)) if (is.character(tmp[[cn]])) tmp[[cn]] <- trimws(tmp[[cn]])

    tmp$aru.name <- file.aru.name
    tmp$date <- convert.date(tmp$date)

    ns <- tolower(trimws(tmp$ns))
    ew <- tolower(trimws(tmp$ew))
    ## signed decimal degrees (2026-11-06, per Josh: replaces $X/$Y)
    lat <- suppressWarnings(abs(as.numeric(tmp$latitude)))
    lon <- suppressWarnings(abs(as.numeric(tmp$longitude)))
    tmp$latitude  <- ifelse(ns == "s", -lat, lat)
    tmp$longitude <- ifelse(ew == "w", -lon, lon)

    tmp <- tmp[c("aru.name", output)]

    date.vals <- tmp$date
    date.unique.n <- length(unique(date.vals))
    iso.ok <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date.vals) &
      !is.na(suppressWarnings(as.Date(date.vals, format = "%Y-%m-%d")))
    if (any(iso.ok)) {
      date.start.val <- min(date.vals[iso.ok])
      date.end.val   <- max(date.vals[iso.ok])
      date.range.val <- as.integer(as.Date(date.end.val) - as.Date(date.start.val)) + 1L
    } else {
      date.start.val <- NA_character_
      date.end.val   <- NA_character_
      date.range.val <- NA_integer_
    }

    list(data = tmp, version = version,
         log = make.log.row(file.aru.name, base.name, f, version, "Success",
                            "All headers present and observation in file",
                            date.start = date.start.val, date.end = date.end.val,
                            date.unique = date.unique.n, date.range = date.range.val,
                            records = nrow(tmp)))
  }

  all.files <- util_files.list(dir.load, pattern = pattern.regex(load.pattern), dir.sub = dir.sub, FN = caller.name)

  cat("Scanning", util_dir.label(dir.load), "(dir.sub =", dir.sub, ") ...\n")

  pieces   <- stats::setNames(lapply(versions.keep, function(v) list()), versions.keep)
  log.rows <- list()

  if (length(all.files) == 0) {
    cat("No files matching load.pattern found.\n")
  } else {
    for (f in all.files) {
      r <- process.one.file(f)
      log.rows[[length(log.rows) + 1]] <- r$log
      if (is.null(r$data)) {
        cat("  [skipped] ", f, " - ", r$log$reason, "\n", sep = "")
      } else {
        cat("  loaded ", f, " [", r$version, "] (", nrow(r$data), " rows)\n", sep = "")
        pieces[[r$version]][[length(pieces[[r$version]]) + 1]] <- r$data
      }
    }
  }

  merged <- lapply(versions.keep, function(v) {
    p <- pieces[[v]]
    if (length(p) == 0) return(data.frame())
    df <- do.call(rbind, p)
    if (duplicates.remove) {
      dup.mask <- duplicated(df)
      if (any(dup.mask)) {
        cat("\n", sum(dup.mask), " duplicate row(s) removed from ", v, " data.\n", sep = "")
        df <- df[!dup.mask, , drop = FALSE]
      }
    }
    rownames(df) <- NULL
    df
  })
  names(merged) <- versions.keep

  log.df <- if (length(log.rows) > 0) {
    do.call(rbind, log.rows)
  } else {
    cur.strip <- character(0)
    make.log.row(character(0), character(0), character(0), character(0),
                 character(0), character(0), character(0), character(0),
                 integer(0), integer(0), integer(0))[0, ]
  }

  list(data = merged, log = log.df)
}

#' Save one workbook per aru.name / aru.label of aru.list (internal)
#'
#' Used by \code{batz.merge_sm.logfiles()}, \code{batz.merge_sm4.logfiles()}
#' and \code{batz.merge_sm5.logfiles()} when \code{aru.list} is given. One
#' workbook per unique \code{$aru.name} + \code{$aru.label} of
#' \code{aru.list} (case and outer spaces ignored), named
#' \verb{ARU.name<aru.name>_site<aru.label>_<first date>to<last date>_<YYYYMMDDHHMMSS>.xlsx}
#' (dates \code{YYYYMMDD}; characters Windows does not allow in a file name
#' (\verb{\ / : * ? " < > |}) removed). Tabs: \code{data} (the merged rows of
#' that ARU whose \code{$date} falls in any \code{$date.start} -
#' \code{$date.end} of the combination's rows, both days included, a blank
#' date open; \code{$aru.label} added after \code{$aru.name}), \code{log}
#' (everything the function printed, then the log rows of the ARU's files),
#' \code{function.inputs} and \code{aru.list}. An \code{$aru.name} cell
#' listing several ARUs separated by \code{";"} gives one workbook holding
#' the rows of all of them. A row can go into more than one workbook (e.g.
#' its own label and \code{"All ARUs"}). A combination with no rows, rows of
#' \code{aru.list} with a blank \code{$aru.name} / \code{$aru.label}, and
#' data rows in no combination are reported in NOTEs.
#' @param data.list Named list of the merged data frames (one per version).
#' @param log The function's log (one row per file examined).
#' @param al \code{aru.list} as read by \code{vetted.read.arulist()}.
#' @param sv \code{util_saver()} of the calling function.
#' @param dir.save Folder the workbooks are saved in.
#' @param FN Name of the calling function.
#' @return Invisibly, a data frame: \code{$aru.name}, \code{$aru.label},
#'   \code{$date.start}, \code{$date.end}, \code{$records}, \code{$file}
#'   (\code{NA} when not saved).
#' @keywords internal
#' @noRd
sm.logfile.save.arulist <- function(data.list, log, al, sv, dir.save, FN) {
  key   <- function(x) tolower(trimws(as.character(x)))
  blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  none  <- data.frame(aru.name = character(0), aru.label = character(0), date.start = character(0),
                      date.end = character(0), records = integer(0), file = character(0), stringsAsFactors = FALSE)

  ## aru.list rows: blank $aru.name / $aru.label not used
  nb <- blank(al$aru.name) | blank(al$aru.label)
  if (any(nb)) cat(sprintf("NOTE: %s - %d aru.list row(s) with a blank $aru.name or $aru.label - not used for the ARU files.\n", FN, sum(nb)))
  al <- al[!nb, , drop = FALSE]
  if (!nrow(al)) { cat(sprintf("NOTE: %s - aru.list has no row with both $aru.name and $aru.label - no ARU files saved.\n", FN)); return(invisible(none)) }

  d0 <- if ("date.start" %in% names(al)) sitevisit.to.date(al$date.start) else as.Date(rep(NA, nrow(al)))
  d1 <- if ("date.end" %in% names(al)) sitevisit.to.date(al$date.end) else as.Date(rep(NA, nrow(al)))
  bad <- rep(FALSE, nrow(al))
  if ("date.start" %in% names(al)) bad <- bad | (!blank(al$date.start) & is.na(d0))
  if ("date.end" %in% names(al)) bad <- bad | (!blank(al$date.end) & is.na(d1))
  if (any(bad)) stop(FN, ": aru.list $date.start / $date.end not read as dates (m/d/yyyy, yyyy-mm-dd, yyyymmdd or an Excel date number): ",
                     paste(sprintf("%s (%s to %s)", al$aru.name[bad], al$date.start[bad], al$date.end[bad]), collapse = "; "), call. = FALSE)

  ## each row's ARUs ("a; b" = several) and its combination
  parts <- lapply(as.character(al$aru.name), function(x) { p <- trimws(strsplit(x, ";", fixed = TRUE)[[1]]); p[nzchar(p)] })
  name.txt <- vapply(parts, paste, character(1), collapse = ";")
  lab.txt  <- trimws(as.character(al$aru.label))
  combo    <- paste(key(name.txt), key(lab.txt), sep = "\r")

  ## the merged rows, all versions together (columns of every version kept)
  dl <- data.list[vapply(data.list, function(d) is.data.frame(d) && nrow(d) > 0, logical(1))]
  all.cols <- unique(unlist(lapply(dl, names)))
  rows <- if (length(dl)) do.call(rbind, lapply(dl, function(d) { for (h in setdiff(all.cols, names(d))) d[[h]] <- NA; d[all.cols] })) else NULL
  if (!is.null(rows)) rownames(rows) <- NULL
  night <- if (is.null(rows)) as.Date(character(0)) else sitevisit.to.date(rows$date)
  rk    <- if (is.null(rows)) character(0) else key(rows$aru.name)
  used  <- rep(FALSE, length(rk))

  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  clean <- function(x) gsub('[\\\\/:*?"<>|]+', "", x)
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  out <- none
  for (cb in unique(combo)) {
    r <- which(combo == cb)
    aru <- unique(key(unlist(parts[r])))
    nm <- name.txt[r[1]]; lb <- lab.txt[r[1]]
    hit <- rep(FALSE, length(rk))
    for (j in r) hit <- hit | (rk %in% aru & !is.na(night) & (is.na(d0[j]) | night >= d0[j]) & (is.na(d1[j]) | night <= d1[j]))
    if (!any(hit)) {
      other <- if (is.data.frame(log) && nrow(log)) unique(log$version[key(log$aru.name) %in% aru & !log$version %in% names(data.list)]) else character(0)
      cat(sprintf("NOTE: %s - ARU.name %s / site %s: no data in its aru.list dates%s - no file saved.\n", FN, nm, lb,
                  if (length(other)) paste0(" (its summary files are ", paste(other, collapse = " / "), ", not loaded by ", FN, ")") else ""))
      out <- rbind(out, data.frame(aru.name = nm, aru.label = lb, date.start = NA_character_, date.end = NA_character_,
                                   records = 0L, file = NA_character_, stringsAsFactors = FALSE))
      next
    }
    used <- used | hit
    d <- rows[hit, , drop = FALSE]
    p <- match("aru.name", names(d))
    d <- cbind(d[seq_len(p)], aru.label = lb, d[-seq_len(p)], stringsAsFactors = FALSE)
    rownames(d) <- NULL
    dmin <- format(min(night[hit]), "%Y%m%d"); dmax <- format(max(night[hit]), "%Y%m%d")
    lg <- if (is.data.frame(log) && nrow(log)) log[key(log$aru.name) %in% aru, , drop = FALSE] else NULL
    file <- file.path(dir.save, clean(paste0("ARU.name", nm, "_site", lb, "_", dmin, "to", dmax, "_", stamp, ".xlsx")))
    tabs <- sv$std(list(data = d, log = lg))
    tabs <- tabs[c("data", "log", setdiff(names(tabs), c("data", "log")))]        # tab 1 data, tab 2 log
    saved <- sv$out(tabs, file, function(.f) util_save_xlsx(tabs, .f))
    out <- rbind(out, data.frame(aru.name = nm, aru.label = lb, date.start = format(min(night[hit])), date.end = format(max(night[hit])),
                                 records = nrow(d), file = if (is.na(saved)) NA_character_ else basename(file), stringsAsFactors = FALSE))
  }

  ## data rows in no aru.list combination
  if (any(!used)) {
    tab <- table(rows$aru.name[!used])
    cat(sprintf("NOTE: %s - %d data row(s) in no aru.list $aru.name / $date.start - $date.end - not in any ARU file (%s).\n", FN,
                sum(!used), paste(sprintf("%s: %d", names(tab), as.integer(tab)), collapse = ", ")))
  }
  cat(sprintf("%s: ARU files (one per aru.list $aru.name / $aru.label):\n", FN))
  print(out, row.names = FALSE)
  invisible(out)
}

#' Nights each ARU ran, from its Song Meter log (internal)
#'
#' @param sm.logs \code{NULL}, the output of batz.merge_sm.logfiles() (list or
#'   one of its data frames), or a folder of \verb{*_Summary*.txt} files.
#' @return \code{NULL}, or a data frame: \code{$aru} (lower case),
#'   \code{$night} (monitoring night, noon to noon). One row per ARU and night.
#' @keywords internal
#' @noRd
util_sm.log_nights <- function(sm.logs, FN = "batz") {
  if (is.null(sm.logs)) return(NULL)
  if (is.character(sm.logs) && length(sm.logs) == 1) {
    if (!dir.exists(sm.logs)) stop(FN, ": sm.logs folder not found: ", sm.logs, call. = FALSE)
    d <- sm.logs
    utils::capture.output(sm.logs <- batz.merge_sm.logfiles(dir.load = d, dir.sub = TRUE,
      load.pattern = c("*_A_Summary*.txt", "*_B_Summary*.txt"), save.auto = FALSE))
  }
  tabs <- list()
  walk <- function(x) if (is.data.frame(x)) {
    k <- gsub("[^a-z0-9]", "", tolower(names(x)))
    if (all(c("aruname", "date") %in% k)) tabs[[length(tabs) + 1]] <<- data.frame(aru = tolower(trimws(as.character(x[[match("aruname", k)]]))),
      date = as.character(x[[match("date", k)]]), time = if ("time" %in% k) as.character(x[[match("time", k)]]) else NA_character_, stringsAsFactors = FALSE)
  } else if (is.list(x)) for (e in x) walk(e)
  walk(sm.logs)
  if (!length(tabs)) stop(FN, ": sm.logs has no table with $aru.name and $date - give the output of batz.merge_sm.logfiles() or a folder of *_Summary.txt files.", call. = FALSE)
  x <- unique(do.call(rbind, tabs))
  ud <- unique(x$date); dt <- plotutil_parse_date(ud)[match(x$date, ud)]
  hr <- suppressWarnings(as.numeric(sub(":.*$", "", x$time)))
  out <- unique(data.frame(aru = x$aru, night = dt - ifelse(!is.na(hr) & hr < 12, 1, 0), stringsAsFactors = FALSE))
  out <- out[!is.na(out$night) & nzchar(out$aru), , drop = FALSE]
  rownames(out) <- NULL
  if (!nrow(out)) { cat(sprintf("NOTE: %s - sm.logs has no readable nights - not used.\n", FN)); return(NULL) }
  cat(sprintf("NOTE: %s - sm.logs: %d night(s) of %d ARU(s).\n", FN, nrow(out), length(unique(out$aru))))
  out
}
