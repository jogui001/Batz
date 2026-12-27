## ARU deployments worked out from log files and vetting sheets (internal helpers of batz.prep_survey123.aru.list()).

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
#' \code{batz.prep_survey123.aru.list()}. Returns one row per
#' deployment in date order: \code{$date.start}, \code{$date.end},
#' \code{$longitude}, \code{$latitude}, \code{$nights.count},
#' \code{$data.source}, \code{$log.records}, \code{$vetted.records},
#' \code{$filepath}, \code{$xy.differ}; attribute \code{log.records}: the log
#' records of each row.
#' @keywords internal
#' @noRd
arulist.deployments <- function(lg, vt, gap.nights = 7, move.metres = arulist.move.metres()) {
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
#' \code{batz.prep_survey123.aru.list()}.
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
#' schedule", of \code{batz.prep_survey123.aru.list()}. Schedules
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
