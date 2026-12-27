## Updating an ARU list with new deployments (internal helpers of batz.prep_survey123.aru.list()).

#' Headers of an ARU list, in order (internal)
#' @keywords internal
#' @noRd
arulist.headers <- function() c("aru.name", "aru.label", "aru.site", "longitude", "latitude", "date.start", "date.end", "aru.schedule",
                                "time.zone", "sunregion", "sunregion.longitude", "sunregion.latitude", "sunregion_date.start", "sunregion_date.end")

arulist.key <- function(x) { x <- tolower(gsub("\\s+", "", as.character(x))); x[is.na(x)] <- ""; x }
arulist.blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
arulist.mdy <- function(d) ifelse(is.na(d), "", sprintf("%d/%d/%s", as.integer(format(d, "%m")), as.integer(format(d, "%d")), format(d, "%Y")))

#' Deployments in the Survey123 forms (internal)
#'
#' \code{out}: the merged site-form tabs (\code{sitevisit.forms.merge()$out}).
#' One row per deployment of each project and \code{$aru.name}. A habitat
#' record starts a deployment, unless the ARU is still out from an earlier
#' one at the same place (no retrieval between them, within 50 m); the last retrieval before the next
#' deployment ends it. Returns \code{$project.name}, \code{$aru.name},
#' \code{$aru.site}, \code{$longitude}, \code{$latitude},
#' \code{$date.start}, \code{$date.end} (Dates), \code{$aru.schedule},
#' \code{$n.habitat}, \code{$n.retrieval}, \code{$note}.
#' @keywords internal
#' @noRd
arulist.from.forms <- function(out) {
  txt <- function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }
  num <- function(v) suppressWarnings(as.numeric(as.character(v)))
  get <- function(d, h) if (!is.null(d) && h %in% names(d)) d[[h]] else rep(NA, if (is.null(d)) 0 else nrow(d))
  key <- function(p, a) paste(arulist.key(p), arulist.key(a), sep = "|")
  h <- out$habitat; sv <- out$service; dh <- out$deployment.history
  ev <- function(d, kind) data.frame(kind = rep(kind, if (is.null(d)) 0 else nrow(d)), row = seq_len(if (is.null(d)) 0 else nrow(d)),
    k = key(get(d, "project.name"), get(d, "aru.name")), project.name = txt(get(d, "project.name")), aru.name = txt(get(d, "aru.name")),
    site = txt(get(d, "site")), date = sitevisit.to.date(get(d, if (kind == "habitat") "date.deployment" else "date")),
    lon = num(get(d, "longitude")), lat = num(get(d, "latitude")), reason = if (kind == "habitat") rep("", NROW(d)) else tolower(txt(get(d, "visit.reason"))),
    stringsAsFactors = FALSE)
  e <- rbind(ev(h, "habitat"), ev(sv, "service"))
  e <- e[!grepl("\\|$", e$k), , drop = FALSE]                                   # no aru.name
  e$retrieval <- e$kind == "service" & grepl("retriev", e$reason)
  hist.k <- if (is.null(dh) || !nrow(dh)) character(0) else key(dh$project.name, ifelse(nzchar(txt(dh$aru.name)), txt(dh$aru.name), txt(dh$site)))
  rows <- lapply(unique(e$k), function(k) {
    x <- e[e$k == k, , drop = FALSE]
    use <- x[(x$kind == "habitat" | x$retrieval) & !is.na(x$date), , drop = FALSE]
    dep <- list(); open <- FALSE
    shift <- function(n, i) {                                                  # metres from the open deployment's habitat record
      z <- use[use$kind == "habitat" & !is.na(use$lon) & !is.na(use$lat), , drop = FALSE]
      p <- z[as.numeric(z$date) == dep[[n]]$from, , drop = FALSE]; q <- z[as.numeric(z$date) == as.numeric(use$date[i[1]]), , drop = FALSE]
      if (!nrow(p) || !nrow(q)) NA_real_ else arulist.metres(p$lat[1], p$lon[1], q$lat[1], q$lon[1])
    }
    for (d in sort(unique(as.numeric(use$date)))) {
      i <- which(as.numeric(use$date) == d); put <- any(use$kind[i] == "habitat"); got <- any(use$retrieval[i]); n <- length(dep)
      new <- function(s, t) list(from = s, to = t)
      if (got && open) { dep[[n]]$to <- d; open <- FALSE; if (put) { dep[[n + 1]] <- new(d, NA); open <- TRUE } }   # swapped the same day
      else if (put && open && !is.na(m <- shift(n, i)) && m > arulist.move.metres()) {              # still out, but at another place: moved
        dep[[n]]$to <- d; dep[[n]]$note <- "no retrieval form: $date.end is the day it was deployed at another place"
        dep[[n + 1]] <- new(d, NA) }
      else if (put) { if (!open) { dep[[n + 1]] <- new(d, NA); open <- TRUE; if (got) { dep[[n + 1]]$to <- d; open <- FALSE } } }
      else if (got) { if (n) dep[[n]]$to <- d else dep[[1]] <- new(NA, d) }
    }
    if (!length(dep)) dep <- list(list(from = NA, to = NA))                     # forms without dates
    one <- length(dep) == 1
    do.call(rbind, lapply(dep, function(p) {
      inside <- function(d) { d <- as.numeric(d); one | (!is.na(d) & (is.na(p$from) | d >= p$from) & (is.na(p$to) | d <= p$to)) }
      own <- x[inside(x$date), , drop = FALSE]
      ## coordinates: this deployment's habitat record, else its latest service record, else any habitat record
      xy <- function(z) { z <- z[!is.na(z$lon) & !is.na(z$lat), , drop = FALSE]; if (nrow(z)) c(z$lon[1], z$lat[1]) else c(NA_real_, NA_real_) }
      s <- own[own$kind == "service", , drop = FALSE]
      at <- xy(own[own$kind == "habitat", , drop = FALSE])
      if (is.na(at[1])) at <- xy(s[order(s$date, decreasing = TRUE), , drop = FALSE])
      if (is.na(at[1])) at <- xy(x[x$kind == "habitat", , drop = FALSE])
      r <- which(hist.k == k); if (length(r)) r <- r[inside(sitevisit.to.date(dh$date[r]))]
      sc <- as.vector(rbind(txt(dh$aru.schedule[r]), txt(dh$aru.schedule_new[r]))); sc <- unique(sc[nzchar(sc)])
      st <- own$site[nzchar(own$site)]
      data.frame(project.name = x$project.name[1], aru.name = x$aru.name[1], aru.site = if (length(st)) st[1] else "",
                 longitude = round(at[1], 8), latitude = round(at[2], 8),
                 date.start = as.Date(p$from, origin = "1970-01-01"), date.end = as.Date(p$to, origin = "1970-01-01"),
                 aru.schedule = paste(sc, collapse = "; "), n.habitat = sum(own$kind == "habitat"), n.retrieval = sum(own$retrieval),
                 note = if (is.null(p$note)) "" else p$note, stringsAsFactors = FALSE)
    }))
  })
  if (!length(rows)) return(data.frame(project.name = character(0), aru.name = character(0), aru.site = character(0), longitude = numeric(0), latitude = numeric(0),
    date.start = as.Date(character(0)), date.end = as.Date(character(0)), aru.schedule = character(0), n.habitat = integer(0), n.retrieval = integer(0), note = character(0), stringsAsFactors = FALSE))
  d <- do.call(rbind, rows); rownames(d) <- NULL
  d
}

#' Deployments in the log files and vetting sheets (internal)
#'
#' \code{lg}, \code{vt}: records tables (\code{arulist.records()});
#' \code{net}: keys of the net ARUs. One row per deployment, the columns of
#' \code{arulist.deployments()} plus \code{$aru.name}, \code{$deployment} and
#' the recording schedule; \code{NULL} without records.
#' @keywords internal
#' @noRd
arulist.from.records <- function(lg, vt, net, time.zone) {
  nm <- c(lg$aru.name, vt$aru.name); nm <- nm[!duplicated(arulist.key(nm))]
  if (!length(nm)) return(NULL)
  nm <- nm[order(tolower(nm))]
  sch <- sitevisit.schedules()                                   # Batz_reference_db tab aru.scheduals
  dep <- do.call(rbind, lapply(nm, function(a) {
    k <- arulist.key(a)
    d <- arulist.deployments(lg[arulist.key(lg$aru.name) == k, , drop = FALSE], vt[arulist.key(vt$aru.name) == k, , drop = FALSE])
    recs <- attr(d, "log.records")
    s <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) {
      if (k %in% net) return(data.frame(aru.schedule = "net.monitoring", schedule.nights = "", schedule.from = "netting input"))
      arulist.schedule(recs[[i]], d$latitude[i], d$longitude[i], time.zone, sch)
    }))
    data.frame(aru.name = a, deployment = seq_len(nrow(d)), d, s, stringsAsFactors = FALSE)
  }))
  rownames(dep) <- NULL
  dep$longitude <- round(dep$longitude, 8); dep$latitude <- round(dep$latitude, 8)
  dep
}

#' Read an ARU list (internal)
#'
#' \code{x}: a data frame, a list holding one, or the path of a .csv / .xlsx
#' file (tab \code{data}). Returns it with every ARU-list header (missing
#' ones blank, other columns kept at the end), dates as m/d/Y text,
#' coordinates as numbers.
#' @keywords internal
#' @noRd
arulist.read <- function(x, FN) {
  from <- "aru.list"
  if (is.character(x) && length(x) == 1) {
    if (!file.exists(x)) stop(FN, ": aru.list file not found: ", x, call. = FALSE)
    from <- basename(x)
    if (grepl("\\.xlsx?$", x, ignore.case = TRUE)) {
      sh <- tryCatch(readxl::excel_sheets(x), error = function(e) stop(FN, ": ", from, " cannot be opened - close it if it is open in Excel, and re-run code.", call. = FALSE))
      one <- function(s) as.data.frame(readxl::read_excel(x, s, guess_max = 100000, .name_repair = "minimal"), check.names = FALSE, stringsAsFactors = FALSE)
      x <- if ("data" %in% sh) one("data") else stats::setNames(lapply(sh, one), sh)
    } else x <- util_headers.std(special.read.csv(x, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character"))
  }
  if (util_is.layered(x)) x <- util_df.layer(x, "aru.list", FN)
  x <- util_headers.std(x)   # headings with "." or "_"
  if (!is.data.frame(x)) stop(FN, ": aru.list must be a data frame, the path(s) of .csv / .xlsx files, NULL or FALSE.", call. = FALSE)
  H <- arulist.headers()
  x <- as.data.frame(x, check.names = FALSE, stringsAsFactors = FALSE)
  ca <- canonicalize.headers(x, c(H, "project.name")); x <- ca$df
  if ("aru.name" %in% ca$missing) stop(FN, ": ", from, " has no $aru.name.", call. = FALSE)
  x <- x[Reduce(`|`, lapply(x, function(v) !arulist.blank(v))), , drop = FALSE]     # empty rows left out
  num <- c("longitude", "latitude", "sunregion.longitude", "sunregion.latitude")
  for (h in H) {
    v <- if (h %in% names(x)) x[[h]] else rep(NA, nrow(x))
    if (h %in% num) v <- suppressWarnings(as.numeric(as.character(v)))
    else if (grepl("date", h)) {
      d <- sitevisit.to.date(v); bad <- is.na(d) & !arulist.blank(v)
      if (any(bad)) stop(FN, ": ", from, " $", h, " not read as dates (m/d/yyyy, yyyy-mm-dd, yyyymmdd or an Excel date number): ",
                         paste(sprintf("%s (%s)", x$aru.name[bad], v[bad]), collapse = "; "), call. = FALSE)
      v <- arulist.mdy(d)
    } else { v <- as.character(v); v[is.na(v)] <- "" }
    x[[h]] <- v
  }
  x <- x[, c(H, setdiff(names(x), H)), drop = FALSE]
  rownames(x) <- NULL
  x
}

#' The newest ARU list file of each project (internal)
#'
#' A file belongs to the project its name starts with. With one project and
#' no such file, the newest file sharing an \code{$aru.name} with
#' \code{names.found} is used. \verb{Multipleprojects_*} files are left out
#' (they do not say which project a row belongs to). Returns a named
#' character vector (names: projects; \code{NA}: none).
#' @keywords internal
#' @noRd
arulist.find <- function(projects, dirs, dir.sub, load.pattern, names.found, FN) {
  got <- stats::setNames(rep(NA_character_, length(projects)), projects)
  if (!length(load.pattern)) return(got)
  f <- util_files.list(dirs, pattern = paste(utils::glob2rx(load.pattern), collapse = "|"), dir.sub = dir.sub, FN = FN)
  f <- unique(f[!grepl("^~\\$", basename(f)) & grepl("\\.(xlsx?|csv)$", f, ignore.case = TRUE)])
  many <- grepl("^Multipleprojects_", basename(f), ignore.case = TRUE)
  if (any(many)) cat("NOTE: ", sum(many), " Multipleprojects ARU list file(s) not used - give one in aru.list, with a $project.name column.\n", sep = "")
  f <- f[!many]
  if (!length(f)) return(got)
  f <- f[order(util_file.stamp(f), file.mtime(f), decreasing = TRUE)]
  norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  lead <- norm(sub("(_[0-9]{8,14})?(\\.|_)?aru\\.?list.*$", "", basename(f), ignore.case = TRUE))
  for (i in seq_along(projects)) {
    p <- norm(projects[i])
    hit <- f[lead == p]                                             # KAWW_<date>.arulist.xlsx, KAWW.arulist.csv
    if (!length(hit)) hit <- f[startsWith(basename(f), paste0(gsub("\\s+", "-", projects[i]), "_"))]           # KAWW_<save.name>.arulist.xlsx
    if (!length(hit) && length(projects) == 1) {
      share <- vapply(f, function(g) { a <- tryCatch(arulist.read(g, FN)$aru.name, error = function(e) character(0)); any(arulist.key(a) %in% names.found) }, logical(1))
      if (any(share)) { hit <- f[share]; cat("NOTE: no ARU list file is named for ", projects[i], " - ", basename(hit[1]), " lists the same ARUs and is used.\n", sep = "") }
    }
    if (length(hit)) {
      got[i] <- hit[1]
      if (length(hit) > 1) cat("NOTE: ", length(hit), " ARU list files for ", projects[i], " - the newest is used: ", basename(hit[1]), "\n", sep = "")
    }
  }
  got
}

#' Which rows of an ARU list a deployment belongs to (internal)
#'
#' Rows of the same \code{$aru.name} whose dates share a day with
#' \code{from} to \code{to}; a blank date is open. Only touching on the day
#' one ends and the other starts is not the same deployment. Most shared
#' days first.
#' @keywords internal
#' @noRd
arulist.match <- function(al, aru.name, from, to) {
  i <- which(arulist.key(al$aru.name) == arulist.key(aru.name))
  if (!length(i)) return(integer(0))
  n0 <- function(d, v) { d <- as.numeric(d); d[is.na(d)] <- v; d }
  a0 <- n0(al$.d0[i], -Inf); a1 <- n0(al$.d1[i], Inf); b0 <- n0(from, -Inf); b1 <- n0(to, Inf)
  days <- pmin(a1, b1) - pmax(a0, b0)
  ok <- days > 0 | (days == 0 & (a0 == a1 | b0 == b1))             # a one-day deployment shares its one day
  i <- i[ok]; i[order(-days[ok])]
}

#' How far an ARU may be from its listed place and still be the same record, in metres (internal)
#' @keywords internal
#' @noRd
arulist.move.metres <- function() 50

#' Add deployments to an ARU list (internal)
#'
#' \code{al}: the list with \code{$.d0}, \code{$.d1} (Dates), \code{$.status},
#' \code{$.changes}, \code{$.differs}, \code{$.old}; \code{new}: deployments
#' (\code{$aru.name}, \code{$longitude}, \code{$latitude},
#' \code{$date.start}, \code{$date.end}, \code{$aru.schedule}, optional
#' \code{$aru.site}, \code{$note}). A deployment already in the list fills
#' blank cells. When it runs past the listed \code{$date.end}: within
#' \code{arulist.move.metres()} of the listed coordinates (or none to
#' compare) \code{$date.end} moves; farther away the days outside the listed
#' dates become a new row. Both are printed, so they are in the log tab.
#' \code{runs = TRUE} (recordings): a blank \code{$date.end} stays blank (the
#' last recording is not a retrieval), and a run carrying on where a row ends
#' continues it.
#' @keywords internal
#' @noRd
arulist.add <- function(al, new, source, time.zone, runs = FALSE) {
  near.m <- arulist.move.metres()
  note <- function(r, col, txt) { al[[col]][r] <<- paste(c(al[[col]][r][nzchar(al[[col]][r])], txt), collapse = "; ") }
  far.txt <- function(d) if (is.na(d)) "no coordinates to compare" else sprintf("%.0f m from the listed coordinates", d)
  dist <- function(r, n) arulist.metres(al$latitude[r], al$longitude[r], n$latitude, n$longitude)
  add.row <- function(n, from, to, status) {
    r <- nrow(al) + 1L
    al[r, ] <<- NA
    for (h in setdiff(arulist.headers(), c("longitude", "latitude", "sunregion.longitude", "sunregion.latitude"))) al[[h]][r] <<- ""
    al$aru.name[r] <<- n$aru.name; al$longitude[r] <<- n$longitude; al$latitude[r] <<- n$latitude
    al$aru.schedule[r] <<- n$aru.schedule; al$time.zone[r] <<- time.zone; al$.d0[r] <<- from; al$.d1[r] <<- to
    if (!is.null(n$aru.site)) al$aru.site[r] <<- n$aru.site
    al$.status[r] <<- paste(status, "from", source); al$.changes[r] <<- if (is.null(n$note)) "" else n$note; al$.differs[r] <<- ""; al$.old[r] <<- FALSE
    r
  }
  span <- function(a, b) sprintf("%s to %s", if (is.na(a)) "?" else arulist.mdy(a), if (is.na(b)) "?" else arulist.mdy(b))
  move.end <- function(r, to, d) {
    txt <- sprintf("$date.end moved %s -> %s, same place (%s), from %s", arulist.mdy(al$.d1[r]), arulist.mdy(to), far.txt(d), source)
    cat("DATE MOVED: ", al$aru.name[r], " (", span(al$.d0[r], al$.d1[r]), ") - ", txt, "\n", sep = "")
    al$.d1[r] <<- to; note(r, ".changes", txt)
  }
  moved.row <- function(n, from, to, d) {
    r <- add.row(n, from, to, "new record (moved)")
    txt <- sprintf("moved: %s, over %d m", far.txt(d), near.m)
    cat("NEW RECORD: ", n$aru.name, " (", span(from, to), ") - ", txt, ", from ", source, "\n", sep = ""); note(r, ".changes", txt)
  }
  for (j in seq_len(if (is.null(new)) 0 else nrow(new))) {
    n <- new[j, , drop = FALSE]; n0 <- n$date.start; n1 <- n$date.end
    hit <- arulist.match(al, n$aru.name, n0, n1)
    if (!length(hit)) {
      same <- which(arulist.key(al$aru.name) == arulist.key(n$aru.name))
      ds <- vapply(same, dist, numeric(1), n = n)
      ## recordings that carry on where a row ends (no night missing), at the same place: the same deployment
      if (runs && length(same) && !is.na(n0) && !is.na(n1)) {
        gap <- as.numeric(n0 - al$.d1[same]); on <- which(!is.na(gap) & gap >= 0 & gap <= 1 & !is.na(ds) & ds <= near.m & n1 > al$.d1[same])
        if (length(on)) { move.end(same[on[1]], n1, ds[on[1]]); next }
      }
      r <- add.row(n, n0, n1, "new")
      if (length(same)) {
        d <- if (all(is.na(ds))) NA_real_ else min(ds, na.rm = TRUE)
        txt <- if (is.na(d)) "new dates of a listed ARU, no coordinates to compare" else
          sprintf("new dates of a listed ARU, %s, %s", if (d <= near.m) "same place" else sprintf("moved over %d m", near.m), far.txt(d))
        cat("NEW RECORD: ", n$aru.name, " (", span(n0, n1), ") - ", txt, ", from ", source, "\n", sep = ""); note(r, ".changes", txt)
      }
      next
    }
    ds <- vapply(hit, dist, numeric(1), n = n)
    r <- if (any(!is.na(ds) & ds <= near.m)) hit[which(!is.na(ds) & ds <= near.m)[1]] else hit[1]
    d <- dist(r, n); far <- !is.na(d) && d > near.m
    lo <- min(al$.d0[hit]); hi <- max(al$.d1[hit])                    # a run listed as two rows is compared with both
    last <- hit[order(al$.d1[hit], decreasing = TRUE)][1]
    later <- !is.na(lo) && !is.na(n0) && n0 > lo                      # starts, ends inside the listed dates
    sooner <- !is.na(hi) && !is.na(n1) && n1 < hi
    after <- !is.na(hi) && !is.na(n1) && n1 > hi
    before <- !is.na(lo) && !is.na(n0) && n0 < lo
    ## moved: it was put at another place part way through the listed dates
    if (far && later && (is.na(hi) || after || is.na(n1))) {
      if (is.na(hi)) { al$.d1[last] <- n0; hi <- n0
        txt <- sprintf("blank $date.end filled with %s, the day it was at another place", arulist.mdy(n0))
        cat("DATE FILLED: ", al$aru.name[last], " (", span(al$.d0[last], n0), ") - ", txt, "\n", sep = ""); note(last, ".changes", txt) }
      moved.row(n, hi, n1, d); next
    }
    if (far && before && sooner) { moved.row(n, n0, lo, d); next }
    ## the same record: blank cells filled, $date.end moved
    fill <- function(h, v) if (arulist.blank(al[[h]][r]) && !arulist.blank(v)) { al[[h]][r] <<- v; note(r, ".changes", paste0("$", h, " filled from ", source)) }
    if (is.na(al$longitude[r]) || is.na(al$latitude[r])) if (!is.na(n$longitude) && !is.na(n$latitude)) {
      al$longitude[r] <- n$longitude; al$latitude[r] <- n$latitude; note(r, ".changes", paste("coordinates filled from", source)) }
    fill("aru.schedule", n$aru.schedule); fill("time.zone", time.zone); if (!is.null(n$aru.site)) fill("aru.site", n$aru.site)
    if (is.na(al$.d0[r]) && !is.na(n0)) { al$.d0[r] <- n0; note(r, ".changes", paste("$date.start filled from", source)) }
    if (is.na(al$.d1[r]) && !is.na(n1) && !runs) { al$.d1[r] <- n1; note(r, ".changes", paste("$date.end filled from", source)) }
    if (after) move.end(last, n1, if (far) NA_real_ else d)
    if (before) note(r, ".differs", sprintf("%s starts %s, before $date.start", source, arulist.mdy(n0)))
    if (far) note(r, ".differs", sprintf("%s is %.0f m from the listed coordinates over the same dates - check the coordinates", source, d))
  }
  al
}

#' Names, sites and sun regions of the rows added to an ARU list (internal)
#'
#' Only blank cells are filled. A new row of a listed ARU takes that ARU's
#' sun region, and its \code{$aru.label} and \code{$aru.site} when it is
#' within \code{arulist.move.metres()}; a new ARU takes
#' the list's sun region when the list has one for all (pooled), else its
#' own.
#' @keywords internal
#' @noRd
arulist.complete <- function(al, project, sunregion, nb, net) {
  k <- arulist.key(al$aru.name); one <- function(v) { v <- unique(v[!arulist.blank(v)]); if (length(v) == 1) v else NULL }
  R <- c("sunregion", "sunregion.longitude", "sunregion.latitude", "sunregion_date.start", "sunregion_date.end")
  had <- al$.old & !arulist.blank(al$sunregion)
  net <- union(net, k[al$aru.schedule %in% "net.monitoring"])
  ## new deployments of ARUs already listed
  for (i in which(!al$.old)) {
    m <- which(al$.old & k == k[i]); if (!length(m)) next
    listed <- m
    ## $aru.label and $aru.site go with the place: not taken from a place over 50 m away
    d <- arulist.metres(al$latitude[m], al$longitude[m], al$latitude[i], al$longitude[i])
    if (any(!is.na(d))) m <- m[!is.na(d) & d <= arulist.move.metres()]
    for (h in c("aru.label", "aru.site")) if (arulist.blank(al[[h]][i]) || h == "aru.site") { v <- one(al[[h]][m]); if (!is.null(v)) al[[h]][i] <- v }
    m <- listed[had[listed]]
    if (length(m)) for (h in R) al[[h]][i] <- al[[h]][m[1]]
  }
  al$aru.label <- ifelse(arulist.blank(al$aru.label), al$aru.name, al$aru.label)
  ## sites: ARU names at the same place at different times share one
  need <- arulist.blank(al$aru.site)
  if (any(need)) {
    d <- data.frame(aru.name = al$aru.name, date.start = al$.d0, date.end = al$.d1, latitude = al$latitude, longitude = al$longitude, stringsAsFactors = FALSE)
    s <- arulist.sites(d, net); shown <- character(0)
    for (i in which(need)) {
      mates <- which(s == s[i] & k != k[i] & !k %in% net)
      listed <- mates[!need[mates]]
      al$aru.site[i] <- if (length(listed)) al$aru.site[listed[1]] else s[i]
      if (length(mates)) shown <- c(shown, sprintf("%s = %s (with %s)", al$aru.name[i], al$aru.site[i], paste(unique(al$aru.name[mates]), collapse = ", ")))
    }
    if (length(shown)) cat("NOTE: ARU names at the same place at different times share an $aru.site (each keeps its own $aru.label) - check: ",
                           paste(unique(shown), collapse = "; "), "\n", sep = "")
  }
  ## sun regions
  need <- arulist.blank(al$sunregion)
  pooled <- any(had) && length(unique(al$sunregion[had])) == 1 && !(length(unique(k[had])) == 1 && arulist.key(al$sunregion[had][1]) == k[had][1])
  if (any(had) && !pooled) sunregion <- "discrete"
  if (pooled) for (i in which(need)) for (h in R) al[[h]][i] <- al[[h]][which(had)[1]]
  first <- vapply(k, function(a) { i <- which(k == a & !is.na(al$longitude) & !is.na(al$latitude)); if (length(i)) i[order(al$.d0[i])][1] else NA_integer_ }, integer(1), USE.NAMES = FALSE)
  reg <- data.frame(project.name = project, aru.name = al$aru.name, longitude = al$longitude, latitude = al$latitude, date.start = al$.d0, date.end = al$.d1, stringsAsFactors = FALSE)
  reg <- sitevisit.arulist.region(reg, sunregion, nb)
  if (sunregion == "discrete") { reg$sunregion.longitude <- al$longitude[first]; reg$sunregion.latitude <- al$latitude[first] }
  else { u <- unique(first[!is.na(first)])
    reg$sunregion.longitude <- if (length(u)) round(mean(al$longitude[u]), 8) else NA_real_; reg$sunregion.latitude <- if (length(u)) round(mean(al$latitude[u]), 8) else NA_real_ }
  if (!pooled) for (h in R[1:3]) { i <- need & arulist.blank(al[[h]]); al[[h]][i] <- reg[[h]][i] }
  for (h in R[4:5]) { i <- arulist.blank(al[[h]]); al[[h]][i] <- reg[[h]][i]; g <- which(i & al$.old & !arulist.blank(reg[[h]]))
    for (r in g) al$.changes[r] <- paste(c(al$.changes[r][nzchar(al$.changes[r])], paste0("blank $", h, " filled")), collapse = "; ") }
  al
}

#' Check table of an ARU list: forms, log files and vetting sheets of each deployment (internal)
#'
#' \code{forms}, \code{recs}: \code{arulist.from.forms()} /
#' \code{arulist.from.records()} rows of the project; \code{had}: named
#' logical, whether \code{forms}, \code{logs}, \code{vetted} files were read.
#' @keywords internal
#' @noRd
arulist.check <- function(al, forms, recs, had) {
  of <- function(src, i) {                                           # source rows of list row i
    if (is.null(src) || !nrow(src)) return(integer(0))
    s <- src; s$.d0 <- s$date.start; s$.d1 <- s$date.end
    arulist.match(s, al$aru.name[i], al$.d0[i], al$.d1[i])
  }
  yn <- function(read, n) if (!read) "not checked" else if (n > 0) "yes" else "MISSING"
  d <- do.call(rbind, lapply(seq_len(nrow(al)), function(i) {
    f <- if (had[["forms"]]) forms[of(forms, i), , drop = FALSE] else NULL
    r <- if (is.null(recs)) NULL else recs[of(recs, i), , drop = FALSE]
    data.frame(aru.name = al$aru.name[i], aru.label = al$aru.label[i], aru.site = al$aru.site[i], date.start = arulist.mdy(al$.d0[i]), date.end = arulist.mdy(al$.d1[i]),
               status = al$.status[i], changes = al$.changes[i], form.deployment = yn(had[["forms"]], sum(f$n.habitat)), form.retrieval = yn(had[["forms"]], sum(f$n.retrieval)),
               log.file = yn(had[["logs"]], sum(r$log.records)), vetting.sheet = yn(had[["vetted"]], sum(r$vetted.records)),
               record.start = if (NROW(r)) arulist.mdy(min(r$date.start)) else "", record.end = if (NROW(r)) arulist.mdy(max(r$date.end)) else "",
               nights.count = if (NROW(r)) sum(r$nights.count) else 0L, check = al$.differs[i], stringsAsFactors = FALSE)
  }))
  ## a recorded ARU without a form, at the place and dates of a form without recordings: a misspelled name?
  any.rec <- d$log.file == "yes" | d$vetting.sheet == "yes"
  add <- function(i, t) d$check[i] <<- paste(c(d$check[i][nzchar(d$check[i])], t), collapse = "; ")
  if (had[["forms"]]) for (i in which(any.rec & d$form.deployment == "MISSING" & d$form.retrieval == "MISSING")) {
    j <- which(!any.rec & (d$form.deployment == "yes" | d$form.retrieval == "yes") & arulist.metres(al$latitude, al$longitude, al$latitude[i], al$longitude[i]) <= 100 &
                 (is.na(al$.d0) | is.na(al$.d1[i]) | al$.d0 <= al$.d1[i]) & (is.na(al$.d1) | is.na(al$.d0[i]) | al$.d1 >= al$.d0[i]))
    if (length(j)) { add(i, paste0("same place and dates as ", al$aru.name[j[1]], ", which has a form but no recordings - the same ARU?"))
      add(j[1], paste0("same place and dates as ", al$aru.name[i], ", which has recordings but no form - the same ARU?")) }
  }
  d
}
