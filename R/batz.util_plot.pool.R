## Shared by every batz.plot.* function with a fig.list: $plot.set, $plot.group and $plot.pool
## (2026-12-26, per Josh: the same headings used the same way in all of them)

PLOT.POOL <- c("separate", "stacked", "sum", "mean", "dodge")

## which $plot.pool values each plot type can draw, and why the others can't
PLOT.POOL.TYPES <- list(
  bar_activity.site         = PLOT.POOL,
  barline_meancalls.weather = PLOT.POOL,
  bar_activity.community    = c("separate", "sum", "mean", "dodge"),
  heatmap_activity.species  = c("separate", "sum", "mean", "dodge"),
  heatmap_activity.site     = c("separate", "sum", "mean", "dodge"),
  heatmap_aru.time          = c("separate", "dodge"),
  barfloat_detect.1st.last  = c("separate", "dodge"))

#' $plot.pool of one fig.list row (internal)
#'
#' Blank = "dodge". The old \code{$pool} values TRUE / FALSE are read as "sum"
#' / "dodge". A value the plot type cannot draw, or that is not one of the
#' five, prints an ERROR naming the row and returns \code{NA} (row skipped).
#' @noRd
plotutil_pool_mode <- function(job, plot.type, job.label) {
  v <- tolower(gsub('"', "", plotutil_job_text(job, "plot.pool"), fixed = TRUE))
  if (!nzchar(v)) return("dodge")
  if (v %in% c("true", "false")) {
    new <- if (v == "true") "sum" else "dodge"
    cat(sprintf("WARNING: '%s' - $plot.pool = %s is the old $pool value - read as \"%s\".\n", job.label, toupper(v), new))
    v <- new
  }
  v <- switch(v, stack = "stacked", summed = "sum", average = "mean", dodged = "dodge", v)
  ok <- PLOT.POOL.TYPES[[plot.type]]
  lst <- function(x) if (length(x) == 1) sprintf('"%s"', x) else paste0(paste(sprintf('"%s"', x[-length(x)]), collapse = ", "), " or \"", x[length(x)], "\"")
  if (v %in% ok) return(v)
  if (!v %in% PLOT.POOL) {
    cat(sprintf("ERROR: fig.list row '%s': $plot.pool = \"%s\" is not an option. Use %s. This row was not plotted.\n", job.label, v, lst(ok)))
    return(NA_character_)
  }
  why <- if (v == "stacked") {
    if (plot.type == "bar_activity.community") "Its passes are on a log axis, where the heights of a stack can't be added up." else
      "Stacking needs bars that can be added on top of each other."
  } else "It shows times, which can't be added or averaged."
  cat(sprintf("ERROR: fig.list row '%s': $plot.pool = \"%s\" can't be used with %s. %s Use %s instead. This row was not plotted.\n",
              job.label, v, plot.type, why, lst(ok)))
  NA_character_
}

#' The names in $plot.set (internal)
#'
#' Names are separated by ";" (double quotes ignored). A text without ";" that
#' is a name in \code{known} is one name. Old lists separated by "," or spaces
#' are still read when at least one part is a known name (WARNING). Blank =
#' \code{character(0)} (all).
#' @noRd
plotutil_set_names <- function(x, known = character(0), job.label = "") {
  x <- trimws(gsub('"', " ", as.character(x)[1], fixed = TRUE))
  if (is.na(x) || !nzchar(x) || toupper(x) == "NA") return(character(0))
  sp <- function(p) { v <- trimws(strsplit(x, p)[[1]]); unique(v[nzchar(v)]) }
  if (grepl(";", x, fixed = TRUE)) return(sp(";"))
  k <- function(v) tolower(trimws(as.character(v)))
  if (k(x) %in% k(known) || !grepl("[, ]", x)) return(x)
  for (p in c(",", "[, ]+")) {
    v <- sp(p)
    if (length(v) > 1 && any(k(v) %in% k(known))) {
      cat(sprintf("WARNING: '%s' - $plot.set '%s' has no \";\" - read as %d names. Separate names with \";\".\n", job.label, x, length(v)))
      return(v)
    }
  }
  x
}

#' NOTE naming the $plot.set names that are not in the data (internal)
#' @noRd
plotutil_set_missing <- function(sets, known, job.label) {
  k <- function(v) tolower(trimws(as.character(v)))
  miss <- sets[!k(sets) %in% k(known)]
  if (length(miss)) cat(sprintf("NOTE: '%s' - $plot.set name(s) not found in data: %s.\n", job.label, paste(miss, collapse = ", ")))
  invisible(miss)
}

#' The column of data holding the $plot.set names (internal)
#'
#' \code{$plot.group}, else the first of \code{default} that data has.
#' @return column name, or \code{NA} (NOTE) when \code{$plot.group} is not a column.
#' @noRd
plotutil_group_col <- function(job, data, default, job.label) {
  g <- plotutil_job_text(job, "plot.group")
  std <- standardize.headers(names(data))
  if (!nzchar(g)) { i <- match(standardize.headers(default), std); i <- i[!is.na(i)]; return(if (length(i)) names(data)[i[1]] else NA_character_) }
  i <- match(standardize.headers(g), std)
  if (is.na(i)) {
    cat(sprintf("NOTE: fig.list row for '%s' has $plot.group = '%s', which is not a column of `data` - skipped.\n", job.label, g))
    return(NA_character_)
  }
  names(data)[i]
}

#' fig.list rows with $plot.pool checked and "separate" split up (internal)
#'
#' Adds \code{$.pool} (the checked value) and \code{$.pool.name} (the one name
#' of a "separate" plot, else ""). A row that cannot be drawn is dropped (its
#' ERROR is printed). \code{names.of(job, job.label)} gives the names of a row.
#' @noRd
plotutil_pool_rows <- function(jobs, plot.type, names.of) {
  if (!nrow(jobs)) return(jobs)
  out <- lapply(seq_len(nrow(jobs)), function(i) {
    job <- jobs[i, , drop = FALSE]
    job$.pool <- "dodge"; job$.pool.name <- ""
    if (!plotutil_plot_type_is(job$plot.type, plot.type)) return(job)      # another plot type: skipped later, with its NOTE
    lab <- plotutil_job_text(job, "plot.name"); if (!nzchar(lab)) lab <- sprintf("row %d", i)
    m <- plotutil_pool_mode(job, plot.type, lab)
    if (is.na(m)) return(NULL)
    job$.pool <- m
    if (m != "separate") return(job)
    nm <- unique(names.of(job, lab)); nm <- nm[!is.na(nm) & nzchar(nm)]
    if (!length(nm)) return(job)
    r <- job[rep(1L, length(nm)), , drop = FALSE]
    r$plot.set <- paste0(nm, ";")                                          # ";": one name, spaces and all
    r$.pool.name <- nm
    r
  })
  out <- do.call(rbind, out)
  if (is.null(out)) jobs[0, , drop = FALSE] else { rownames(out) <- NULL; out }
}

#' Does $plot.type name this plot? (internal; no NOTE)
#' @noRd
plotutil_plot_type_is <- function(v, plot.type) {
  r <- FALSE
  utils::capture.output(r <- isTRUE(plotutil_plot_type_ok(v, paste0("batz.plot.", plot.type))))
  r
}

#' Title of a plot: $plot.name, plus the name for a "separate" plot (internal)
#' @noRd
plotutil_pool_title <- function(label, job) {
  n <- if (".pool.name" %in% names(job)) job$.pool.name[1] else ""
  if (is.na(n) || !nzchar(n)) label else paste0(label, ": ", n)
}

#' Bar places for $plot.pool = "dodge" (internal)
#'
#' Every name keeps its own place in a night's group of bars, blank when it has
#' no bar that night. Names that were never out at the same time share a place,
#' so detectors moved from site to site keep full-width bars. "Out" = the
#' name's \code{$date.start} - \code{$date.end} rows of aru.list, else its
#' first to last night in the plot.
#' @param nm,date name and night of every bar; \code{lev} the names in order;
#'   \code{aru.list} from plotutil_aru_labels().
#' @return list: \code{$k} places, \code{$slot} the place of every bar.
#' @noRd
plotutil_dodge_slots <- function(nm, date, lev, aru.list = NULL) {
  key <- function(v) tolower(trimws(as.character(v)))
  d <- as.numeric(date); w <- NULL
  for (i in seq_along(lev)) {
    dn <- d[key(nm) == key(lev[i])]
    if (!length(dn)) next
    r <- if (!is.null(aru.list)) aru.list[(key(aru.list$aru.name) == key(lev[i]) | key(aru.list$aru.label) == key(lev[i])) &
                                            !is.na(aru.list$d0) & !is.na(aru.list$d1), , drop = FALSE] else NULL
    win <- data.frame(lo = numeric(0), hi = numeric(0))
    if (!is.null(r) && nrow(r)) {
      lo <- as.numeric(r$d0); hi <- as.numeric(r$d1)
      ## $date.end is the morning the ARU came in: the last night is the one before, unless it has a bar
      hi <- vapply(seq_along(lo), function(j) max(hi[j] - 1, lo[j], dn[dn >= lo[j] & dn <= hi[j]]), 0)
      win <- data.frame(lo = lo, hi = hi)
      win <- win[win$hi >= min(d) & win$lo <= max(d), , drop = FALSE]
    }
    left <- dn[!vapply(dn, function(x) any(win$lo <= x & win$hi >= x), TRUE)]
    if (length(left)) win <- rbind(win, data.frame(lo = min(left), hi = max(left)))
    w <- rbind(w, data.frame(i = i, win))
  }
  if (is.null(w)) return(list(k = 1L, slot = rep(1L, length(nm))))
  ## the same names always in the same order: nights with every name out set the places
  w <- w[order(w$lo, w$i), , drop = FALSE]
  ev <- sort(unique(w$lo))
  k <- max(vapply(ev, function(x) length(unique(w$i[w$lo <= x & w$hi >= x])), 0L))
  slot <- integer(nrow(w))
  for (x in ev) {                                                  # windows starting on x take the free places, in name order
    new <- which(w$lo == x); busy <- slot[w$lo < x & w$hi >= x]
    free <- setdiff(seq_len(k + nrow(w)), busy)
    new <- new[order(w$i[new])]; slot[new] <- free[seq_along(new)]
  }
  k <- max(slot)
  li <- match(key(nm), key(lev))
  s <- vapply(seq_along(nm), function(j) { h <- which(w$i == li[j] & w$lo <= d[j] & w$hi >= d[j]); if (length(h)) slot[h[1]] else 1L }, 1L)
  list(k = as.integer(k), slot = s)
}

#' Names in $plot.set order, then the others sorted (internal)
#' @noRd
plotutil_set_order <- function(values, sets = character(0)) {
  k <- function(v) tolower(trimws(as.character(v)))
  u <- unique(as.character(values)); u <- u[!is.na(u)]
  a <- match(k(sets), k(u)); a <- u[a[!is.na(a)]]
  unique(c(a, sort(setdiff(u, a))))
}

#' The monitoring-night count column of data (internal)
#' @noRd
plotutil_nights_col <- function(data) {
  k <- gsub("[^a-z0-9]", "", tolower(names(data)))
  i <- match(c("arumonitoringnightscount", "arumonitoringnightcount", "monitoringnightscount", "monitoringnightcount",
               "mointoringnightcount", "mointoringnightscount", "monitoringnights"), k)
  i <- i[!is.na(i)]
  if (length(i)) names(data)[i[1]] else NA_character_
}

#' Monitoring nights behind every date of a plot, for $plot.pool = "mean" (internal)
#'
#' One monitoring night = one ARU on one night. From data's own count
#' (\code{$aru.monitoringnights_count}, \code{$monitoring.night_count}, ...)
#' when it has one, else the ARUs with a row that date. \code{log.nights}
#' (util_sm.log_nights()) adds the nights an ARU ran without a row in data;
#' only when data is by single nights.
#' @param rows every row of the plot's names (all species), with
#'   \code{$date.parsed}; \code{group.col} the name column.
#' @return named numeric: nights by date ("YYYY-MM-DD").
#' @noRd
plotutil_monitor_nights <- function(rows, group.col, log.nights = NULL, job.label = "", quiet = FALSE) {
  rows <- rows[!is.na(rows$date.parsed), , drop = FALSE]
  if (!nrow(rows)) return(numeric(0))
  lk <- function(v) tolower(trimws(as.character(v)))
  unit <- lk(rows[[group.col]])
  if ("aru.name" %in% names(rows)) unit <- paste(unit, lk(rows$aru.name))
  dt <- format(rows$date.parsed, "%Y-%m-%d")
  arus <- function(r) if ("aru.name" %in% names(r)) lk(r$aru.name) else lk(r[[group.col]])
  a <- strsplit(arus(rows), ";", fixed = TRUE)
  pairs <- unique(data.frame(date = rep(dt, lengths(a)), aru = trimws(unlist(a, use.names = FALSE)), stringsAsFactors = FALSE))
  nc <- plotutil_nights_col(rows)
  if (!is.na(nc)) {
    v <- suppressWarnings(as.numeric(as.character(rows[[nc]])))
    u <- tapply(v, paste(dt, unit, sep = "\r"), function(z) if (all(is.na(z))) 1 else max(z, na.rm = TRUE))
    n <- tapply(as.numeric(u), sub("\r.*$", "", names(u)), sum)
  } else {
    n <- table(pairs$date)
    if (!quiet && is.null(log.nights))
      cat(sprintf("NOTE: '%s' - data has no $aru.monitoringnights_count and no sm.logs: a monitoring night is an ARU with a record that night, so nights without any record are not counted.\n", job.label))
  }
  n <- stats::setNames(as.numeric(n), names(n))
  if (!is.null(log.nights) && nrow(log.nights)) {
    ud <- sort(unique(rows$date.parsed)); step <- if (length(ud) > 1) min(diff(as.numeric(ud))) else 1
    cv <- if (!is.na(nc)) suppressWarnings(as.numeric(as.character(rows[[nc]]))) else 1
    if (step > 1 || (!is.na(nc) && any(cv > lengths(a), na.rm = TRUE))) {
      if (!quiet) cat(sprintf("NOTE: '%s' - data is not by single nights: sm.logs not used for the mean - give sm.logs to batz.generate.pltfr_bat.calls().\n", job.label))
    } else {
      lg <- log.nights[log.nights$aru %in% pairs$aru, , drop = FALSE]
      ld <- format(lg$night, "%Y-%m-%d")
      add <- table(ld[!paste(ld, lg$aru) %in% paste(pairs$date, pairs$aru)])
      for (h in names(add)) n[h] <- (if (h %in% names(n) && !is.na(n[h])) n[h] else 0) + add[[h]]
    }
  }
  n
}

#' Sum or mean of one value by date and other keys (internal)
#' @noRd
plotutil_pool_sum <- function(value, date, nights = NULL) {
  if (is.null(nights)) return(value)
  n <- unname(nights[format(date, "%Y-%m-%d")])
  n[is.na(n) | n <= 0] <- 1
  value / n
}

#' Nights with a break: none of the plot's ARUs has a log record (internal)
#' @return data frame \code{$start}, \code{$end}, or NULL.
#' @noRd
plotutil_log_breaks <- function(log.nights, arus, date.start, date.end) {
  if (is.null(log.nights) || !nrow(log.nights)) return(NULL)
  k <- unique(trimws(unlist(strsplit(tolower(as.character(arus)), ";", fixed = TRUE))))
  on <- unique(log.nights$night[log.nights$aru %in% k])
  if (!length(on)) return(NULL)
  days <- seq(date.start, date.end, by = "day")
  off <- !as.numeric(days) %in% as.numeric(on)
  if (!any(off)) return(NULL)
  r <- rle(off); e <- cumsum(r$lengths); s <- e - r$lengths + 1
  data.frame(start = days[s[r$values]], end = days[e[r$values]])
}

#' Dates of $date.start / $date.end (internal)
#'
#' Both blank, or one blank: the first / last night of \code{data.dates}. ";"
#' lists: one window per pair; \code{$days} holds the nights in them.
#' @noRd
plotutil_date_window <- function(d0, d1, data.dates, job.label) {
  sp <- function(v) { x <- trimws(gsub('"', "", unlist(strsplit(as.character(v), "[;,]")))); x[!is.na(x) & nzchar(x) & toupper(x) != "NA"] }
  a <- sp(d0); b <- sp(d1); ds <- plotutil_parse_date(a); de <- plotutil_parse_date(b)
  if (anyNA(ds) || anyNA(de)) stop(sprintf("fig.list row '%s': $date.start / $date.end '%s' is not a date.", job.label,
                                           paste(c(a[is.na(ds)], b[is.na(de)]), collapse = "; ")), call. = FALSE)
  rg <- suppressWarnings(range(data.dates, na.rm = TRUE))
  if (length(ds) > 1 && !length(de)) de <- ds
  if (length(de) > 1 && !length(ds)) ds <- de
  if (!length(ds)) ds <- rg[1]
  if (!length(de)) de <- rg[2]
  if (length(ds) == 1 && length(de) == 1) return(list(start = ds, end = de, days = NULL))
  if (length(ds) != length(de))
    stop(sprintf("fig.list row '%s': $date.start has %d date(s) and $date.end has %d - give one date each, or the same number (one window per pair).",
                 job.label, length(ds), length(de)), call. = FALSE)
  if (any(de < ds)) stop(sprintf("fig.list row '%s': a $date.start / $date.end pair ends before it starts.", job.label), call. = FALSE)
  days <- sort(unique(do.call(c, lapply(seq_along(ds), function(i) seq(ds[i], de[i], by = "day")))))
  cat(sprintf("NOTE: '%s' - %d date window(s) in $date.start/$date.end: only these %d day(s) are plotted.\n", job.label, length(ds), length(days)))
  list(start = min(days), end = max(days), days = days)
}

#' Label dates from $xaxe.interval (internal)
#'
#' A number = that many labels, evenly spaced; "N day" / "N week" = one label
#' every N days / weeks; anything else = 2 labels (NOTE).
#' @noRd
plotutil_xaxe_breaks <- function(v, date.start, date.end, job.label) {
  v <- trimws(as.character(v)[1])
  m <- regmatches(v, regexec("^([0-9]+)\\s*(day|week)s?$", tolower(v)))[[1]]
  if (length(m) == 3 && as.numeric(m[2]) >= 1) return(seq(date.start, date.end, by = as.numeric(m[2]) * if (m[3] == "week") 7 else 1))
  n <- suppressWarnings(as.numeric(v))
  if (is.na(n) || n < 1) {
    cat(sprintf("NOTE: '%s' - $xaxe.interval = '%s' is not a number of labels or \"<N> day\" / \"<N> week\" - 2 labels (first and last date).\n", job.label, v))
    n <- 2
  }
  seq(date.start, date.end, length.out = round(n))
}

#' Old fig.list headings: $pool -> $plot.pool, $group.labels -> $facet.label (internal)
#' @noRd
plotutil_figlist_renamed <- function(fig.list) {
  std <- standardize.headers(names(fig.list))
  is.b <- function(x) { x <- trimws(as.character(x)); is.na(x) | !nzchar(x) | toupper(x) == "NA" | grepl("^optional(_|$)", x, ignore.case = TRUE) }
  for (r in list(c("pool", "plot.pool"), c("group.labels", "facet.label"))) {
    i <- which(std == standardize.headers(r[1])); if (!length(i)) next
    old <- as.character(fig.list[[i[1]]]); j <- which(std == standardize.headers(r[2]))
    if (any(!is.b(old))) cat(sprintf("WARNING: fig.list has the old header $%s - used as $%s.\n", r[1], r[2]))
    if (length(j)) {
      new <- as.character(fig.list[[j[1]]]); fill <- is.b(new) & !is.b(old); new[fill] <- old[fill]
      fig.list[[j[1]]] <- new; fig.list <- fig.list[-i[1]]
    } else names(fig.list)[i[1]] <- r[2]
    std <- standardize.headers(names(fig.list))
  }
  fig.list
}
