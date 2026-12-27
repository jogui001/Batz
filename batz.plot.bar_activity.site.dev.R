# =============================================================================
# batz.plot.bar_activity.site.dev.R
# -----------------------------------------------------------------------------
# ROUND NINETEEN, per Josh's 2026-09-16 follow-up (see
# batz.plot.barfloat_detect.1st.last.dev.R's own header comment for the full
# text of the request - identical mechanism applied here):
#   - project.name no longer selects an aes.default override column - it
#     ONLY builds the saved file name now: "<project.name>_<ARU>_<timestamp>.png".
#     Default changed from "" to "new.project".
#   - New aes.style argument (default "overide.value") drives settings
#     resolution instead.
#   - $output.filename.pattern is DEPRECATED and no longer read at all.
#
# **JUDGMENT CALL / LIMITATION, flagged to Josh** (same as
# batz.plot.barfloat_detect.1st.last.dev.R): this dev script previously read
# Josh's own real device test-data files (plfr.bats.csv, processed.csv,
# fig.list.csv, pltop.bar_activity.site.csv). The device bridge is not available in
# this session, so this round's dev script builds its own SYNTHETIC
# stand-ins for all four inputs directly in R code below, using the exact
# column layouts documented for the real files. This fully exercises the
# settings-resolution/file-naming logic that actually changed this round;
# please re-run against your own real files when you have a chance.
#
# Follow-up, 2026-09-22, per Josh's request ("change all functions that have
# aru as an header to \"aru.name\"", found via the project's own reference
# workbook and cross-checked against this script's own R/ counterpart):
# SUNTIMES.REQUIRED's "aru" entry is now "aru.name", matching
# batz.generate_suntimes.arulist()'s own renamed output column; the
# synthetic suntimes.synth stand-in below is updated to match. No function-
# body reference needed changing - suntimes is accepted and header-checked
# here but not otherwise used, exactly as in the shipped .R file.
#
# Follow-up, 2026-09-23, per Josh: two changes mirrored here from the shipped
# .R file (see its own @details "Follow-up, 2026-09-23" for the full
# history/design-alternatives discussion) -
#   (1) fig.list's $plot.sets column is renamed to $plot.set (a pure
#       header-name change - parsing behavior is unchanged, still splits on
#       whitespace/quotes into one or more tokens). aru.metadata.db.synth
#       below is updated to use $plot.set; FIG.LIST.REQUIRED and the
#       parse.plot.sets() call site are updated to match.
#   (2) $plot.group is no longer a REQUIRED fig.list header - removed from
#       FIG.LIST.REQUIRED; a blank value, or the column missing from
#       fig.list entirely, now defaults to the fixed column name "group"
#       (matching batz.generate.pltfr_bat.calls()'s own output column and
#       batz.plot.barfloat_detect.1st.last()'s fixed grouping column) instead of
#       skipping the row. A row can still supply its own $plot.group to
#       override this default - aru.metadata.db.synth's existing
#       $plot.group = "aru.groupby" continues to exercise that override
#       path unchanged, so every pre-existing test below (TEST 1-9) still
#       passes with no behavior change. Three new tests (TEST 10-12) added
#       at the end specifically exercise the new default-to-"group"
#       behavior: a fig.list row with no $plot.group column at all resolving
#       like an explicit override; an explicit override still taking
#       priority; and a blank/absent $plot.group with no $group column in
#       `data` either still skipping with the expected NOTE rather than
#       erroring.
#
# Follow-up, 2026-09-23 (fig.list optional-column canonicalization), per
# Josh's bug report ("I do not get the log values instead 0 57.5 115 172.5
# 230" when $Yaxe.trans was set to "log10" in fig.list - see the shipped .R
# file's own @details for the full investigation): this dev copy's header-
# checking block previously used a plain check.headers()/setdiff() helper,
# NOT canonicalize.headers() - meaning it had already drifted out of sync
# with the shipped .R file's own 2026-09-21 canonicalize.headers() follow-up
# for two days. Brought back in sync here: source(batz.util_standardize.headers.R)
# added below, and the whole header-checking block (canonicalize.headers()
# for DATA.REQUIRED/SUNTIMES.REQUIRED/FIG.LIST.REQUIRED/AES.DEFAULT.REQUIRED,
# plus a new FIG.LIST.OPTIONAL and a second canonicalize.headers() pass over
# fig.list.canon$df for the nine optional per-row settings columns) is copied
# over verbatim from the current shipped .R file. New TEST 14 below exercises
# the FIG.LIST.OPTIONAL fix directly: a fig.list row with messy optional-
# column names ("Yaxe.trans  " double trailing space, "Y_Scale" different
# case/separator, "ymax " trailing space) now resolves and plots identically
# to a clean row, instead of silently falling through to aes.default.
#
# Follow-up, 2026-09-26, per Josh's request ("use the current header[]
# names"): the synthetic suntimes.synth fixture and SUNTIMES.REQUIRED below
# were still using the OLD, pre-round-26 (2026-09-25) suntimes column
# spellings (date.mon/suns/suns.unix/sunr/sunr.unix/sunr.mon/sunr.mon.unix) -
# flagged as a known follow-up in claude/round26_suntimes_audit.md. Updated
# below to the current spellings (date.monitoringnight/sunset/sunset.unix/
# sunrise/sunrise.unix/sunrise.monitoringnight/sunrise.monitoringnight.unix).
# Per this function's own @details, suntimes is accepted and header-checked
# but never otherwise read in the function body, so no other code changed.
#
# Follow-up, 2026-09-27, per Josh's reference-workbook "Change.to" column
# (mirrored from the shipped .R file's own @details, "Column identifiers
# renamed, 2026-09-27"): fig.list's $Alldect column is renamed to
# $all.dectections (Josh's own spelling, kept exactly as given - not a typo
# to fix). aru.metadata.db.synth below (and every synthetic fig.list row
# derived from it - aru.metadata.db.nogroupcol.synth/blankgroup.synth/
# messyheaders.synth/cleannamed.synth) is updated to use $all.dectections;
# FIG.LIST.REQUIRED and the alldect.flag <- job$Alldect call site are
# updated to match. The specific $aru literal-column rename (-> $aru.name)
# was already applied to this dev script's SUNTIMES.REQUIRED/suntimes.synth
# back in the 2026-09-22 follow-up above - nothing further changed for that
# one. Other bare "aru" uses in this file (aru.groupby, aru.name, aru.token,
# WTG-GOM102 comments) are unrelated identifiers/prose and were left
# untouched.
# =============================================================================
## 2026-11-04, per Josh: fig.list column $all.dectections is now $all.detections
## (spelling fix; the old header is still accepted with a WARNING).

source("batz.batusa_recode.names.R")
source("batz.util_standardize.headers.R")

make.default.plotaesthetics <- function(overide.col = "overide.value") {
  rows <- list(
    c("Layout", "facpan.numcol", "3", ""),
    c("Text", "plot.title.size", "12", ""),
    c("Text", "plot.title.hjust", "0.5", ""),
    c("Text", "axis.title.size", "10", ""),
    c("Text", "axis.text.size", "8", ""),
    c("Text", "legend.text.size", "8", ""),
    c("Text", "legend.title.size", "9", ""),
    c("Layout", "panel.spacing.x", "5.5", ""),
    c("Theme", "panel.border.linewidth", "0.5", ""),
    c("Theme", "legend.position", "bottom", ""),
    c("Axes", "xaxe.interval", "4", ""),
    c("Axes", "xaxe.title", "Date", ""),
    c("Axes", "xaxe.date.buffer.days", "0.5", ""),
    c("Axes", "yaxe.title", "Number of observations", ""),
    c("Axes", "Yaxe.trans", "none", ""),
    c("Axes", "loglabels", "FALSE", ""),
    c("Axes", "y.scale", "regular", ""),
    c("Axes", "ymax", "", ""),
    c("Bars", "bar.width", "0.8", ""),
    c("Bars", "bar.alldetections.fill", "grey70", ""),
    c("Bars", "bar.40khzmyo.fill", "black", ""),
    c("Bars", "bar.fill.legend.title", "Detections", ""),
    c("Legend", "legend", "TRUE", ""),
    c("Legend", "legend.groupval.title", "Detector", ""),
    c("Legend", "legend.groupval.colors", "#1b9e77;#d95f02;#7570b3", ""),
    c("Save", "ggsave.dpi", "150", ""),
    c("Save", "ggsave.units", "in", ""),
    c("Save", "ggsave.width.pad", "0", ""),
    c("Save", "ggsave.height.pad", "0", ""),
    c("Save", "plot.width", "6", ""),
    c("Save", "plot.height", "4", ""),
    c("Layout", "facpan", "", ""),
    c("Layout", "plot.order", "", ""),
    # DEPRECATED (round nineteen) - left in place, harmless, never read.
    c("Save", "output.filename.pattern",
      "Number of bat calls detected at <ARU> between <date.start> and <date.end> <timestamp>.png", "")
  )
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(df) <- c("category", "parameter", "default.value", "notes")
  df[[overide.col]] <- ""
  df <- df[, c("category", "parameter", "default.value", overide.col, "notes")]
  df$notes[df$parameter == "output.filename.pattern"] <-
    "DEPRECATED as of Josh's nineteenth follow-up (2026-09-16) - no longer read; the saved file name is now always \"<project.name>_<ARU>_<timestamp>.png\"."
  df
}

default.plotaesthetics.synth <- make.default.plotaesthetics()

date.start.synth <- as.Date("2026-06-01")
date.end.synth   <- as.Date("2026-06-05")
test.dates       <- seq(date.start.synth, date.end.synth, by = "day")

plot.data.synth <- do.call(rbind, lapply(test.dates, function(d) {
  data.frame(
    spp.id      = c("Hoary bat", "Big brown bat", "40kMyo"),
    date        = format(d, "%m/%d/%Y"),
    aru.groupby = "WTG-GOM102",
    obs         = c(3, 5, 1),
    stringsAsFactors = FALSE
  )
}))

# Follow-up, 2026-09-23: a second synthetic `data` stand-in that carries a
# $group column instead of $aru.groupby - matching
# batz.generate.pltfr_bat.calls()'s own output column name, and exactly what
# $plot.group now defaults to when blank/absent (see TEST 10/12 below). Same
# values/shape as plot.data.synth, just the grouping column itself renamed.
plot.data.group.synth <- plot.data.synth
names(plot.data.group.synth)[names(plot.data.group.synth) == "aru.groupby"] <- "group"

suntimes.synth <- data.frame(
  aru.name = "WTG-GOM102", date = "06/01/2026", date.monitoringnight = "06/02/2026",
  sunregion = "WTG", time.zone = "UTC", sunregion.type = "coordinates",
  schedule1 = "civil", schedule2 = "civil",
  sunset = "06/01/2026 20:00", sunset.unix = 0,
  sunrise = "06/01/2026 06:00", sunrise.unix = 0,
  sunrise.monitoringnight = "06/02/2026 06:00", sunrise.monitoringnight.unix = 0,
  stringsAsFactors = FALSE
)

aru.metadata.db.synth <- data.frame(
  plot.type      = "bar_activity.site",
  plot.name      = "Test Site - Call Observations",
  facet          = "sppid",
  facet.set      = "NE",
  MYSO           = FALSE,
  all.detections = TRUE,
  facet.panel    = "",
  "40khzmyo"     = TRUE,
  facet.label    = "common_name",
  plot.group     = "aru.groupby",
  plot.set       = "WTG-GOM102",
  pool           = FALSE,
  date.format    = "%b-%d/n%Y",
  date.start     = format(date.start.synth, "%m/%d/%Y"),
  date.end       = format(date.end.synth, "%m/%d/%Y"),
  xaxe.interval  = 4,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Follow-up, 2026-09-23 (TEST 10/11): a fig.list row identical to
# aru.metadata.db.synth above but with NO $plot.group column at all - so
# group.col must resolve via the new default ("group") rather than the
# explicit "aru.groupby" override.
aru.metadata.db.nogroupcol.synth <- aru.metadata.db.synth
aru.metadata.db.nogroupcol.synth$plot.group <- NULL

# Follow-up, 2026-09-23 (TEST 12): a fig.list row with $plot.group present
# but blank - same default-resolution path as the "column missing entirely"
# case above (both should behave identically - see @details "Follow-up,
# 2026-09-23" in the shipped .R file).
aru.metadata.db.blankgroup.synth <- aru.metadata.db.synth
aru.metadata.db.blankgroup.synth$plot.group <- ""

# Follow-up, 2026-09-23 (TEST 14): a fig.list row identical to
# aru.metadata.db.synth above but with three OPTIONAL settings columns
# renamed to messy variants a spreadsheet loader (openxlsx::read.xlsx()/
# readxl::read_excel()) can produce without stripping/normalizing them the
# way read.csv() does - "Yaxe.trans" -> "Yaxe.trans  " (double trailing
# space), "y.scale" -> "Y_Scale" (different case/separator), "ymax" ->
# "ymax " (trailing space). Also adds real $Yaxe.trans/$y.scale/$ymax
# values under those messy names so a correct resolution is actually
# observable (log-spaced breaks) rather than just "didn't error".
aru.metadata.db.messyheaders.synth <- aru.metadata.db.synth
aru.metadata.db.messyheaders.synth$"Yaxe.trans  " <- "log10"
aru.metadata.db.messyheaders.synth$"Y_Scale" <- "regular"
aru.metadata.db.messyheaders.synth$"ymax " <- 230

# Same values as aru.metadata.db.messyheaders.synth above, but under the
# canonical column names - the comparison baseline for TEST 14 (proves the
# messy-named row resolves IDENTICALLY, not just "doesn't error").
aru.metadata.db.cleannamed.synth <- aru.metadata.db.synth
aru.metadata.db.cleannamed.synth$Yaxe.trans <- "log10"
aru.metadata.db.cleannamed.synth$y.scale <- "regular"
aru.metadata.db.cleannamed.synth$ymax <- 230

cat("=== synthetic aes.default (round nineteen: category/parameter/default.value/overide.value/notes) ===\n")
print(head(default.plotaesthetics.synth))

# -----------------------------------------------------------------------------
# batz.plot.bar_activity.site() - dev copy, mirrors the package .R file
# -----------------------------------------------------------------------------
PLOT.TYPE <- "bar_activity.site"

DATA.REQUIRED <- c("spp.id", "date", "obs")
# Renamed 2026-09-22 (per Josh, see the header comment above): matches
# batz.generate_suntimes.arulist()'s own renamed output column.
# Follow-up, 2026-09-26, per Josh's request ("use the current header[]
# names"): these column names were still using the OLD, pre-round-26
# (2026-09-25) suntimes header spellings (see
# claude/round26_suntimes_audit.md's "Known follow-up - stale .dev.R
# fixture data" note). Updated to match batz.generate_suntimes.arulist()'s
# current output columns: date.mon -> date.monitoringnight, suns ->
# sunset, suns.unix -> sunset.unix, sunr -> sunrise, sunr.unix ->
# sunrise.unix, sunr.mon -> sunrise.monitoringnight, sunr.mon.unix ->
# sunrise.monitoringnight.unix. This function's own @details ("suntimes
# accepted and header-checked but not otherwise used") means no
# function-body code reads any $sdb suntimes column beyond this header
# check, so only this constant and the suntimes.synth fixture above
# needed updating - no other behavior changed.
SUNTIMES.REQUIRED <- c("aru.name", "date", "date.monitoringnight", "sunregion", "time.zone",
                        "sunregion.type", "schedule1", "schedule2", "sunset",
                        "sunset.unix", "sunrise", "sunrise.unix", "sunrise.monitoringnight",
                        "sunrise.monitoringnight.unix")
# "plot.group" removed 2026-09-23 (per Josh, see the header comment above) -
# it's now optional, resolved per-row below with a "group" default.
# "plot.sets" renamed to "plot.set" the same round. $Alldect -> $all.dectections
# renamed 2026-09-27 (per Josh's reference-workbook "Change.to" column - see
# the header comment above).
FIG.LIST.REQUIRED <- c("plot.type", "plot.name", "facet", "facet.set", "MYSO",
                        "all.detections", "facet.panel", "40khzmyo", "facet.label",
                        "plot.set", "pool", "date.format",
                        "date.start", "date.end", "xaxe.interval")
# Follow-up, 2026-09-23 (per Josh's bug report - see the header comment
# above and the shipped .R file's own @details): every OPTIONAL per-row job
# setting get.setting()/the $plot.group resolver read via an exact
# `%in% names(job)` check needs the same canonicalize.headers() tolerance
# FIG.LIST.REQUIRED's own columns get, below.
FIG.LIST.OPTIONAL <- c("plot.group", "Yaxe.trans", "loglabels", "y.scale",
                        "y.custom", "ymax", "legend", "plot.order", "facpan")
AES.DEFAULT.REQUIRED <- c("category", "parameter", "default.value")

AES.DEFAULT.REQUIRED.PARAMETERS <- c(
  "facpan.numcol", "plot.title.size", "plot.title.hjust", "axis.title.size",
  "axis.text.size", "legend.text.size", "legend.title.size", "panel.spacing.x",
  "panel.border.linewidth", "legend.position",
  "xaxe.interval", "xaxe.title", "xaxe.date.buffer.days", "yaxe.title",
  "Yaxe.trans", "loglabels", "y.scale", "ymax", "bar.width",
  "bar.alldetections.fill", "bar.40khzmyo.fill", "bar.fill.legend.title",
  "legend", "legend.groupval.title", "legend.groupval.colors",
  "ggsave.dpi", "ggsave.units", "ggsave.width.pad", "ggsave.height.pad",
  "plot.width", "plot.height"
)

# canonicalize.headers()/standardize.headers() - see
# claude/batz.util_standardize.headers.R and the shipped .R file's own
# @details "Follow-up, 2026-09-21"/"Follow-up, 2026-09-23" - brought back in
# sync here (this dev copy had drifted to a plain check.headers()/setdiff()
# helper, see the header comment above).
missing.msg <- function(canon, label) {
  if (length(canon$missing) > 0) {
    return(sprintf("%s is missing these headers: %s", label, paste(canon$missing, collapse = ", ")))
  }
  NULL
}
check.parameters <- function(df, required, label) {
  if (!("parameter" %in% names(df))) return(NULL)
  missing <- setdiff(required, df$parameter)
  if (length(missing) > 0) {
    return(sprintf("%s is missing these required $parameter rows: %s",
                    label, paste(missing, collapse = ", ")))
  }
  NULL
}
check.duplicates <- function(df, label) {
  nm <- names(df)
  dups <- unique(nm[duplicated(nm)])
  if (length(dups) > 0) {
    return(sprintf("%s has duplicate column name(s): %s", label, paste(dups, collapse = ", ")))
  }
  NULL
}

batz.plot.bar_activity.site <- function(data, fig.list, suntimes,
                                            aes.default, project.name = "new.project",
                                            aes.style = "overide.value",
                                            dir.save = getwd()) {

  data.canon        <- canonicalize.headers(data, DATA.REQUIRED)
  suntimes.canon    <- canonicalize.headers(suntimes, SUNTIMES.REQUIRED)
  fig.list.canon    <- canonicalize.headers(fig.list, FIG.LIST.REQUIRED)
  # Second canonicalize pass over fig.list.canon$df for the OPTIONAL
  # per-row settings columns - deliberately separate from the required-
  # header pass immediately above, so an absent OPTIONAL column isn't
  # treated as a hard-stop missing-header error. Only $df is kept from
  # this second pass; fig.list.canon$missing is untouched.
  fig.list.canon$df <- canonicalize.headers(fig.list.canon$df, FIG.LIST.OPTIONAL)$df
  aes.default.canon <- canonicalize.headers(aes.default, AES.DEFAULT.REQUIRED)

  problems <- c(
    missing.msg(data.canon, "data"),
    missing.msg(suntimes.canon, "suntimes"),
    missing.msg(fig.list.canon, "fig.list"),
    missing.msg(aes.default.canon, "aes.default"),
    check.parameters(aes.default.canon$df, AES.DEFAULT.REQUIRED.PARAMETERS, "aes.default"),
    check.duplicates(data, "data"),
    check.duplicates(suntimes, "suntimes"),
    check.duplicates(fig.list, "fig.list"),
    check.duplicates(aes.default, "aes.default")
  )
  if (length(problems) > 0) stop(paste(problems, collapse = "\n\n"))

  data        <- data.canon$df
  suntimes    <- suntimes.canon$df
  fig.list    <- fig.list.canon$df
  aes.default <- aes.default.canon$df

  unquote <- function(x) {
    x <- trimws(as.character(x))
    gsub('^"(.*)"$', "\\1", x)
  }
  # Parses $plot.set (2026-08-28, renamed from $plot.sets 2026-09-23) into a
  # character vector of one or more values.
  parse.plot.sets <- function(x) {
    x <- trimws(as.character(x))
    if (length(x) == 0 || is.na(x) || !nzchar(x)) return(character(0))
    x <- gsub('"', " ", x, fixed = TRUE)
    vals <- strsplit(trimws(x), "\\s+")[[1]]
    vals[nzchar(vals)]
  }
  parse.flex.date <- function(x) {
    out <- as.Date(rep(NA_character_, length(x)))
    for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y")) {
      still.na <- is.na(out) & nzchar(trimws(as.character(x)))
      if (!any(still.na)) break
      parsed <- as.Date(x, format = fmt)
      out[still.na] <- parsed[still.na]
    }
    out
  }

  get.default <- function(param) {
    row.idx <- which(aes.default$parameter == param)
    if (length(row.idx) == 0) return(NA_character_)
    val <- as.character(aes.default$default.value[row.idx[1]])
    if (aes.style %in% names(aes.default)) {
      override <- aes.default[[aes.style]][row.idx[1]]
      if (!is.na(override) && nzchar(trimws(as.character(override)))) {
        val <- as.character(override)
      }
    }
    val
  }
  get.setting <- function(job, param) {
    if (param %in% names(job)) {
      v <- job[[param]]
      if (!is.null(v) && !is.na(v) && nzchar(trimws(as.character(v)))) {
        return(as.character(v))
      }
    }
    get.default(param)
  }

  NE.ALIASES <- c("new england", "ne")
  SPECIAL.FACPAN <- c("Big brown bat", "Eastern red bat", "Hoary bat", "Silver-haired bat",
                       "Eastern small-footed myotis", "Little brown bat",
                       "Northern long-eared bat", "Tri-colored bat")
  norm.simple <- function(x) gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))
  KHZ.ALIASES <- c("40khzmyo", "40kmyo")

  jobs <- fig.list[!is.na(fig.list$plot.type) & nzchar(trimws(fig.list$plot.type)), , drop = FALSE]
  if (nrow(jobs) == 0) stop("fig.list has no plot rows - nothing to plot.")

  n.jobs.before.dedup <- nrow(jobs)
  jobs <- jobs[!duplicated(jobs), , drop = FALSE]
  n.fig.list.duplicates.removed <- n.jobs.before.dedup - nrow(jobs)
  if (n.fig.list.duplicates.removed > 0) {
    cat(sprintf("NOTE: removed %d exact duplicate row(s) from fig.list before plotting (%d distinct row(s) remain).\n",
                 n.fig.list.duplicates.removed, nrow(jobs)))
  }

  plots <- list()

  for (j in seq_len(nrow(jobs))) {
    job <- jobs[j, ]
    job.label <- if (nzchar(trimws(job$plot.name))) job$plot.name else sprintf("row %d", j)
    job.key <- as.character(j)

    if (!identical(tolower(trimws(job$plot.type)), tolower(PLOT.TYPE))) {
      cat(sprintf("NOTE: fig.list row for '%s' has plot.type = '%s' - skipped.\n", job.label, job$plot.type))
      next
    }
    facet.kind <- tolower(trimws(job$facet))
    if (!identical(facet.kind, "sppid")) {
      cat(sprintf("NOTE: fig.list row for '%s' has facet = '%s' - skipped.\n", job.label, job$facet))
      next
    }

    facet.set.val <- tolower(trimws(job$facet.set))
    if (facet.set.val %in% NE.ALIASES) {
      facpan <- SPECIAL.FACPAN
    } else {
      facpan <- strsplit(get.setting(job, "facpan"), ";", fixed = TRUE)[[1]]
    }
    spp.plot <- facpan
    myso.flag <- isTRUE(as.logical(job$MYSO))
    if (myso.flag) spp.plot <- c(spp.plot, "Indiana Bat")
    alldect.flag <- isTRUE(as.logical(job$all.detections))
    if (alldect.flag) { spp.plot <- c(spp.plot, "All detections"); facpan <- c(facpan, "All detections") }
    khz.flag <- isTRUE(as.logical(job[["40khzmyo"]]))
    if (khz.flag) { spp.plot <- c(spp.plot, "40khzmyo"); if (!alldect.flag) facpan <- c(facpan, "40khzmyo") }
    spp.plot <- unique(trimws(spp.plot)); facpan <- unique(trimws(facpan))
    spp.plot <- batz.batusa_recode.names(spp.plot, batname.format.out = "common_name")
    facpan <- batz.batusa_recode.names(facpan, batname.format.out = "common_name")

    pd <- data
    is.khz.raw <- norm.simple(pd$spp.id) %in% KHZ.ALIASES
    pd$spp.common <- batz.batusa_recode.names(pd$spp.id, batname.format.out = "common_name")
    pd$spp.common[is.khz.raw] <- "40khzmyo"

    # --- $plot.group: which column of `data` to filter/group by. Follow-up,
    # 2026-09-23, per Josh: no longer a REQUIRED fig.list header - a blank
    # value, or the column not existing in fig.list at all, now defaults to
    # "group" (matching batz.generate.pltfr_bat.calls()'s own output column
    # and batz.plot.barfloat_detect.1st.last()'s fixed grouping column) instead
    # of skipping the row. A row can still supply its own $plot.group value
    # to override this. ---
    group.col <- if ("plot.group" %in% names(job)) trimws(as.character(job$plot.group)) else ""
    if (!nzchar(group.col)) {
      group.col <- "group"
    }
    if (!(group.col %in% names(pd))) {
      cat(sprintf("NOTE: fig.list row for '%s' has $plot.group = '%s', which is not a column of `data` - skipped.\n",
                   job.label, group.col))
      next
    }

    plot.sets.vals <- parse.plot.sets(job$plot.set)
    if (length(plot.sets.vals) > 0) {
      pd <- pd[tolower(trimws(as.character(pd[[group.col]]))) %in% tolower(plot.sets.vals), , drop = FALSE]
    }
    pd <- pd[tolower(trimws(pd$spp.common)) %in% tolower(spp.plot), , drop = FALSE]

    date.start <- parse.flex.date(get.setting(job, "date.start"))
    date.end <- parse.flex.date(get.setting(job, "date.end"))
    pd$date.parsed <- parse.flex.date(pd$date)
    pd <- pd[!is.na(pd$date.parsed) & pd$date.parsed >= date.start & pd$date.parsed <= date.end, , drop = FALSE]

    if (nrow(pd) == 0) { cat(sprintf("NOTE: '%s' matched 0 rows.\n", job.label)); next }

    khz.own.panel <- khz.flag && !alldect.flag
    pd$facet.panel.value <- ifelse(tolower(pd$spp.common) == "40khzmyo" & !khz.own.panel, "All detections", pd$spp.common)
    pd$bar.type <- ifelse(tolower(pd$spp.common) == "40khzmyo", "40kHzMyo", "All detections")
    pd$group.val <- as.character(pd[[group.col]])

    pool.flag <- isTRUE(as.logical(job$pool))
    if (pool.flag) {
      pd <- stats::aggregate(obs ~ spp.common + facet.panel.value + bar.type + date.parsed, data = pd, FUN = sum)
      pd$group.val <- "pooled"
    }

    legend.flag <- isTRUE(as.logical(get.setting(job, "legend")))

    facet.label.fmt <- unquote(get.setting(job, "facet.label"))
    if (is.na(facet.label.fmt) || !nzchar(facet.label.fmt)) facet.label.fmt <- "common_name"
    panel.levels.raw <- facpan
    panel.labels <- batz.batusa_recode.names(panel.levels.raw, batname.format.out = facet.label.fmt)
    names(panel.labels) <- panel.levels.raw
    plot.order.raw <- strsplit(get.setting(job, "plot.order"), ";", fixed = TRUE)[[1]]
    ordered.levels <- intersect(trimws(plot.order.raw), panel.levels.raw)
    ordered.levels <- c(ordered.levels, setdiff(panel.levels.raw, ordered.levels))
    pd$facet.panel.value <- factor(pd$facet.panel.value, levels = ordered.levels, labels = panel.labels[ordered.levels])

    yaxe.trans <- tolower(trimws(get.setting(job, "Yaxe.trans")))
    if (!yaxe.trans %in% c("none", "log", "log10")) yaxe.trans <- "none"
    loglabels <- isTRUE(as.logical(get.setting(job, "loglabels")))
    y.scale.mode <- tolower(trimws(get.setting(job, "y.scale")))
    if (!y.scale.mode %in% c("regular", "rounded", "custom")) y.scale.mode <- "regular"

    ymax.raw <- suppressWarnings(as.numeric(get.setting(job, "ymax")))
    if (is.na(ymax.raw) || ymax.raw <= 0) {
      ymax.raw <- max(pd$obs, na.rm = TRUE)
    }

    trans.fn <- switch(yaxe.trans, none = function(x) x, log = function(x) log1p(x), log10 = function(x) log10(x + 1))
    inv.trans.fn <- switch(yaxe.trans, none = function(x) x, log = function(x) expm1(x), log10 = function(x) 10^x - 1)

    if (y.scale.mode == "custom") {
      y.custom.raw <- suppressWarnings(as.numeric(strsplit(get.setting(job, "y.custom"), ";", fixed = TRUE)[[1]]))
      y.custom.raw <- sort(unique(y.custom.raw[!is.na(y.custom.raw)]))
      if (length(y.custom.raw) == 0) y.scale.mode <- "regular"
    }
    if (y.scale.mode != "custom") {
      frac <- c(0, 0.25, 0.5, 0.75, 1)
      trans.lo <- trans.fn(0); trans.hi <- trans.fn(ymax.raw)
      raw.breaks <- inv.trans.fn(trans.lo + frac * (trans.hi - trans.lo))
      if (y.scale.mode == "rounded") raw.breaks <- round(raw.breaks)
    } else {
      raw.breaks <- y.custom.raw
    }
    raw.breaks <- sort(unique(raw.breaks))
    y.upper <- max(c(ymax.raw, raw.breaks, pd$obs), na.rm = TRUE)

    pd$obs.plot <- trans.fn(pd$obs)
    break.pos <- trans.fn(raw.breaks)
    label.breaks <- if (y.scale.mode == "custom") raw.breaks else round(raw.breaks, 1)
    break.labels <- if (loglabels) format(round(break.pos, 2)) else format(label.breaks, big.mark = ",", trim = TRUE, scientific = FALSE)

    plots[[job.key]] <- list(
      job.label = job.label, job = job, pd = pd, panel.labels = panel.labels,
      facpan = facpan, spp.plot = spp.plot, date.start = date.start, date.end = date.end,
      khz.flag = khz.flag, break.pos = break.pos, break.labels = break.labels,
      y.upper.plot = trans.fn(y.upper), group.col = group.col,
      plot.sets.vals = plot.sets.vals, pool.flag = pool.flag, legend.flag = legend.flag,
      resolved.legend.position = get.default("legend.position")
    )
    cat(sprintf("Prepared plot data for '%s': %d observation row(s) across %d panel(s).\n",
                 job.label, nrow(pd), length(panel.levels.raw)))
  }

  if (length(plots) == 0) { cat("No plots were generated.\n"); return(invisible(list(plots = list(), ggplots = list()))) }

  ggplots <- list()
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    for (job.key in names(plots)) {
      p <- plots[[job.key]]
      job.label <- p$job.label

      xaxe.date.labels.fmt <- gsub("/n", "\n", get.setting(p$job, "date.format"), fixed = TRUE)
      xaxe.n.labels <- suppressWarnings(as.numeric(get.setting(p$job, "xaxe.interval")))
      if (is.na(xaxe.n.labels) || xaxe.n.labels < 1) xaxe.n.labels <- 2
      xaxe.breaks <- seq(p$date.start, p$date.end, length.out = round(xaxe.n.labels))
      xaxe.buffer <- suppressWarnings(as.numeric(get.default("xaxe.date.buffer.days")))
      if (is.na(xaxe.buffer)) xaxe.buffer <- 0.5

      fill.legend.limits <- if (isTRUE(p$khz.flag)) c("All detections", "40kHzMyo") else "All detections"
      fill.legend.breaks <- if (isTRUE(p$khz.flag)) "40kHzMyo" else character(0)

      dodge.flag <- !isTRUE(p$pool.flag) && length(unique(p$pd$group.val)) > 1
      bar.width.val <- as.numeric(get.default("bar.width"))
      bar.position <- if (dodge.flag) ggplot2::position_dodge2(width = bar.width.val, padding = 0.1, preserve = "single") else "identity"

      show.groupval.color <- isTRUE(p$legend.flag) && dodge.flag

      if (show.groupval.color) {
        groupval.levels <- sort(unique(p$pd$group.val))
        groupval.palette <- strsplit(get.default("legend.groupval.colors"), ";", fixed = TRUE)[[1]]
        groupval.palette <- trimws(groupval.palette[nzchar(trimws(groupval.palette))])
        if (length(groupval.palette) == 0) groupval.palette <- c("#1b9e77", "#d95f02", "#7570b3")
        groupval.colors <- groupval.palette[((seq_along(groupval.levels) - 1) %% length(groupval.palette)) + 1]
        names(groupval.colors) <- groupval.levels
        pd.fill <- p$pd
        pd.fill$fill.val <- ifelse(pd.fill$bar.type == "40kHzMyo", "40kHzMyo", pd.fill$group.val)
        fill.values <- c(groupval.colors, `40kHzMyo` = get.default("bar.40khzmyo.fill"))
        fill.breaks <- if (isTRUE(p$khz.flag)) c(groupval.levels, "40kHzMyo") else groupval.levels

        g <- ggplot2::ggplot(pd.fill, ggplot2::aes(x = date.parsed)) +
          ggplot2::geom_col(data = pd.fill[pd.fill$bar.type == "All detections", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = fill.val, group = group.val),
                             width = bar.width.val, position = bar.position) +
          ggplot2::geom_col(data = pd.fill[pd.fill$bar.type == "40kHzMyo", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = fill.val, group = group.val),
                             width = bar.width.val, position = bar.position) +
          ggplot2::scale_fill_manual(name = get.default("legend.groupval.title"),
                                      breaks = fill.breaks, limits = names(fill.values), values = fill.values)
      } else {
        g <- ggplot2::ggplot(p$pd, ggplot2::aes(x = date.parsed)) +
          ggplot2::geom_col(data = p$pd[p$pd$bar.type == "All detections", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = bar.type, group = group.val),
                             width = bar.width.val, position = bar.position) +
          ggplot2::geom_col(data = p$pd[p$pd$bar.type == "40kHzMyo", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = bar.type, group = group.val),
                             width = bar.width.val, position = bar.position) +
          ggplot2::scale_fill_manual(name = get.default("bar.fill.legend.title"),
            breaks = fill.legend.breaks, limits = fill.legend.limits,
            values = c(`All detections` = get.default("bar.alldetections.fill"),
                       `40kHzMyo` = get.default("bar.40khzmyo.fill")))
      }

      g <- g +
        ggplot2::scale_y_continuous(limits = c(0, p$y.upper.plot), breaks = p$break.pos, labels = p$break.labels,
          name = paste0("\n", get.setting(p$job, "yaxe.title"))) +
        ggplot2::scale_x_date(limits = c(p$date.start - xaxe.buffer, p$date.end + xaxe.buffer),
          breaks = xaxe.breaks, date_labels = xaxe.date.labels.fmt,
          name = paste0("\n", get.setting(p$job, "xaxe.title"))) +
        ggplot2::facet_wrap(~facet.panel.value, ncol = as.numeric(get.default("facpan.numcol")), drop = FALSE) +
        ggplot2::labs(title = job.label) +
        ggplot2::theme_bw() +
        ggplot2::theme(
          panel.grid.major = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(),
          strip.background = ggplot2::element_blank(),
          panel.border = ggplot2::element_rect(linewidth = as.numeric(get.default("panel.border.linewidth")), colour = "grey20", fill = NA),
          legend.position = get.default("legend.position"),
          plot.title = ggplot2::element_text(hjust = as.numeric(get.default("plot.title.hjust")), size = as.numeric(get.default("plot.title.size"))),
          axis.title = ggplot2::element_text(size = as.numeric(get.default("axis.title.size"))),
          axis.text = ggplot2::element_text(size = as.numeric(get.default("axis.text.size"))),
          legend.text = ggplot2::element_text(size = as.numeric(get.default("legend.text.size"))),
          legend.title = ggplot2::element_text(size = as.numeric(get.default("legend.title.size"))),
          panel.spacing.x = grid::unit(as.numeric(get.default("panel.spacing.x")), "pt")
        )

      ggplots[[job.key]] <- g

      aru.token <- paste(p$plot.sets.vals, collapse = "+")
      if (!nzchar(aru.token)) aru.token <- p$group.col
      if (isTRUE(p$pool.flag)) aru.token <- paste0(aru.token, "-pooled")
      fname <- sprintf("%s_%s_%s.png", project.name, aru.token, format(Sys.time(), "%Y%m%d_%H%M%S"))
      fname <- file.path(dir.save, fname)

      ggplot2::ggsave(fname, plot = g,
        width = as.numeric(get.default("plot.width")) + as.numeric(get.default("ggsave.width.pad")),
        height = as.numeric(get.default("plot.height")) + as.numeric(get.default("ggsave.height.pad")),
        units = get.default("ggsave.units"), dpi = as.numeric(get.default("ggsave.dpi")))
      cat("Saved:", fname, "\n")
    }
  } else {
    cat("ggplot2 not installed.\n")
  }

  invisible(list(plots = plots, ggplots = ggplots))
}

# -----------------------------------------------------------------------------
# tests
# -----------------------------------------------------------------------------
cat("\n\n########## TEST 1: header checks catch real problems ##########\n")
tryCatch(
  batz.plot.bar_activity.site(data = plot.data.synth[, setdiff(names(plot.data.synth), "obs")],
                                  fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth),
  error = function(e) cat("Got expected error:\n", conditionMessage(e), "\n")
)

cat("\n\n########## TEST 2: full pipeline, default project.name/aes.style ##########\n")
result2 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("$plots entries (expected 1):", length(result2$plots), "\n")

cat("\n\n########## TEST 3: aes.style override (round nineteen) ##########\n")
default.plotaesthetics.override <- default.plotaesthetics.synth
default.plotaesthetics.override$overide.value[default.plotaesthetics.override$parameter == "legend.position"] <- "top"
result3 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.override)
cat("legend.position resolved with $overide.value filled in:",
    result3$plots[[1]]$resolved.legend.position, "(expected 'top')\n")
result3b <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.override,
                                            project.name = "some.other.project")
cat("legend.position with a DIFFERENT project.name, same $overide.value:",
    result3b$plots[[1]]$resolved.legend.position, "(expected 'top' - project.name no longer matters for settings)\n")

cat("\n\n########## TEST 4: backward compatibility - no $overide.value column at all ##########\n")
default.plotaesthetics.nocol <- default.plotaesthetics.synth
default.plotaesthetics.nocol$overide.value <- NULL
result4 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.nocol)
cat("legend.position with no $overide.value column present at all:",
    result4$plots[[1]]$resolved.legend.position, "(expected 'bottom')\n")

cat("\n\n########## TEST 5: custom aes.style column name ##########\n")
default.plotaesthetics.custom <- default.plotaesthetics.synth
default.plotaesthetics.custom$overide.value <- NULL
default.plotaesthetics.custom$my.custom.col <- ""
default.plotaesthetics.custom$my.custom.col[default.plotaesthetics.custom$parameter == "legend.position"] <- "top"
result5 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.custom,
                                           aes.style = "my.custom.col")
cat("legend.position resolved with aes.style = 'my.custom.col':",
    result5$plots[[1]]$resolved.legend.position, "(expected 'top')\n")

cat("\n\n########## TEST 6: project.name drives the saved file name; $output.filename.pattern is ignored ##########\n")
if (requireNamespace("ggplot2", quietly = TRUE)) {
  library(ggplot2)
  dir.save.test <- file.path(tempdir(), paste0("plotactivity_dirsave_test_", format(Sys.time(), "%Y%m%d%H%M%OS3")))
  dir.create(dir.save.test)
  result6a <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth,
                                              dir.save = dir.save.test)
  pngs.a <- list.files(dir.save.test, pattern = "\\.png$")
  cat("default project.name -> file name(s):", paste(pngs.a, collapse = ", "), "\n")
  cat("  starts with 'new.project_WTG-GOM102_' (expected TRUE):", any(grepl("^new\\.project_WTG-GOM102_", pngs.a)), "\n")

  result6b <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth,
                                              project.name = "acme", dir.save = dir.save.test)
  pngs.b <- setdiff(list.files(dir.save.test, pattern = "\\.png$"), pngs.a)
  cat("project.name = 'acme' -> file name(s):", paste(pngs.b, collapse = ", "), "\n")
  cat("  starts with 'acme_WTG-GOM102_' (expected TRUE):", any(grepl("^acme_WTG-GOM102_", pngs.b)), "\n")
  cat("  neither file used the deprecated pattern's literal '<ARU>' token (expected TRUE):",
      !any(grepl("<ARU>", c(pngs.a, pngs.b), fixed = TRUE)), "\n")
} else {
  cat("ggplot2 not available - skipping TEST 6\n")
}

cat("\n\n########## TEST 7: an aes.default missing a required $parameter row stops with a clear message ##########\n")
default.plotaesthetics.missing <- default.plotaesthetics.synth[default.plotaesthetics.synth$parameter != "bar.width", , drop = FALSE]
result.missing <- tryCatch({
  batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.missing)
  "NO ERROR"
}, error = function(e) conditionMessage(e))
cat("Result with $bar.width row removed:\n", result.missing, "\n")

cat("\n\n########## TEST 8: 40kHzMyo bar overlay via the '40kMyo' real-data alias ##########\n")
result8 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
n.khz.rows <- sum(result8$plots[[1]]$pd$bar.type == "40kHzMyo")
cat("Rows recognized as 40kHzMyo bar.type (expected 5, one per test date):", n.khz.rows, "\n")

cat("\n\n########## TEST 9: exact full-row fig.list duplicates are removed before plotting ##########\n")
jobs.dup <- rbind(aru.metadata.db.synth, aru.metadata.db.synth, aru.metadata.db.synth)
result9 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = jobs.dup, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("$plots entries produced (expected 1 - 2 duplicates removed):", length(result9$plots), "\n")

cat("\n\n########## TEST 10 (2026-09-23 follow-up): no $plot.group column at all + `data` has a $group column -> resolves like an explicit override ##########\n")
result10 <- batz.plot.bar_activity.site(data = plot.data.group.synth, fig.list = aru.metadata.db.nogroupcol.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("group.col resolved (expected 'group'):", result10$plots[[1]]$group.col, "\n")
cat("$plots entries (expected 1, same as an equivalent row with $plot.group = \"group\" explicitly given):", length(result10$plots), "\n")
cat("data rows matched (expected 15, same as TEST 2/8's identical explicit-override run):", nrow(result10$plots[[1]]$pd), "\n")

cat("\n\n########## TEST 11 (2026-09-23 follow-up): a blank $plot.group (column present but empty) behaves identically to the column being absent ##########\n")
result11 <- batz.plot.bar_activity.site(data = plot.data.group.synth, fig.list = aru.metadata.db.blankgroup.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("group.col resolved (expected 'group'):", result11$plots[[1]]$group.col, "\n")
cat("$plots entries (expected 1):", length(result11$plots), "\n")

cat("\n\n########## TEST 12 (2026-09-23 follow-up): an explicit $plot.group override still takes priority over the \"group\" default ##########\n")
# aru.metadata.db.synth's own $plot.group = "aru.groupby" (unchanged from
# every earlier test above) - re-run here against plot.data.synth (which has
# $aru.groupby, NOT $group) to confirm the explicit override is still what
# gets used, exactly as before this round's change.
result12 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("group.col resolved (expected 'aru.groupby', the explicit override - NOT the 'group' default):",
    result12$plots[[1]]$group.col, "\n")
cat("$plots entries (expected 1):", length(result12$plots), "\n")

cat("\n\n########## TEST 13 (2026-09-23 follow-up): blank/absent $plot.group AND `data` has no $group column either -> still skips with a NOTE, not an error ##########\n")
result13 <- tryCatch({
  batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.nogroupcol.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
}, error = function(e) { cat("UNEXPECTED ERROR (should have skipped with a NOTE instead):\n", conditionMessage(e), "\n"); NULL })
if (!is.null(result13)) {
  cat("$plots entries (expected 0 - plot.data.synth has no $group column, only $aru.groupby, so the row is skipped):",
      length(result13$plots), "\n")
}

cat("\n\n########## TEST 14 (2026-09-23 follow-up): messy optional-column names ($Yaxe.trans/$y.scale/$ymax) in fig.list still resolve correctly, not silently falling through to aes.default ##########\n")
result14 <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.messyheaders.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("break labels with messy fig.list column names (expected log10-spaced values like 0.0, 2.9, 14.2, 58.3, 230.0 - NOT evenly-spaced-in-raw-units values, which is what falling through to aes.default's $Yaxe.trans = \"none\" default would produce):\n  ",
    paste(result14$plots[[1]]$break.labels, collapse = ", "), "\n")
result14.clean <- batz.plot.bar_activity.site(data = plot.data.synth, fig.list = aru.metadata.db.cleannamed.synth, suntimes = suntimes.synth, aes.plotopts = default.plotaesthetics.synth)
cat("same breaks as an equivalent clean-named row with the same values (expected TRUE):",
    identical(result14$plots[[1]]$break.labels, result14.clean$plots[[1]]$break.labels), "\n")

cat("\n\nALL TESTS COMPLETED\n")

## ---------------------------------------------------------------------------
## $myso = TRUE: Indiana bat facet, or MYLU + MYSO pooled as LUSO (2026-11-04)
## Uses the installed Batz package (library(Batz)) and synthetic data.
## ---------------------------------------------------------------------------
dates <- seq(as.Date("2026-07-01"), as.Date("2026-07-05"), by = "day")
mk <- function(spp) do.call(rbind, lapply(spp, function(s) data.frame(spp.id = s, date = format(dates), group = "A1",
  observation.count = 3, mins2.noon.min = 500, mins2.noon.max = 900, vetting.type = "bat.detection")))
st <- data.frame(aru.name = "A1", date = format(dates), date.monitoringnight = format(dates), sunregion = "x",
  time.zone = "America/New_York", sunregion.type = "fixed.unique", schedule1 = "", schedule2 = "", sunset = "20:20",
  sunset.unix = 0, sunrise = "05:10", sunrise.unix = 0, sunrise.monitoringnight = "05:11", sunrise.monitoringnight.unix = 0)
fl.luso <- function(type, facet.set) data.frame(plot.type = type, plot.name = paste("luso", facet.set), facet.header = "sppid",
  facet.plot = TRUE, facet.set = facet.set, myso = TRUE, all.detections = FALSE, `40khzmyo` = FALSE, facet.label = "code4",
  plot.set = "A1", pool = FALSE, date.format = "%b-%d", date.start = "2026-07-01", date.end = "2026-07-05",
  xaxe.interval = "1 day", xaxe.title = "Date", check.names = FALSE)
facets.of <- function(r) unique(as.character(r$ggplots[[1]]$data$facet.panel.value))
aes.obs <- read.csv("pltop.bar_activity.site.csv", stringsAsFactors = FALSE, check.names = FALSE)
r.luso <- batz.plot.bar_activity.site(data = mk(c("MYLU", "MYSO", "EPFU")), fig.list = fl.luso("bar_activity.site", "MYLU;EPFU"), suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
cat("MYLU present -> facets (expect LUSO, epfu):", facets.of(r.luso), "\n")
r.myso <- batz.plot.bar_activity.site(data = mk(c("MYSO", "EPFU")), fig.list = fl.luso("bar_activity.site", "EPFU"), suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
cat("no MYLU -> facets (expect epfu, myso):", facets.of(r.myso), "\n")

## ---------------------------------------------------------------------------
## plotopts names matched ignoring case/spaces; project.name starts the file name (2026-11-04)
## ---------------------------------------------------------------------------
aes.case <- aes.obs; aes.case$parameter <- paste0(" ", toupper(aes.case$parameter), " ")
dir.pn <- file.path(tempdir(), "project_name_test"); dir.create(dir.pn, showWarnings = FALSE)
r.pn <- batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = fl.luso("bar_activity.site", "EPFU"), suntimes = st, aes.plotopts = aes.case, project.name = "SevenIslands", dir.save = dir.pn)
cat("saved (expect SevenIslands_...png):", list.files(dir.pn), "\n")

## ---------------------------------------------------------------------------
## several dates in $date.start / $date.end (2026-11-06): only those days are plotted
## ---------------------------------------------------------------------------
fl.days <- function(ds, de) { f <- fl.luso("bar_activity.site", "EPFU"); f$myso <- FALSE; f$xaxe.interval <- "8"
  f$date.start <- ds; f$date.end <- de; f }
L <- '"2026-07-01"; "2026-07-03"; "2026-07-05"'                       # same list in both = just these days
r.days <- batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = fl.days(L, L), suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
print(sort(unique(format(r.days$plots[[1]]$pd$date.parsed))))          # expect 07-01, 07-03, 07-05 (no 07-02, 07-04)
stopifnot(identical(sort(unique(format(r.days$plots[[1]]$pd$date.parsed))), c("2026-07-01", "2026-07-03", "2026-07-05")))
print(r.days$ggplots[[1]])                                            # three bars side by side, no gaps
## one window per pair: 07-01 to 07-02 and 07-04 to 07-05 (07-03 left out)
r.win <- batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = fl.days("2026-07-01; 2026-07-04", "2026-07-02; 2026-07-05"), suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
stopifnot(!"2026-07-03" %in% format(r.win$plots[[1]]$pd$date.parsed))
## lists of different length stop with a message
try(batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = fl.days("2026-07-01; 2026-07-04", "2026-07-05"), suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir()))

## ---------------------------------------------------------------------------
## 2026-11-09: a list in $date.start with $date.end blank (or NA) = only those dates;
## $plot.set as a ";" list; $plot.group NA (read.csv turns "NA" into NA) = "group"
## ---------------------------------------------------------------------------
r.blank <- batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = fl.days(L, NA), suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
stopifnot(identical(sort(unique(format(r.blank$plots[[1]]$pd$date.parsed))), c("2026-07-01", "2026-07-03", "2026-07-05")))
f.na <- fl.days(L, L); f.na$plot.group <- NA
r.na <- batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = f.na, suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
stopifnot(length(r.na$ggplots) == 1)                                   # not skipped
f.sc <- f.na; f.sc$plot.set <- paste(" ", unique(mk("EPFU")$group)[1], " ; ")   # spaces around a ";" list
r.sc <- batz.plot.bar_activity.site(data = mk("EPFU"), fig.list = f.sc, suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
stopifnot(identical(tolower(r.sc$plots[[1]]$plot.sets.vals), tolower(unique(mk("EPFU")$group)[1])))
cat("2026-11-09 checks passed\n")

## 2026-11-13: 40kHzMyo bars are drawn again (the NABAT frequency class table had renamed them
## "Unidentifiable Myotis Species"); an X40khzmyo header (read.csv check.names = TRUE) is accepted
f40 <- fl.luso("bar_activity.site", "AllDet;EPFU"); f40$myso <- FALSE; f40$all.detections <- TRUE
f40[["40khzmyo"]] <- TRUE; names(f40)[names(f40) == "40khzmyo"] <- "X40khzmyo"
r40 <- batz.plot.bar_activity.site(data = mk(c("All Detections", "40KHzMyo", "EPFU")), fig.list = f40, suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
stopifnot(isTRUE(r40$plots[[1]]$khz.flag), "40kHzMyo" %in% r40$plots[[1]]$pd$bar.type)
print(r40$ggplots[[1]])                                               # black 40kHzMyo bars inside "All detections"
cat("40kHzMyo check passed\n")

## 2026-11-13: dodged 40kHzMyo bars sit on their own site's "All detections" bar
d.al <- rbind(transform(mk(c("All Detections", "EPFU")), group = "A1"), transform(mk(c("All Detections", "EPFU")), group = "B2"),
              transform(mk("40KHzMyo"), group = "B2")[1, ])
d.al$aru.name <- d.al$group
f.al <- fl.luso("bar_activity.site", "AllDet;EPFU"); f.al$myso <- FALSE; f.al$all.detections <- TRUE
f.al[["40khzmyo"]] <- TRUE; f.al$plot.set <- "A1;B2"; f.al$pool <- FALSE
r.al <- batz.plot.bar_activity.site(data = d.al, fig.list = f.al, suntimes = st, aes.plotopts = aes.obs, dir.save = tempdir())
l.all <- ggplot2::layer_data(r.al$ggplots[[1]], 1); l.khz <- ggplot2::layer_data(r.al$ggplots[[1]], 2)
k1 <- l.khz[l.khz$alpha > 0, ]
stopifnot(nrow(k1) == 1, any(abs(l.all$xmin - k1$xmin) < 1e-9 & abs(l.all$xmax - k1$xmax) < 1e-9))
cat("40kHzMyo bar on its own site's bar: passed\n")

## ---------------------------------------------------------------------------
## 2026-11-13: batz.plotactivity_daily.count() merged into this function.
## Raw detections (one row per call file), no fig.list, no suntimes.
## ---------------------------------------------------------------------------
set.seed(3); n.raw <- 400
raw.det <- data.frame(filename = sprintf("OLMN1_202607%02d_%02d%02d00_000.wav", sample(1:28, n.raw, TRUE),
                                         sample(c(20:23, 0:4), n.raw, TRUE), sample(0:59, n.raw, TRUE)),
                      kpauto = sample(c("EPFU", "LABO", "NoID", ""), n.raw, TRUE, prob = c(.4, .3, .2, .1)),
                      monnight = format(as.Date("2026-07-01") + sample(0:27, n.raw, TRUE), "%m/%d/%Y"))
r.raw <- batz.plot.bar_activity.site(raw.det, spp.id = "kpauto", groupby.date = "monnight", dir.save = tempdir())
stopifnot(length(r.raw$ggplots) == 1, sum(r.raw$plots[[1]]$pd$observation.count) == n.raw)   # every row counted once
r.trim <- batz.plot.bar_activity.site(raw.det, spp.id = "kpauto", groupby.date = "monnight", trim.noid = TRUE,
                                         dir.save = tempdir(), y.scale = "custom", y.custom = "0;5;30;200")
stopifnot(sum(r.trim$plots[[1]]$pd$observation.count) == sum(!raw.det$kpauto %in% c("NoID", "")))
print(r.trim$ggplots[[1]])                                            # old daily.count plot: one bar per night
cat("raw detections (was batz.plotactivity_daily.count): passed\n")

## ---------------------------------------------------------------------------
## 2026-11-13: legend - detectors on one row, 40kHzMyo on the row below
## ---------------------------------------------------------------------------
lg.dir <- file.path(tempdir(), "legend_rows"); dir.create(lg.dir, showWarnings = FALSE)
for (k in c(3, 9)) {                                                  # 9 detectors wrap; 40kHzMyo stays below
  g.k <- paste0("Detector-", LETTERS[1:k])
  d.k <- do.call(rbind, lapply(g.k, function(x) transform(mk(c("All Detections", "40KHzMyo", "EPFU")), group = x, aru.name = x)))
  f.k <- f.al; f.k$plot.set <- paste(g.k, collapse = ";"); f.k$plot.name <- paste0("legend ", k, " detectors")
  r.k <- batz.plot.bar_activity.site(data = d.k, fig.list = f.k, suntimes = st, aes.plotopts = aes.obs, dir.save = lg.dir)
  b.k <- ggplot2::ggplot_build(r.k$ggplots[[1]])
  stopifnot(identical(as.character(b.k$plot$scales$get_scales("fill")$get_breaks()), g.k),               # fill legend: detectors only
            identical(as.character(b.k$plot$scales$get_scales("colour")$get_breaks()), "40kHzMyo"))       # second legend: 40kHzMyo
}
print(list.files(lg.dir))                                             # open the PNGs: detectors, then 40kHzMyo below
cat("legend rows: passed\n")

## ---------------------------------------------------------------------------
## 2026-11-19: legend.40khzmyo - "before" (default): 40kHzMyo key first, then
## the detectors, one row; "after": after them; "below": own row underneath
## ---------------------------------------------------------------------------
g.3 <- paste0("Detector-", LETTERS[1:3])
d.3 <- do.call(rbind, lapply(g.3, function(x) transform(mk(c("All Detections", "40KHzMyo", "EPFU")), group = x, aru.name = x)))
f.3 <- f.al; f.3$plot.set <- paste(g.3, collapse = ";"); f.3$plot.name <- "legend.40khzmyo"
for (pos in c("before", "after", "below")) {
  r.p <- batz.plot.bar_activity.site(data = d.3, fig.list = f.3, suntimes = st, aes.plotopts = aes.obs, dir.save = NULL, legend.40khzmyo = pos)
  gg <- r.p$ggplots[[1]]
  o.fill <- gg$scales$get_scales("fill")$guide$params$order
  o.col <- gg$scales$get_scales("colour")$guide$params$order
  if (is.null(o.fill)) { o.fill <- gg$scales$get_scales("fill")$guide$order; o.col <- gg$scales$get_scales("colour")$guide$order }
  stopifnot(if (pos == "before") o.col < o.fill else o.fill < o.col,
            identical(gg$theme$legend.box, if (pos == "below") "vertical" else "horizontal"))
  cat("legend.40khzmyo =", pos, ": ok\n")
}
r.p <- batz.plot.bar_activity.site(data = d.3, fig.list = f.3, suntimes = st, aes.plotopts = aes.obs, dir.save = NULL)
stopifnot(identical(r.p$ggplots[[1]]$theme$legend.box, "horizontal"))   # default: before, one row
cat("legend.40khzmyo: passed\n")

## ---------------------------------------------------------------------------
## 2026-11-19: $break.start / $break.end - failed-detector nights shaded (break.fill)
## ---------------------------------------------------------------------------
f.b <- f.3; f.b$break.start <- format(min(as.Date(d.3$date))); f.b$break.end <- format(min(as.Date(d.3$date)) + 1)
g.b <- batz.plot.bar_activity.site(data = d.3, fig.list = f.b, suntimes = st, aes.plotopts = aes.obs, dir.save = NULL)$ggplots[[1]]
stopifnot(class(g.b$layers[[1]]$geom)[1] == "GeomRect")                 # shading is the first (bottom) layer
f.b$break.end <- ""                                                    # unpaired: NOTE, nothing shaded
g.b <- batz.plot.bar_activity.site(data = d.3, fig.list = f.b, suntimes = st, aes.plotopts = aes.obs, dir.save = NULL)$ggplots[[1]]
stopifnot(class(g.b$layers[[1]]$geom)[1] != "GeomRect")   # bars are a kind of GeomRect too: the class itself is checked
cat("break.start / break.end: passed\n")

## ---- aru.list + $plot.set_label / $plot.set_color (2026-11-30, per Josh) --------------
## bars by $aru.name, coloured and labelled by $aru.label, with a legend
set.seed(1)
d.lab <- expand.grid(aru.name = c("A1", "A2", "A3", "B1"), date = format(seq(as.Date("2026-07-01"), as.Date("2026-07-05"), 1)),
                     spp.id = c("All Detections", "EPFU"), stringsAsFactors = FALSE)
d.lab$group <- d.lab$aru.name; d.lab$observation.count <- sample(1:20, nrow(d.lab), TRUE)
al.lab <- data.frame(aru.name = c("A1", "A2", "A3", "B1"), aru.label = c("North", "North", "South", "Bog"))
fl.lab <- data.frame(plot = TRUE, plot.type = "bar_activity.site", plot.name = "labels", facet.header = "sppid", facet.plot = TRUE,
                     facet.set = "AllDet;epfu", myso = FALSE, all.detections = TRUE, `40khzmyo` = FALSE, facet.label_format = "code4",
                     plot.set = "", pool = FALSE, date.format = "", date.start = "2026-07-01", date.end = "2026-07-05", xaxe.interval = 3,
                     plot.set_label = "TRUE", plot.set_color = "optional_#1b9e77", check.names = FALSE)   # "optional_..." = blank
## "TRUE": every $aru.label of aru.list
r.l1 <- batz.plot.bar_activity.site(d.lab, fig.list = fl.lab, aru.list = al.lab, dir.save = NULL)
p.l1 <- r.l1$plots[[1]]
stopifnot(identical(p.l1$label.levels, c("North", "South", "Bog")), setequal(unique(p.l1$pd$group.val), al.lab$aru.name))
## a list of labels (case ignored) and label=colour pairs: Bog is in the data range but not listed -> WARNING, not plotted
fl.l2 <- fl.lab; fl.l2$plot.set_label <- "north; South"; fl.l2$plot.set_color <- "South=red;North=blue"
out <- capture.output(r.l2 <- batz.plot.bar_activity.site(d.lab, fig.list = fl.l2, aru.list = al.lab, dir.save = NULL))
stopifnot(any(grepl("WARNING: Bog was not in the fig list but was in the data range so was not plotted, if wanted add to figlist", out)),
          identical(r.l2$plots[[1]]$label.colors, c(North = "blue", South = "red")), !"B1" %in% r.l2$plots[[1]]$pd$aru.name)
## $pool = TRUE: one bar per label; colours in $plot.set_label order, the rest from legend.groupval.colors
fl.l3 <- fl.l2; fl.l3$pool <- TRUE; fl.l3$plot.set_color <- "orange"
r.l3 <- batz.plot.bar_activity.site(d.lab, fig.list = fl.l3, aru.list = al.lab, dir.save = NULL)
stopifnot(identical(unique(r.l3$plots[[1]]$pd$group.val), "sum"), !isTRUE(r.l3$plots[[1]]$label.flag))   # $pool = TRUE = $plot.pool "sum": one bar, one colour (2026-12-26)
## no aru.list: the row is skipped (NOTE)
out <- capture.output(r.l4 <- batz.plot.bar_activity.site(d.lab, fig.list = fl.lab, dir.save = NULL))
stopifnot(length(r.l4$plots) == 0, any(grepl("no aru.list was given", out)))
cat("plot.set_label / plot.set_color: passed\n")

## ---- an ARU moved during the season: one colour per location (2026-11-30, per Josh) ----
## NWS03 = Gulf Dam (6/3-6/16), Childs Road (6/17-6/28), Pond 2 Spillway (6/29-7/12): label by night
d.mv <- expand.grid(aru.name = "NWS03", date = format(seq(as.Date("2026-06-03"), as.Date("2026-07-12"), 1)),
                    spp.id = "All Detections", stringsAsFactors = FALSE)
d.mv$group <- d.mv$aru.name; d.mv$observation.count <- 10
al.mv <- data.frame(aru.name = "NWS03", aru.label = c("Gulf Dam", "Childs Road", "Pond 2 Spillway"),
                    date.start = c("6/3/2026", "6/17/2026", "6/29/2026"), date.end = c("6/16/2026", "6/28/2026", "7/12/2026"))
fl.mv <- fl.lab; fl.mv$plot.set <- "NWS03"; fl.mv$facet.set <- "AllDet"; fl.mv$date.start <- "2026-06-03"; fl.mv$date.end <- "2026-07-12"
fl.mv$plot.set_label <- "TRUE"; fl.mv$plot.set_color <- '"grey"; "blue"; "green"'       # double quotes ignored
p.mv <- batz.plot.bar_activity.site(d.mv, fig.list = fl.mv, aru.list = al.mv, dir.save = NULL)$plots[[1]]
stopifnot(identical(p.mv$label.colors, c(`Gulf Dam` = "grey", `Childs Road` = "blue", `Pond 2 Spillway` = "green")),
          all(p.mv$pd$aru.label[p.mv$pd$date.parsed == as.Date("2026-06-20")] == "Childs Road"))
## no aru.list: the data's own $aru.label (e.g. from batz.generate.pltfr_bat.calls) is used
d.mv2 <- d.mv; d.mv2$aru.label <- ifelse(as.Date(d.mv2$date) < as.Date("2026-06-17"), "Gulf Dam", "Childs Road")
p.mv2 <- batz.plot.bar_activity.site(d.mv2, fig.list = fl.mv, dir.save = NULL)$plots[[1]]
stopifnot(identical(names(p.mv2$label.colors), c("Gulf Dam", "Childs Road")))
cat("moved ARU: passed\n")

## ---- $plot.set_label.header / $plot.set_border / $plot.set_border.header (2026-12-24, per Josh) ----
## two net ARUs a night: bar colour = $aru.site, border = $aru.label (one of the two black, the other none)
al.nb <- data.frame(aru.name = c("NET-1-A", "NET-1-B", "NET-2-A", "NET-2-C"), aru.label = c("Net A", "Net B", "Net A", "Net C"),
                    aru.site = c("Site 1", "Site 1", "Site 2", "Site 2"),
                    date.start = c("7/1/2026", "7/1/2026", "7/3/2026", "7/3/2026"), date.end = c("7/2/2026", "7/2/2026", "7/4/2026", "7/4/2026"))
d.nb <- do.call(rbind, lapply(1:4, function(i) expand.grid(aru.name = al.nb$aru.name[i], spp.id = c("All Detections", "EPFU", "40kHzMyo"), stringsAsFactors = FALSE,
          date = format(seq(as.Date(al.nb$date.start[i], "%m/%d/%Y"), by = 1, length.out = 2)))))
d.nb$group <- d.nb$aru.name; d.nb$observation.count <- ifelse(d.nb$spp.id == "All Detections", 20, 5)
d.nb$observation.count[d.nb$aru.name == "NET-2-A" & d.nb$date == "2026-07-04"] <- 0
fl.nb <- fl.lab; fl.nb$`40khzmyo` <- TRUE; fl.nb$date.start <- "2026-07-01"; fl.nb$date.end <- "2026-07-04"
fl.nb$plot.set_color <- "Site 1=blue;Site 2=orange"; fl.nb$plot.set_label.header <- "aru.site"; fl.nb$plot.set_border <- '"net a"'
r.nb <- batz.plot.bar_activity.site(d.nb, fig.list = fl.nb, aru.list = al.nb, dir.save = NULL)
p.nb <- r.nb$plots[[1]]; g.nb <- r.nb$ggplots[[1]]; b.nb <- ggplot2::ggplot_build(g.nb)
stopifnot(identical(p.nb$label.colors, c(`Site 1` = "blue", `Site 2` = "orange")), identical(p.nb$border, data.frame(label = "Net A", color = "black")))
l.nb <- b.nb$data[[length(b.nb$data)]]; f.nb <- b.nb$data[[1]]                              # border layer / coloured bars
stopifnot(all(is.na(l.nb$fill)), all(l.nb$colour == "black"), identical(round(l.nb$xmin, 6), round(f.nb$xmin, 6)), identical(l.nb$ymax, f.nb$ymax),
          sum(l.nb$linetype == "solid") == 2 * 4 - 2,                                          # Net A bars in 2 panels, not the two 0 bars
          all(tapply(l.nb$linetype == "solid", paste(l.nb$PANEL, round(l.nb$x)), sum) <= 1))   # never both bars of a night
sc.nb <- g.nb$scales$get_scales("linetype")
stopifnot(identical(sc.nb$breaks, c("Net A", "none: Net B, Net C")), sc.nb$name == "Border")
## a colour of its own, a label not in the plot (NOTE), the settings, and the border heading of data when aru.list has none
fl.nb2 <- fl.nb; fl.nb2$plot.set_border <- "Net A=red; Net B; Net Z"
out <- capture.output(r.nb2 <- batz.plot.bar_activity.site(d.nb, fig.list = fl.nb2, aru.list = al.nb, dir.save = NULL, bar.border.color = "grey20", bar.border.linewidth = 1, legend.border.title = "Net"))
stopifnot(any(grepl("$plot.set_border label(s) not in the plot: Net Z", out, fixed = TRUE)), identical(r.nb2$plots[[1]]$border$color, c("red", "grey20")),
          length(r.nb2$ggplots[[1]]$layers) == length(g.nb$layers) + 1, r.nb2$ggplots[[1]]$scales$get_scales("linetype")$name == "Net",
          all(ggplot2::ggplot_build(r.nb2$ggplots[[1]])$data[[3]]$linewidth == 1))
d.nb3 <- d.nb; d.nb3$net <- sub("^.*-", "", d.nb3$aru.name); fl.nb3 <- fl.nb; fl.nb3$plot.set_border <- "B; C"; fl.nb3$plot.set_border.header <- "net"
stopifnot(identical(batz.plot.bar_activity.site(d.nb3, fig.list = fl.nb3, aru.list = al.nb, dir.save = NULL)$plots[[1]]$border$label, c("B", "C")))
## no $plot.set_label: borders on side-by-side bars too; $pool = TRUE: NOTE, no border; blank / unknown heading: as before
fl.nb4 <- fl.nb; fl.nb4$plot.set_label <- ""; stopifnot(!is.null(batz.plot.bar_activity.site(d.nb, fig.list = fl.nb4, aru.list = al.nb, dir.save = NULL)$plots[[1]]$border))
fl.nb5 <- fl.nb; fl.nb5$pool <- TRUE; out <- capture.output(r.nb5 <- batz.plot.bar_activity.site(d.nb, fig.list = fl.nb5, aru.list = al.nb, dir.save = NULL))
stopifnot(is.null(r.nb5$plots[[1]]$border), any(grepl("$plot.set_border is not used with $plot.pool = \"sum\"", out, fixed = TRUE)))
fl.nb6 <- fl.nb; fl.nb6$plot.set_label.header <- "nope"; fl.nb6$plot.set_color <- ""; fl.nb6$plot.set_border <- ""
out <- capture.output(r.nb6 <- batz.plot.bar_activity.site(d.nb, fig.list = fl.nb6, aru.list = al.nb, dir.save = NULL))
stopifnot(any(grepl("'nope' is not a heading of aru.list or data", out, fixed = TRUE)), identical(r.nb6$plots[[1]]$label.levels, c("Net A", "Net B", "Net C")),
          is.null(r.nb6$plots[[1]]$border), is.null(r.nb6$ggplots[[1]]$scales$get_scales("linetype")))
cat("plot.set_label.header / plot.set_border: passed\n")

## ---- a setting that must have a value, blank or missing in aes.plotopts: the built-in value (2026-12-11) ----
## (an older pltop: facpan.numcol blank or no row -> facet_wrap(ncol = NA) error before)
po.nc <- Batz:::batz.db("plotopts.batz.plot.bar_activity.site")
po.nc$default.value[po.nc$parameter == "facpan.numcol"] <- ""
p.nc <- batz.plot.bar_activity.site(d.mv2, fig.list = fl.mv, aes.plotopts = po.nc, dir.save = NULL)
stopifnot(length(p.nc$plots) == 1)
po.nc2 <- po.nc; po.nc2$default.value[po.nc2$parameter == "facpan.numcol"] <- NA
p.nc2 <- batz.plot.bar_activity.site(d.mv2, fig.list = fl.mv, aes.plotopts = po.nc2, dir.save = NULL)
stopifnot(length(p.nc2$plots) == 1)
cat("blank facpan.numcol -> built-in value: passed\n")
