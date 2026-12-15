#' Mean nightly calls per ARU with evening temperature and a rain strip
#'
#' For each sun region, draws the mean number of observations per stationary
#' ARU per night (red bars) and the region's mobile detector (blue bars) as
#' species facets, like \code{\link{batz.plot.bar_activity.site}}, and adds
#' the night's maximum and minimum temperature between \code{temp.window}
#' (default 20:00 to midnight) on a secondary Y axis and a strip along the
#' top of every panel showing when it rained.
#'
#' @param data (required) Data frame of per-ARU, per-night counts, normally the output
#'   of \code{\link{batz.generate.pltfr_bat.calls}}: \code{$species} (or \code{$spp.id}), \code{$date}
#'   (the monitoring night; m/d/Y, Y-m-d or m/d/y), \code{$passes.total} (or
#'   \code{$observation.count}; old \code{$observations.count} /
#'   \code{$obs} also read, WARNING) and \code{$aru.name} (or
#'   \code{$group}). A \code{batz.generate.pltfr_bat.calls()} frame (it has
#'   \code{$aru.label}, \code{$passes.total} and \code{$aru.active_count})
#'   is read like \code{batz.generate_aru.mean()} output: \code{plot.set}
#'   picks the \code{$aru.label} (e.g. \code{"All ARUs"}) and each night's
#'   bar is \code{$passes.total / $aru.active_count}, the mean per active ARU.
#'   In other data, a row whose \code{$aru.name} lists more than one ARU
#'   (separated by ";") stops the function. Headers are matched ignoring case and "." / "_" / spaces.
#'   Or the output of \code{\link{batz.generate_aru.mean}} (it has
#'   \code{$species.mean} and \code{$aru.set}): each night's bar is its
#'   mean per active ARU as it is (no \code{n.detectors}, break or mobile
#'   bars); the fig.list \code{$plot.set} picks the \code{$set.name} (the
#'   data's only set when none matches), and when \code{$plot.set} is not a
#'   sun region of \code{aru.list}, its only sun region gives the dates and
#'   weather (NOTE).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aru.list (required) Data frame of the ARU deployments (an \verb{*arulist.csv}):
#'   \code{$aru.name}, \code{$aru.label}, \code{$sunregion},
#'   \code{$date.start}, \code{$date.end}. It says which ARUs are the
#'   stationary detectors of each sun region and sets the default date
#'   window (first \code{$date.start} to the night before the last
#'   \code{$date.end}).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param fig.list (optional, default = \code{fig.list} if that object is in your R session, else \code{NULL}) Optional, default \code{NULL}: one plot per sun region in
#'   \code{aru.list} that has data. Otherwise a data frame (or a \code{.csv}
#'   / \code{.xlsx} path, or a list holding \code{$fig.list}), one row per
#'   plot; only rows whose \code{$plot.type} is
#'   \code{"barline_meancalls.weather"} and whose \code{$plot} is TRUE are
#'   plotted. \code{$plot.set}: the sun region. \code{$plot.name}: plot
#'   title (blank: "<sun region> mean calls per ARU and weather").
#'   \code{$date.start}, \code{$date.end}: the window (blank: from
#'   \code{aru.list}). \code{$break.start}, \code{$break.end}: nights one
#'   detector was out (the mean is divided by one fewer; not shaded).
#'   Every other column is read as in
#'   \code{\link{batz.plot.bar_activity.site}} (e.g. \code{$facet.set},
#'   \code{$facet.label}, \code{$40khzmyo}, \code{$date.format},
#'   \code{$xaxe.interval}, \code{$y.scale}, \code{$y.custom},
#'   \code{$plot.dimensions}). A blank layout column takes the
#'   \code{aes.plotopts} row of the same name when it has a value (e.g.
#'   \code{facet.set}, \code{facet.label}), else the bar_activity.site fig.list
#'   template's value: \code{$facet.header}
#'   "sppid", \code{$facet.plot} TRUE, \code{$facet.set} "AllDet;NE",
#'   \code{$facet.label_format} "common_name", \code{$facet.label}
#'   "AllDet=All bats", \code{$all.detections} TRUE, \code{$myso} FALSE,
#'   \code{$40khzmyo} TRUE.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aes.plotopts (optional, default = \code{pltop.pooled} if that object is in your R session, else \code{NULL}) Optional, default \code{NULL} (the built-in
#'   \code{pltop.barline_meancalls.weather} settings). A data frame, or the
#'   path of a settings \code{.csv} or a pooled \code{.xlsx} (tab
#'   \verb{pltop.barline_meancalls.weather}), with \code{$parameter},
#'   \code{$default.value} and the \code{aes.style} column (headers matched
#'   ignoring case and "." / "_" / spaces, e.g. \code{default value}). A
#'   setting missing from it takes the built-in value (NOTE). See Details
#'   for the settings.
#' @param weather (required) Data frame of weather records, normally
#'   \code{$weatherstation.data} from
#'   \code{\link{batz.generate_weatherunderground.arulist}}: \code{$aru.name}
#'   (the ARUs the record is for; several separated by ";"), or, when there
#'   is no \code{$aru.name}, \code{$site} (the sun region; several separated
#'   by ";"), \code{$date.time} (station local
#'   time, \code{"YYYY-MM-DD HH:MM:SS"}), \code{$temperature.c} (or
#'   \code{$temperature.f}) and \code{$precipitation.mm_interval} (or
#'   \code{$precipitation.in_interval}; else \code{$precipitation.mm} /
#'   \code{$precipitation.in} as a running daily total).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param mobile.nights (optional, default = \code{NULL}) Optional data frame, default \code{NULL}:
#'   \code{$sunregion} and \code{$date} (m/d/Y, Y-m-d, Excel serial, several
#'   separated by ";"). Gives the sun region of a mobile detector whose name
#'   has no number (e.g. \code{"MOB"}, \code{"MOBILE"}): the region whose
#'   list holds that night.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{"new.project"}) Character, default \code{"new.project"}. First part
#'   of the file name; blank leaves it out.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in
#'   \code{dir.save}. \code{FALSE}: no files are saved; each plot is only
#'   printed (drawn). \code{"BOTH"}: each plot is saved and printed.
#'   \code{"print"}: nothing is saved; each plot is printed instead.
#'   \code{"generate <number>"}: nothing is saved; up to \code{<number>}
#'   plots are created as objects in the R global environment, named after
#'   the file they would have been saved as (without extension and time
#'   stamp); \code{"generate"} alone creates every plot.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the PNGs are
#'   saved in. \code{NULL}: nothing saved.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. The
#'   \code{aes.plotopts} column read before \code{$default.value}.
#' @param ... (optional) Settings typed into the call, named as the \code{aes.plotopts}
#'   \code{$parameter} rows (e.g. \code{n.detectors = 3},
#'   \code{temp.range = c(5, 30)}), or as settings of
#'   \code{\link{batz.plot.bar_activity.site}} (e.g.
#'   \code{legend.position = "bottom"}, \code{facpan.numcol = 2}), which
#'   are passed on. A vector is joined with ";". The old names
#'   \code{bar.mean.fill} / \code{bar.mobile.fill} are read as
#'   \code{legend.groupval.colors} (WARNING).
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
#' \strong{Settings} are read from the call (\code{...}), then the fig.list
#' row (a column of the same name), then \code{aes.plotopts}
#' (\code{aes.style} column, then \code{$default.value}), then the built-in
#' \code{pltop.barline_meancalls.weather} value. A setting with no row in
#' \code{aes.plotopts}, or blank in both its columns, uses the built-in value
#' (NOTE naming the missing rows); an \code{aes.plotopts} with none of
#' \code{n.detectors}, \code{temp.window}, \code{rain.windows} (e.g. another function's pltop tab, or a pooled .xlsx read with
#' \code{readxl::read_excel()}, which gives only its first tab) is not used
#' (NOTE). A \code{rain.windows} value that cannot be read as
#' \code{HH:MM-HH:MM;...} uses the built-in windows (NOTE):
#' \describe{
#'   \item{\code{n.detectors}}{Stationary detectors per sun region, default
#'     \code{3}; \code{"aru.list"} (old \code{"arulist"} also read) = the number of different
#'     \code{$aru.label} of the region in \code{aru.list}.}
#'   \item{\code{temp.window}}{Clock times, default \code{"20:00;24:00"}:
#'     the night's max and min temperature are taken from readings in this
#'     window on the night's date.}
#'   \item{\code{temp.range}}{Secondary Y axis limits (degrees C), e.g.
#'     \code{"5;30"}. Blank (default): from the smallest to the largest value
#'     of all plots in this call, rounded to 5, so they share one scale.}
#'   \item{\code{rain.windows}}{Default
#'     \code{"12:00-18:00;18:00-24:00;00:00-08:00"}, in night order. A window
#'     starting before 12:00 is on the next morning.}
#'   \item{\code{rain.min.mm}}{Default \code{1}: a window counts as rain when
#'     its total is more than this.}
#'   \item{\code{rain.colors}}{One per window, default
#'     \code{"lightblue;black;lightblue"}; \code{rain.none.color}, default
#'     \code{"white"}: no rain.}
#'   \item{\code{rain.multiple}}{Rain in more than one window: \code{"second"}
#'     (default; the second wet window in night order), \code{"first"} or
#'     \code{"last"}.}
#'   \item{\code{rain.caption}}{TRUE (default): a note under the plot
#'     explains the strip colours.}
#'   \item{\code{temp.max.linecolor}, \code{temp.min.linecolor}}{Colour of
#'     the nightly maximum and minimum temperature lines and points. Default
#'     \code{"red"}, \code{"blue"}. (Replace \code{temp.line.color}: given in
#'     the call it is used for both lines, WARNING; an old aes.plotopts row is
#'     not used, WARNING.)}
#'   \item{\code{temp.max.linetype}, \code{temp.min.linetype}}{Default
#'     \code{"solid"}, \code{"dashed"}.}
#'   \item{\code{yaxe.title.right}}{Right (temperature) axis title; blank =
#'     "Temperature <temp.window> (degrees C)".}
#'   \item{Every \code{\link{batz.plot.bar_activity.site}} setting}{The
#'     \code{pltop.barline_meancalls.weather} table holds all of
#'     batz.plot.bar_activity.site's settings, with the same names and
#'     defaults (panel layout, text sizes, X and Y axes, bar colours,
#'     legend, plot size and save settings), so the plot has the same
#'     size, panel order and look. Only \code{yaxe.title} has its own
#'     default: "Mean number of observations per ARU". The bar colours
#'     are \code{legend.groupval.colors} (default \code{"grey"}): the first for the
#'     mean bars, with or without mobile bars, the second for the mobile
#'     detector's bars (blank: \code{"#1f78b4"}) (old \code{bar.mean.fill} /
#'     \code{bar.mobile.fill} rows are read as \code{legend.groupval.colors} when
#'     that row is blank or missing, WARNING). The PNG is saved at
#'     \code{$plot.dimensions} (fig.list) when given, else
#'     \code{plot.width} + \code{ggsave.width.pad} by \code{plot.height} +
#'     \code{ggsave.height.pad}, as batz.plot.bar_activity.site saves.
#'     Panel names too long for the panels go on two lines, and the rain
#'     note is wrapped to the plot width.}
#' }
#'
#' \strong{Mean per ARU.} For each night in the window and each species, the
#' counts of the region's stationary ARUs (\code{data} rows whose ARU is in
#' \code{aru.list} for that sun region; no row = 0) are added and divided by
#' \code{n.detectors}, or \code{n.detectors - 1} on the nights from
#' \code{$break.start} to \code{$break.end}.
#'
#' \strong{Mobile.} A detector whose name contains "MOB" (any case, e.g.
#' "105059-MOB", "MOBILE105059", "MOB") is a mobile detector. Its sun region
#' is the number in its name, else the region from \code{mobile.nights}; a
#' mobile with no region is left out (NOTE). Its counts are drawn as they
#' are, as \verb{<sun region>-MOB}.
#'
#' \strong{Weather.} \code{weather} rows whose \code{$aru.name} lists an
#' ARU of the sun region (from \code{aru.list}) are used; when \code{weather}
#' has no \code{$aru.name}, rows whose \code{$site} lists the sun region.
#' Names are matched ignoring case and spaces around ";". Temperature in F is converted to C, precipitation in
#' inches to mm. A night with no temperature readings in \code{temp.window}
#' has no temperature point.
#'
#' \strong{File name.}
#' \verb{[<project.name>_]barline_meancalls.weather_<sun region>_<YYYYMMDD>to<YYYYMMDD>_<TIMESTAMP>.png}.
#'
#' @return Invisibly, a list: \code{$plots} (named by sun region, the ggplot
#'   objects), \code{$data} (the plotted bars: \code{$sunregion},
#'   \code{$spp.id}, \code{$date}, \code{$observation.count} (mean, or the
#'   mobile's count), \code{$group}, \code{$detectors}), \code{$nights} (one
#'   row per sun region and night: \code{$sunregion}, \code{$date},
#'   \code{$temperature.max}, \code{$temperature.min}, the rain total of
#'   each window (\verb{$rain.mm_<start>to<end>}, e.g.
#'   \code{$rain.mm_1200to1800}), \code{$rain} (the window shown, or
#'   "none") and \code{$rain.window} (its number)), and
#'   \code{$files}.
#'
#' @seealso \code{\link{batz.plot.bar_activity.site}},
#'   \code{\link{batz.plot.line_weather.average}}
#'
#' @examples
#' \dontrun{
#' bats <- read.csv("plfr.NA.bat.csv")
#' weather <- read.csv("weather.csv")
#' aru.list <- read.csv("NA-Bat_20261118173904.arulist.csv")
#' batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = aru.list, project.name = "NA-Bat")
#'
#' # outages and mobile nights from a fig.list
#' fl <- data.frame(plot = TRUE, plot.type = "barline_meancalls.weather", plot.set = "1079",
#'                  date.start = "7/17/2026", date.end = "8/17/2026",
#'                  break.start = "7/19/2026", break.end = "7/30/2026")
#' batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = aru.list, fig.list = fl,
#'                                     mobile.nights = data.frame(sunregion = "107802", date = "7/20/2026"))
#' }
#' @section Axis labels:
#' Axis labels that would overlap are left out
#' (\code{ggplot2::guide_axis(check.overlap = TRUE)} on the X and Y axes, and
#' on the second axis when there is one): the first and last labels are
#' kept first, then the middle one, then the labels between them.
#'
#' @export
batz.plot.barline_meancalls.weather <- function(data,
                                                aru.list,
                                                fig.list = batz.util_session.default("fig.list", NULL),
                                                aes.plotopts = batz.util_session.default("pltop.pooled", NULL),
                                                weather,
                                                mobile.nights = NULL,
                                                project.name = batz.util_session.default("project.name", "new.project"),
                                                save.auto = TRUE,
                                                dir.save = getwd(),
                                                aes.style = "override.value",
                                                ...,
                                                beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.plot.barline_meancalls.weather")
  if (!missing(weather) && util_is.layered(weather)) weather <- util_df.layer(weather, "weather", "batz.plot.barline_meancalls.weather")
  if (!missing(aru.list) && util_is.layered(aru.list)) aru.list <- util_df.layer(aru.list, "aru.list", "batz.plot.barline_meancalls.weather")
  if (util_is.layered(fig.list)) fig.list <- util_df.layer(fig.list, "fig.list", "batz.plot.barline_meancalls.weather", need = c("plot", "plot.type", "plot.set"))
  if (util_is.layered(mobile.nights)) mobile.nights <- util_df.layer(mobile.nights, "mobile.nights", "batz.plot.barline_meancalls.weather")
  FN <- "batz.plot.barline_meancalls.weather"
  PLOT.TYPE <- "barline_meancalls.weather"
  FIG.LIST.REQUIRED <- c("plot", "plot.type", "plot.set")
  FIG.LIST.OPTIONAL <- c("plot.name", "date.start", "date.end", "date.interval", "break.start", "break.end")
  sv <- util_saver(save.auto, FN, plot = TRUE)
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop(FN, ' needs the ggplot2 package: install.packages("ggplot2")', call. = FALSE)
  dots <- plotutil_dots(...)
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, FN)
  po.builtin <- tryCatch(batz.db(paste0("plotopts.", FN)), error = function(e) NULL)   # built-in pltop.barline_meancalls.weather
  ## standard headers (e.g. "default value" / "Default.Value" -> default.value), so the values are read and the
  ## built-in rows added below land in aes.plotopts' own columns
  if (is.data.frame(aes.plotopts)) aes.plotopts <- canonicalize.headers(aes.plotopts, c("parameter", "default.value", "override.value"))$df
  po <- if (is.data.frame(aes.plotopts)) aes.plotopts else po.builtin
  if (is.data.frame(aes.plotopts) && is.data.frame(po.builtin)) {     # a setting missing from aes.plotopts: the built-in value
    has <- if ("parameter" %in% names(po)) plotutil_param_key(po$parameter) else character(0)
    gone <- as.character(po.builtin$parameter)[!plotutil_param_key(po.builtin$parameter) %in% has]
    if (!any(plotutil_param_key(c("n.detectors", "temp.window", "rain.windows")) %in% has)) {   # not this function's table
      cat(sprintf("NOTE: %s - aes.plotopts has none of this function's own settings (n.detectors, temp.window, rain.windows): is it another function's pltop tab, or a pooled .xlsx read with read_excel() (only its first tab)? - the built-in settings are used.\n", FN))
      po <- po.builtin
    } else if (length(gone))
      cat(sprintf("NOTE: %s - aes.plotopts has no row for %s - the built-in value(s) used.\n", FN, paste(gone, collapse = ", ")))
  }
  ## the bar settings are batz.plot.bar_activity.site's own (same names and defaults); only the rest are this function's
  po.site <- tryCatch(batz.db("plotopts.batz.plot.bar_activity.site"), error = function(e) NULL)
  own <- setdiff(as.character(po.builtin$parameter), as.character(po.site$parameter))   # weather / mean settings
  old.fill <- intersect(c("bar.mean.fill", "bar.mobile.fill"), names(dots))           # replaced by legend.groupval.colors
  if (length(old.fill)) {
    if (is.null(dots$legend.groupval.colors))
      dots$legend.groupval.colors <- paste(c(if (!is.null(dots$bar.mean.fill)) dots$bar.mean.fill else "gray70",
                                             if (!is.null(dots$bar.mobile.fill)) dots$bar.mobile.fill else "#1f78b4"), collapse = ";")
    cat(sprintf("WARNING: %s - %s replaced by legend.groupval.colors (\"<mean bars>;<mobile bars>\") - used as legend.groupval.colors = \"%s\".\n",
                FN, paste(old.fill, collapse = " / "), dots$legend.groupval.colors))
    dots[old.fill] <- NULL
  }
  blank <- function(x) is.null(x) || length(x) == 0 || all(is.na(x)) || all(!nzchar(trimws(as.character(x)))) || identical(toupper(trimws(as.character(x[1]))), "NA")
  ## old temp.line.color (one colour for both temperature lines): replaced by temp.max.linecolor / temp.min.linecolor
  if (!is.null(dots$temp.line.color)) {
    for (h in c("temp.max.linecolor", "temp.min.linecolor")) if (is.null(dots[[h]])) dots[[h]] <- dots$temp.line.color
    cat(sprintf("WARNING: %s - temp.line.color replaced by temp.max.linecolor / temp.min.linecolor - \"%s\" used for both lines.\n", FN, dots$temp.line.color))
    dots$temp.line.color <- NULL
  } else if (is.data.frame(aes.plotopts) && !blank(plotutil_po_value(po, aes.style, "temp.line.color")))
    cat(sprintf("WARNING: %s - aes.plotopts row temp.line.color is not used (replaced by temp.max.linecolor / temp.min.linecolor; built-in or aes.plotopts values used).\n", FN))
  ## fig.list layout columns also read from aes.plotopts rows (call > fig.list > aes.plotopts > template value)
  PO.LAYOUT <- c("facet.header", "facet.plot", "facet.set", "facet.label_format", "facet.label", "all.detections", "myso", "40khzmyo")
  ## old bar.mean.fill / bar.mobile.fill rows in aes.plotopts: read as legend.groupval.colors (when not given otherwise)
  if (is.data.frame(aes.plotopts) && is.null(dots$legend.groupval.colors)) {
    f.mean <- plotutil_po_value(po, aes.style, "bar.mean.fill"); f.mob <- plotutil_po_value(po, aes.style, "bar.mobile.fill")
    g.own <- plotutil_po_value(po, aes.style, "legend.groupval.colors")
    if ((!blank(f.mean) || !blank(f.mob)) && blank(g.own)) {
      dots$legend.groupval.colors <- paste(c(if (!blank(f.mean)) f.mean else "gray70", if (!blank(f.mob)) f.mob else "#1f78b4"), collapse = ";")
      cat(sprintf("WARNING: %s - aes.plotopts rows bar.mean.fill / bar.mobile.fill replaced by legend.groupval.colors (\"<mean bars>;<mobile bars>\") - used as legend.groupval.colors = \"%s\".\n",
                  FN, dots$legend.groupval.colors))
    }
  }
  ## the table handed to batz.plot.bar_activity.site: aes.plotopts, plus the built-in rows it lacks
  po.bar <- po
  if (is.data.frame(po.bar) && is.data.frame(po.builtin) && !identical(po.bar, po.builtin)) {
    add <- po.builtin[!plotutil_param_key(po.builtin$parameter) %in% plotutil_param_key(po.bar$parameter), , drop = FALSE]
    if (nrow(add)) {
      for (h in setdiff(names(po.bar), names(add))) add[[h]] <- NA
      for (h in setdiff(names(add), names(po.bar))) po.bar[[h]] <- NA
      po.bar <- rbind(po.bar, add[names(po.bar)])
    }
  }
  setting <- function(job, k) {                                   # call > fig.list > plotopts
    if (!is.null(dots[[k]])) return(paste(as.character(dots[[k]]), collapse = ";"))
    if (!is.null(job) && k %in% names(job) && !blank(job[[k]])) return(as.character(job[[k]][1]))
    v <- plotutil_po_value(po, aes.style, k)
    if ((is.null(v) || blank(v)) && !identical(po, po.builtin)) v <- plotutil_po_value(po.builtin, aes.style, k)   # then the built-in value
    if (is.null(v)) NA_character_ else v
  }
  splt <- function(v) { x <- trimws(unlist(strsplit(as.character(v), ";", fixed = TRUE))); x[nzchar(x)] }
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  pick <- function(df, cands) { k <- key(names(df)); for (cc in cands) { i <- match(key(cc), k); if (!is.na(i)) return(names(df)[i]) }; NA_character_ }
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  rdate <- function(v) {                                          # Excel serial, Y-m-d, m/d/Y, m/d/y
    v <- trimws(as.character(v)); out <- as.Date(rep(NA_character_, length(v)))
    n <- suppressWarnings(as.numeric(v)); i <- !is.na(n) & n > 20000 & n < 80000
    out[i] <- as.Date(n[i], origin = "1899-12-30")
    for (f in c("%Y-%m-%d", "%m/%d/%Y", "%m/%d/%y", "%Y/%m/%d")) { j <- is.na(out) & nzchar(v); if (any(j)) out[j] <- as.Date(sub(" .*$", "", v[j]), format = f) }
    out
  }
  clock <- function(s) { p <- num(strsplit(trimws(s), ":", fixed = TRUE)[[1]]); p[1] + if (length(p) > 1) p[2] / 60 else 0 }

  ## ---- inputs ------------------------------------------------------------------
  if (!is.data.frame(data) || !nrow(data)) stop(FN, ": data must be a data frame with rows.", call. = FALSE)
  if (!("species.mean" %in% tolower(names(data)))) data <- util_count.header(data, FN)   # old $observations.count / $obs (WARNING)
  if (!is.data.frame(weather) || !nrow(weather)) stop(FN, ": weather must be a data frame with rows.", call. = FALSE)
  if (!is.data.frame(aru.list) || !nrow(aru.list)) stop(FN, ": aru.list must be a data frame with rows.", call. = FALSE)
  cd <- list(spp = pick(data, c("spp.id", "sppid", "species")), date = pick(data, c("date", "date.monitoringnight")),
             obs = pick(data, c("observation.count", "species.mean", "passes.total")), aru = pick(data, c("aru.name", "aru", "group", "set.name")))
  cw <- list(site = pick(weather, c("aru.name", "site")), st = pick(weather, "station.code"), dt = pick(weather, "date.time"), tc = pick(weather, "temperature.c"),
             tf = pick(weather, "temperature.f"), pmi = pick(weather, "precipitation.mm_interval"),
             pii = pick(weather, "precipitation.in_interval"), pm = pick(weather, "precipitation.mm"), pin = pick(weather, "precipitation.in"))
  ca <- list(aru = pick(aru.list, "aru.name"), lab = pick(aru.list, "aru.label"), sr = pick(aru.list, "sunregion"),
             d0 = pick(aru.list, "date.start"), d1 = pick(aru.list, "date.end"))
  mh <- function(pre, nm, cols) { m <- nm[is.na(unlist(cols))]; if (length(m)) paste0(pre, " $", m) else character(0) }
  miss <- c(mh("data", c("spp.id", "date", "observation.count", "aru.name"), cd),
            mh("weather", c("aru.name (or $site)", "date.time"), list(cw$site, cw$dt)),
            if (is.na(cw$tc) && is.na(cw$tf)) "weather $temperature.c (or $temperature.f)",
            if (all(is.na(c(cw$pmi, cw$pii, cw$pm, cw$pin)))) "weather $precipitation.mm_interval (or $precipitation.mm)",
            mh("aru.list", c("aru.name", "aru.label", "sunregion", "date.start", "date.end"), ca))
  if (length(miss)) stop(FN, ": missing headers: ", paste(miss, collapse = ", "), call. = FALSE)
  ## batz.generate.pltfr_bat.calls output: one set per $aru.label (e.g. "All ARUs"); bar = $passes.total / $aru.active_count
  calls.in <- !is.na(pick(data, "passes.total")) && !is.na(pick(data, "aru.active_count")) && !is.na(pick(data, "aru.label"))
  if (calls.in) cd$aru <- pick(data, "aru.label")
  b <- data.frame(spp = as.character(data[[cd$spp]]), date = rdate(data[[cd$date]]), obs = num(data[[cd$obs]]),
                  aru = trimws(as.character(data[[cd$aru]])), stringsAsFactors = FALSE)
  multi <- grepl(";", b$aru, fixed = TRUE)
  if (!calls.in && any(multi)) stop(FN, ": data rows list more than one ARU in $", cd$aru, " (e.g. '", b$aru[multi][1], "') - each bar needs one ARU per row: ",
                       "run batz.generate.pltfr_bat.calls() with one ARU per $aru.label (groupby.heading = \"aru.label\", no shared labels), ",
                       "or use batz.generate_aru.mean() output.", call. = FALSE)
  if (any(is.na(b$date))) { cat(sprintf("NOTE: %s - %d data row(s) with an unreadable $date dropped.\n", FN, sum(is.na(b$date)))); b <- b[!is.na(b$date), ] }
  b$obs[is.na(b$obs)] <- 0
  ## batz.generate_aru.mean output: already the mean per active ARU, one set per $set.name
  mean.in <- !is.na(pick(data, "species.mean")) && !is.na(pick(data, "aru.set"))
  if (calls.in) {
    b$det <- num(data[[pick(data, "aru.active_count")]])
    b$obs <- ifelse(!is.na(b$det) & b$det > 0, b$obs / b$det, 0)
    b <- b[!is.na(b$date), , drop = FALSE]
    mean.in <- TRUE
    cat(sprintf("NOTE: %s - data is batz.generate.pltfr_bat.calls output: plot.set picks the $aru.label; each night's bar is $passes.total / $aru.active_count (mean per active ARU); n.detectors, $break.start / $break.end and mobile detectors are not used.\n", FN))
  } else if (mean.in) {
    dc <- pick(data, "detectors")
    b$det <- if (!is.na(dc)) num(data[[dc]]) else vapply(strsplit(as.character(data[[pick(data, "aru.active")]]), ";", fixed = TRUE),
                                                           function(v) sum(nzchar(trimws(v))), numeric(1))
    b <- b[!is.na(b$date), , drop = FALSE]
    cat(sprintf("NOTE: %s - data is batz.generate_aru.mean output: each night's bar is its mean per active ARU ($observation.count = $species.mean); n.detectors, $break.start / $break.end and mobile detectors are not used.\n", FN))
  }
  al <- data.frame(aru = trimws(as.character(aru.list[[ca$aru]])), lab = as.character(aru.list[[ca$lab]]),
                   sr = trimws(as.character(aru.list[[ca$sr]])), d0 = rdate(aru.list[[ca$d0]]), d1 = rdate(aru.list[[ca$d1]]) - 1,
                   stringsAsFactors = FALSE)
  ## weather: local clock time read from the text, values in C and mm (interval)
  wt <- as.character(weather[[cw$dt]])
  by.aru <- key(cw$site) == key("aru.name")                     # weather matched by $aru.name, else by $site
  wd <- data.frame(site = as.character(weather[[cw$site]]), date = as.Date(substr(wt, 1, 10)),
                   hour = num(substr(wt, 12, 13)) + num(substr(wt, 15, 16)) / 60,
                   temp = if (!is.na(cw$tc)) num(weather[[cw$tc]]) else (num(weather[[cw$tf]]) - 32) * 5 / 9, stringsAsFactors = FALSE)
  wd$rain <- if (!is.na(cw$pmi)) num(weather[[cw$pmi]]) else if (!is.na(cw$pii)) num(weather[[cw$pii]]) * 25.4 else {
    tot <- if (!is.na(cw$pm)) num(weather[[cw$pm]]) else num(weather[[cw$pin]]) * 25.4
    stn <- if (!is.na(cw$st)) as.character(weather[[cw$st]]) else wd$site   # running total per station
    o <- order(stn, wt); r <- tot
    r[o] <- stats::ave(tot[o], stn[o], wd$date[o], FUN = function(p) { ok <- !is.na(p); if (any(ok)) p[ok] <- pmax(0, c(p[ok][1], diff(p[ok]))); p })
    r
  }
  wd <- wd[!is.na(wd$date), , drop = FALSE]

  ## ---- mobile detectors -------------------------------------------------------------
  b$mob <- !mean.in & grepl("mob", b$aru, ignore.case = TRUE)
  b$region <- if (mean.in) b$aru else al$sr[match(b$aru, al$aru)]
  b$region[b$mob] <- ifelse(grepl("[0-9]", b$aru[b$mob]), gsub("[^0-9]", "", b$aru[b$mob]), NA)
  mn <- list()
  if (is.data.frame(mobile.nights) && nrow(mobile.nights)) {
    ms <- pick(mobile.nights, "sunregion"); md <- pick(mobile.nights, "date")
    if (is.na(ms) || is.na(md)) stop(FN, ": mobile.nights needs $sunregion and $date.", call. = FALSE)
    for (i in seq_len(nrow(mobile.nights))) {
      r <- trimws(as.character(mobile.nights[[ms]][i]))
      mn[[r]] <- c(mn[[r]], format(rdate(splt(mobile.nights[[md]][i]))))
    }
  }
  nonum <- which(b$mob & is.na(b$region))
  for (i in nonum) { hit <- names(mn)[vapply(mn, function(d) format(b$date[i]) %in% d, logical(1))]; if (length(hit) == 1) b$region[i] <- hit }
  lost <- unique(b$aru[b$mob & is.na(b$region) & b$obs > 0])
  if (length(lost)) cat(sprintf("NOTE: %s - mobile detector(s) with no sun region (no number in the name and no matching mobile.nights): %s - left out.\n",
                                FN, paste(lost, collapse = ", ")))
  unk <- if (mean.in) character(0) else unique(b$aru[!b$mob & is.na(b$region)])
  if (length(unk)) cat(sprintf("NOTE: %s - ARU(s) in data but not in aru.list - left out: %s\n", FN, paste(unk, collapse = ", ")))

  ## ---- fig.list rows ----------------------------------------------------------------
  if (is.null(fig.list)) {
    regs <- if (mean.in) unique(b$aru) else unique(al$sr[al$sr %in% b$region[!b$mob]])
    jobs <- lapply(regs, function(r) list(plot.set = r))
    cat(sprintf("NOTE: %s - no fig.list: one plot per sun region with data (%s).\n", FN, paste(regs, collapse = ", ")))
  } else {
    fl <- plotutil_figlist_na(fig.list)
    if (!"plot.type" %in% names(fl) || !"plot.set" %in% names(fl)) stop(FN, ": fig.list needs $plot.type and $plot.set.", call. = FALSE)
    keep <- trimws(fl$plot.type) %in% c(PLOT.TYPE, FN) & (if ("plot" %in% names(fl)) toupper(trimws(as.character(fl$plot))) %in% c("TRUE", "1") else TRUE)
    if (!any(keep)) cat(sprintf("NOTE: %s - no fig.list row with $plot = TRUE and $plot.type = \"%s\".\n", FN, PLOT.TYPE))
    jobs <- lapply(which(keep), function(i) as.list(fl[i, , drop = FALSE]))
  }

  ## ---- one plot per row: mean per ARU + mobile bars ----------------------------------
  out <- list(); nights.all <- list(); data.all <- list()
  for (job in jobs) {
    r <- trimws(as.character(job$plot.set)[1])
    if (mean.in) {                                                # the set: $set.name = plot.set, else the data's only set
      sets <- unique(b$aru)
      set.r <- sets[key(sets) == key(r)]
      if (!length(set.r) && length(sets) == 1) {
        set.r <- sets
        cat(sprintf("NOTE: %s - plot.set '%s': data has one set ('%s') - used.\n", FN, r, sets))
      }
      if (!length(set.r)) { cat(sprintf("NOTE: %s - plot.set '%s' is not a %s of data (%s) - skipped.\n", FN, r, if (calls.in) "$aru.label" else "$set.name", paste(sets, collapse = ", "))); next }
      set.r <- set.r[1]
      if (!r %in% al$sr) {                                        # sun region for the window and weather
        srs <- unique(al$sr[!is.na(al$sr) & nzchar(al$sr)])
        if (length(srs) == 1) { cat(sprintf("NOTE: %s - plot.set '%s' is not a $sunregion of aru.list - its only sun region '%s' is used for the dates and weather.\n", FN, r, srs)); r <- srs }
      }
    }
    ar <- al[al$sr == r, , drop = FALSE]
    if (!nrow(ar)) { cat(sprintf("NOTE: %s - sun region '%s' is not in aru.list - skipped.\n", FN, r)); next }
    ds <- if (!blank(job$date.start)) rdate(job$date.start) else min(ar$d0, na.rm = TRUE)
    de <- if (!blank(job$date.end)) rdate(job$date.end) else max(ar$d1, na.rm = TRUE)
    if (is.na(ds) || is.na(de) || de < ds) { cat(sprintf("NOTE: %s - sun region %s: no usable date window - skipped.\n", FN, r)); next }
    nights <- seq(ds, de, by = "day")
    nd <- setting(job, "n.detectors")
    n.det <- if (!blank(nd) && tolower(nd) %in% c("aru.list", "arulist")) length(unique(ar$lab)) else { v <- num(nd); if (is.na(v)) 3 else v }
    den <- rep(n.det, length(nights))
    bs <- if (!blank(job$break.start)) rdate(splt(job$break.start)) else as.Date(character(0))
    be <- if (!blank(job$break.end)) rdate(splt(job$break.end)) else as.Date(character(0))
    if (length(bs) && length(bs) == length(be)) for (k in seq_along(bs)) den[nights >= bs[k] & nights <= be[k]] <- n.det - 1
    sta <- if (mean.in) b[b$aru == set.r & b$date %in% nights, , drop = FALSE] else b[!b$mob & b$aru %in% ar$aru & b$date %in% nights, , drop = FALSE]
    if (!nrow(sta)) { cat(sprintf("NOTE: %s - sun region %s: no data in the window - skipped.\n", FN, r)); next }
    tot <- stats::aggregate(obs ~ date + spp, sta, sum)
    grid <- expand.grid(date = nights, spp = unique(sta$spp), stringsAsFactors = FALSE)
    grid$obs <- tot$obs[match(paste(grid$date, grid$spp), paste(tot$date, tot$spp))]; grid$obs[is.na(grid$obs)] <- 0
    grid$det <- den[match(grid$date, nights)]
    if (mean.in) {                                                # already a mean: divided by 1, detectors = active ARUs
      grid$det <- sta$det[match(grid$date, sta$date)]; grid$det[is.na(grid$det)] <- 0
      grid$obs <- grid$obs * grid$det; grid$obs[grid$det == 0] <- 0
      grid$det[grid$det == 0] <- 1
    }
    mob <- b[b$mob & b$region %in% r & b$date %in% nights & b$obs > 0, , drop = FALSE]
    if (nrow(mob)) mob <- stats::aggregate(obs ~ date + spp, mob, sum)
    lab.r <- if (mean.in) set.r else r                             # $aru.label for fig.list $plot.set_label (e.g. "All ARUs")
    d2 <- rbind(data.frame(spp.id = grid$spp, date = format(grid$date), observation.count = grid$obs / grid$det, group = r,
                           aru.label = lab.r, detectors = grid$det, stringsAsFactors = FALSE),
                if (nrow(mob)) data.frame(spp.id = mob$spp, date = format(mob$date), observation.count = mob$obs,
                                          group = paste0(r, "-MOB"), aru.label = paste(lab.r, "mobile"), detectors = 1, stringsAsFactors = FALSE))
    data.all[[r]] <- cbind(sunregion = r, d2)

    ## weather per night
    want <- tolower(if (by.aru) ar$aru else r)                    # the region's ARUs, or the region itself
    ws <- wd[vapply(strsplit(wd$site, ";", fixed = TRUE), function(s) any(tolower(trimws(s)) %in% want), logical(1)), , drop = FALSE]
    if (!nrow(ws)) cat(sprintf("NOTE: %s - sun region %s: no weather rows whose %s.\n", FN, r,
                               if (by.aru) "$aru.name lists one of its ARUs" else "$site lists it"))
    tw <- vapply(splt(setting(job, "temp.window")), clock, numeric(1)); if (length(tw) != 2 || anyNA(tw)) tw <- c(20, 24)
    rws <- splt(setting(job, "rain.windows"))
    rw <- lapply(rws, function(x) vapply(strsplit(x, "-", fixed = TRUE)[[1]], clock, numeric(1)))
    if (!length(rw) || any(vapply(rw, function(w) length(w) != 2 || anyNA(w), logical(1)))) {
      rws.def <- splt(plotutil_po_value(po.builtin, aes.style, "rain.windows"))
      if (!length(rws.def)) rws.def <- c("12:00-18:00", "18:00-24:00", "00:00-08:00")
      cat(sprintf("NOTE: %s - rain.windows '%s' could not be read (use HH:MM-HH:MM;HH:MM-HH:MM;...) - %s used.\n",
                  FN, paste(rws, collapse = ";"), paste(rws.def, collapse = ";")))
      rws <- rws.def
      rw <- lapply(rws, function(x) vapply(strsplit(x, "-", fixed = TRUE)[[1]], clock, numeric(1)))
    }
    rmin <- num(setting(job, "rain.min.mm")); if (is.na(rmin)) rmin <- 1
    rlab <- rws
    nt <- do.call(rbind, lapply(nights, function(n) {
      tv <- ws$temp[ws$date == n & ws$hour >= tw[1] & ws$hour < tw[2]]
      tots <- vapply(rw, function(w) {
        dd <- if (w[1] < 12) n + 1 else n                              # a window starting before noon: next morning
        sum(ws$rain[ws$date == dd & ws$hour >= w[1] & ws$hour < w[2]], na.rm = TRUE)
      }, numeric(1))
      wet <- which(tots > rmin)
      how <- tolower(setting(job, "rain.multiple"))
      pickw <- if (!length(wet)) NA else if (length(wet) == 1) wet else switch(how, first = wet[1], last = wet[length(wet)], wet[2])
      data.frame(sunregion = r, date = n, temperature.max = if (any(!is.na(tv))) max(tv, na.rm = TRUE) else NA_real_,
                 temperature.min = if (any(!is.na(tv))) min(tv, na.rm = TRUE) else NA_real_,
                 t(stats::setNames(round(tots, 2), paste0("rain.mm_", gsub(":", "", gsub("-", "to", rlab))))),
                 rain = if (is.na(pickw)) "none" else rlab[pickw], rain.window = pickw, check.names = FALSE, stringsAsFactors = FALSE)
    }))
    nights.all[[r]] <- nt
    out[[r]] <- list(job = job, d2 = d2, nights = nt, ds = ds, de = de, mob = nrow(mob) > 0)
  }
  if (!length(out)) return(invisible(list(plots = list(), data = data.frame(), nights = data.frame(), files = character(0))))

  ## ---- one temperature scale for every plot of this call ---------------------------------
  t.all <- unlist(lapply(out, function(o) c(o$nights$temperature.max, o$nights$temperature.min)))
  tr0 <- setting(NULL, "temp.range")
  t.sc <- if (!blank(tr0)) range(num(splt(tr0))) else if (any(!is.na(t.all)))
    c(floor(min(t.all, na.rm = TRUE) / 5) * 5, ceiling(max(t.all, na.rm = TRUE) / 5) * 5) else c(0, 30)
  if (diff(t.sc) <= 0) t.sc <- t.sc + c(-5, 5)
  cat(sprintf("NOTE: %s - temperature axis %s to %s C (all plots).\n", FN, t.sc[1], t.sc[2]))

  ## ---- draw ------------------------------------------------------------------------------
  pass <- setdiff(names(dots), own)                               # the bar settings go to batz.plot.bar_activity.site
  plots <- list(); files <- character(0)
  for (r in names(out)) {
    o <- out[[r]]; job <- o$job
    g1 <- function(k) setting(job, k)
    ## the fig.list row for batz.plot.bar_activity.site: this row's own columns (same meaning there), with
    ## the sun region's mean (and mobile) groups; blank layout columns take the fig.list template's values
    fl1 <- as.data.frame(lapply(job, function(x) as.character(x)[1]), check.names = FALSE, stringsAsFactors = FALSE)
    fl1 <- fl1[setdiff(names(fl1), c(own, "plot", "plot.type", "plot.set", "plot.group", "pool", "date.start", "date.end"))]
    fl1 <- cbind(data.frame(plot = TRUE, plot.type = "bar_activity.site",
                            plot.set = paste(c(r, if (o$mob) paste0(r, "-MOB")), collapse = ";"), plot.group = "group", pool = FALSE,
                            date.start = format(o$ds, "%m/%d/%Y"), date.end = format(o$de, "%m/%d/%Y"),
                            check.names = FALSE, stringsAsFactors = FALSE), fl1)
    lay <- c(plot.name = paste(r, "mean calls per ARU and weather"), facet.header = "sppid", facet.plot = "TRUE",
             facet.set = "AllDet;NE", facet.label_format = "common_name", facet.label = "AllDet=All bats",
             all.detections = "TRUE", myso = "FALSE", `40khzmyo` = "TRUE", date.format = NA, xaxe.interval = NA)
    ## blank layout columns: the aes.plotopts row (e.g. an older pltop's facet.set), else the template value
    for (h in names(lay)) if (!h %in% names(fl1) || blank(fl1[[h]])) {
      v <- if (h %in% PO.LAYOUT && is.data.frame(aes.plotopts)) plotutil_po_value(po, aes.style, h) else NULL
      fl1[[h]] <- if (!is.null(v) && !blank(v)) v else lay[[h]]
    }
    ## bar colours: legend.groupval.colors, the first for the mean bars (with or without mobile bars),
    ## the second for the mobile bars (blank: #1f78b4)
    gvc <- splt(g1("legend.groupval.colors")); if (!length(gvc)) gvc <- "grey"
    if (length(gvc) < 2) gvc <- c(gvc, "#1f78b4")
    bar.cols <- list(legend.groupval.colors = paste(gvc[1:2], collapse = ";"))
    if (!o$mob && is.null(dots$bar.alldetections.fill)) bar.cols$bar.alldetections.fill <- gvc[1]
    pass.b <- setdiff(pass, names(bar.cols))
    args <- c(list(data = o$d2, fig.list = fl1, aes.plotopts = po.bar, aes.style = aes.style,
                   project.name = "", dir.save = NULL, save.auto = TRUE), dots[pass.b], bar.cols)
    res <- utils::capture.output(rb <- do.call(batz.plot.bar_activity.site, args))
    if (!length(rb$ggplots)) {
      why <- grep("NOTE|WARNING|Error", res, value = TRUE)
      cat(sprintf("NOTE: %s - sun region %s: no bar plot made%s.\n", FN, r,
                  if (length(why)) paste0(" (batz.plot.bar_activity.site: ", paste(unique(why), collapse = " | "), ")") else ""))
      next
    }
    p <- rb$plots[[1]]; g <- rb$ggplots[[1]]
    top <- p$y.upper.plot
    y.t <- function(v) (pmin(pmax(v, t.sc[1]), t.sc[2]) - t.sc[1]) / diff(t.sc) * top
    nt <- o$nights
    lab.max <- "Max temp"; lab.min <- "Min temp"
    tl <- rbind(data.frame(date = nt$date, y = y.t(nt$temperature.max), what = lab.max),
                data.frame(date = nt$date, y = y.t(nt$temperature.min), what = lab.min))
    rc <- splt(g1("rain.colors")); nonec <- g1("rain.none.color"); if (blank(nonec)) nonec <- "white"
    fillc <- ifelse(is.na(nt$rain.window), nonec, rc[pmin(nt$rain.window, length(rc))])
    rs <- data.frame(xmin = nt$date - 0.5, xmax = nt$date + 0.5, ymin = top * 1.04, ymax = top * 1.12, fill = fillc)
    for (fc in unique(rs$fill))
      g <- g + ggplot2::geom_rect(data = rs[rs$fill == fc, , drop = FALSE], ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                                  fill = fc, colour = "grey60", linewidth = 0.1, inherit.aes = FALSE)
    tcol.max <- g1("temp.max.linecolor"); if (blank(tcol.max)) tcol.max <- "red"
    tcol.min <- g1("temp.min.linecolor"); if (blank(tcol.min)) tcol.min <- "blue"
    tcols <- stats::setNames(c(tcol.max, tcol.min), c(lab.max, lab.min))
    tw.lab <- gsub(";", "-", g1("temp.window"))
    ttl <- g1("yaxe.title.right"); if (blank(ttl)) ttl <- sprintf("Temperature %s (\u00b0C)", tw.lab)
    brk <- pretty(t.sc); brk <- brk[brk >= t.sc[1] & brk <= t.sc[2]]
    g <- g +
      ## each line its own colour (the bar plot's colour scale stays free); the legend keys take the same colours
      ggplot2::geom_line(data = tl[tl$what == lab.max, ], ggplot2::aes(x = date, y = y, linetype = what), colour = tcol.max, linewidth = 0.5, inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::geom_line(data = tl[tl$what == lab.min, ], ggplot2::aes(x = date, y = y, linetype = what), colour = tcol.min, linewidth = 0.5, inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::geom_point(data = tl[tl$what == lab.max, ], ggplot2::aes(x = date, y = y), colour = tcol.max, size = 0.6, inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::geom_point(data = tl[tl$what == lab.min, ], ggplot2::aes(x = date, y = y), colour = tcol.min, size = 0.6, inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::scale_linetype_manual(name = NULL, breaks = c(lab.max, lab.min),
                                     values = stats::setNames(c(g1("temp.max.linetype"), g1("temp.min.linetype")), c(lab.max, lab.min)),
                                     guide = ggplot2::guide_legend(order = 3, override.aes = list(colour = unname(tcols))))
    g <- suppressMessages(g + ggplot2::scale_y_continuous(limits = c(0, top * 1.12), breaks = p$break.pos, labels = p$break.labels,
                                                          name = paste0("\n", g1("yaxe.title")),
                                                          sec.axis = ggplot2::sec_axis(~ t.sc[1] + . / top * diff(t.sc), name = ttl, breaks = brk)))
    dims <- p$dims                                                # saved size, as batz.plot.bar_activity.site: $plot.dimensions,
    wdt <- if (!is.null(dims)) dims[1] else num(g1("plot.width")) + num(g1("ggsave.width.pad"))      # else plot size + pad
    hgt <- if (!is.null(dims)) dims[2] else num(g1("plot.height")) + num(g1("ggsave.height.pad"))
    un <- if (!is.null(dims)) "in" else g1("ggsave.units"); dpi <- num(g1("ggsave.dpi")); if (is.na(dpi)) dpi <- 300
    w.in <- if (identical(un, "cm")) wdt / 2.54 else if (identical(un, "mm")) wdt / 25.4 else wdt
    ## panel names too long for the (narrower, two-axis) panels go on two lines instead of being cut off
    ncol <- num(g1("facpan.numcol")); if (is.na(ncol) || ncol < 1) ncol <- 3
    if (!is.null(g$facet$params)) g$facet$params$labeller <- ggplot2::label_wrap_gen(width = max(12, floor((w.in - 1.6) / ncol * 14.5)))
    if (!isFALSE(as.logical(g1("rain.caption")))) {
      rl <- splt(g1("rain.windows"))
      cap <- sprintf("Top strip, rain > %s mm: %s = none; %s (rain in several windows: the %s)",
                     g1("rain.min.mm"), nonec,
                     paste(sprintf("%s = %s", rc[seq_along(rl)], rl), collapse = "; "), tolower(g1("rain.multiple")))
      cap <- paste(strwrap(cap, width = max(40, floor((w.in - 0.8) * 17))), collapse = "\n")   # fits the plot width
      g <- g + ggplot2::labs(caption = cap) +
        ggplot2::theme(plot.caption = ggplot2::element_text(size = 8, hjust = 0))
    }
    g <- g + plotutil_text_theme(function(k) setting(job, k))
    g <- plotutil_check_overlap(g)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
    plots[[r]] <- g
    clean <- function(x) gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(as.character(x))))
    parts <- c(if (!blank(project.name)) clean(project.name), PLOT.TYPE, clean(r),
               paste0(format(o$ds, "%Y%m%d"), "to", format(o$de, "%Y%m%d")), format(Sys.time(), "%Y%m%d%H%M%S"))
    if (!is.null(dir.save)) {
      if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
      f <- file.path(dir.save, paste0(paste(parts, collapse = "_"), ".png"))
      f <- sv$out(g, f, function(.f) plotutil_ggsave(.f, g, width = wdt, height = hgt, units = un, dpi = dpi))
      if (sv$save) files <- c(files, f)
    }
  }
  dd <- do.call(rbind, data.all); rownames(dd) <- NULL
  nn <- do.call(rbind, nights.all); rownames(nn) <- NULL
  invisible(list(plots = plots, data = dd, nights = nn, files = files))
  })
}
