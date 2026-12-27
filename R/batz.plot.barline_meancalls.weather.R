#' Mean nightly calls per ARU with evening temperature and a rain strip
#'
#' For an ARU label of \code{\link{batz.generate.pltfr_bat.calls}} output
#' (e.g. \code{"All ARUs"}), draws the mean number of observations per active
#' ARU per night as species facets, like \code{\link{batz.plot.bar_activity.site}}, and adds
#' the night's maximum and minimum temperature between \code{temp.window}
#' (default 20:00 to midnight) on a secondary Y axis and a strip along the
#' top of every panel showing when it rained.
#'
#' @param data (required) The output of
#'   \code{\link{batz.generate.pltfr_bat.calls}} (one-day periods):
#'   \code{$species}, \code{$date} (the monitoring night; m/d/Y, Y-m-d or
#'   m/d/y), \code{$aru.label}, \code{$passes.total} and
#'   \code{$aru.active_count}. The fig.list \code{$plot.set} picks the
#'   \code{$aru.label} (e.g. \code{"All ARUs"}; the data's only label when
#'   none matches, NOTE) and each night's bar is
#'   \code{$passes.total / $aru.active_count}, the mean per active ARU. Other
#'   data stops the function. Headers are matched ignoring case and "." / "_"
#'   / spaces.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aru.list (required) Data frame of the ARU deployments (an \verb{*arulist.csv}):
#'   \code{$aru.name}, \code{$aru.label}, \code{$sunregion},
#'   \code{$date.start}, \code{$date.end}. It gives the sun region of the
#'   plot (the \code{$plot.set} when it is a \code{$sunregion}, else the
#'   aru.list's only sun region, NOTE), the ARUs whose weather is used and the
#'   default date window (first \code{$date.start} to the night before the
#'   last \code{$date.end}).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param fig.list (optional, default = \code{fig.list} if that object is in your R session, else \code{NULL}) Optional, default \code{NULL}: one plot per
#'   \code{$aru.label} of \code{data}. Otherwise a data frame (or a \code{.csv}
#'   / \code{.xlsx} path, or a list holding \code{$fig.list}), one row per
#'   plot; only rows whose \code{$plot.type} is
#'   \code{"barline_meancalls.weather"} and whose \code{$plot} is TRUE are
#'   plotted. \code{$plot.set}: the \code{$aru.label} of \code{data}, or
#'   an \code{$aru.name} that is not an \code{$aru.label} (e.g. \code{"NWS03"}) plots the rows recorded by that ARU alone (NOTE); the plot and its file are named by \code{$plot.set}.
#'   \code{$plot.name}: plot title (blank: "<sun region> mean calls per ARU
#'   and weather"). \code{$date.start}, \code{$date.end}: the window
#'   (blank: from \code{aru.list}).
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
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) Optional, default \code{NULL} (the built-in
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
#' @param sm.logs (optional, default = \code{NULL}) Detector logs, to tell a night an ARU ran
#'   without a bat from a night it did not run: the output of
#'   \code{\link{batz.merge_sm.logfiles}}, or a folder of
#'   \verb{*_Summary*.txt} files. See "Monitoring nights" in Details.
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
#'   \code{$parameter} rows (e.g. \code{temp.range = c(5, 30)}), or as settings of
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
#' \strong{fig.list columns.} As in every \code{batz.plot} function; the other
#' columns are described in \code{\link{batz.plot.bar_activity.site}}. The bars
#' are means per monitoring night, except with \code{$plot.pool} \code{"sum"} or
#' \code{"stacked"} (total passes).
#' \describe{
#'   \item{\code{$plot.set}}{
#'     Chooses which sites, ARUs or groups are in the plot; only these are
#'     plotted. Blank = all. Enter names from the \code{$plot.group} column,
#'     separated by ";" (e.g. \code{"CLERK; SUGARHILL; AYERS"}), or an
#'     \code{$aru.name} to plot only what that ARU recorded. They are drawn in
#'     the order listed. Upper / lower case and spaces around a name are
#'     ignored. A name that is not found is listed in a NOTE.}
#'   \item{\code{$plot.group}}{
#'     Optional. The column of \code{data} that holds the \code{$plot.set}
#'     names. Blank = \code{$aru.label}, or \code{$aru.name} if there are no
#'     labels (always \code{$aru.name} in \code{heatmap_aru.time} and
#'     \code{heatmap_activity.site}, and \code{$community} in
#'     \code{bar_activity.community}).}
#'   \item{\code{$plot.pool}}{
#'     Optional. How the data of the \code{$plot.set} names are treated. Blank
#'     = \code{"dodge"}. \code{"separate"}: one plot for each name.
#'     \code{"stacked"}: the names added into one bar, a colour for each.
#'     \code{"sum"}: the names added into one bar, in one colour.
#'     \code{"mean"}: the sum divided by the number of monitoring nights (each
#'     ARU counts once for every night it ran; for a one-day interval, the
#'     number of active ARUs). \code{"dodge"}: each name in its own bar,
#'     column or panel; a name that was out but has no data keeps its space,
#'     and 1/4 of a bar (setting \code{bar.spacer}) separates the dates.
#'     Heatmaps and \code{bar_activity.community} can't be \code{"stacked"},
#'     and \code{heatmap_aru.time} and \code{barfloat_detect.1st.last} show
#'     times, so only \code{"separate"} and \code{"dodge"}: any other value
#'     prints an ERROR and that row is not plotted. Was \code{$pool}: TRUE is
#'     read as \code{"sum"}, FALSE as \code{"dodge"} (WARNING).}
#' }
#'
#' \strong{Monitoring nights} (\code{$plot.pool = "mean"}). One monitoring night
#' is one ARU on one night. The count comes from \code{data}'s own column when
#' it has one (\code{$aru.monitoringnights_count} of
#' \code{\link{batz.generate.pltfr_bat.calls}}, or
#' \code{$monitoring.night_count}); \code{sm.logs} adds the nights an ARU ran but
#' has no row in \code{data}. With neither, an ARU counts on the nights it has a
#' record (NOTE). For data by week, month or year give \code{sm.logs} to
#' \code{\link{batz.generate.pltfr_bat.calls}} instead.
#'
#' \strong{Settings} are read from the call (\code{...}), then the fig.list
#' row (a column of the same name), then \code{aes.plotopts}
#' (\code{aes.style} column, then \code{$default.value}), then the built-in
#' \code{pltop.barline_meancalls.weather} value. A setting with no row in
#' \code{aes.plotopts}, or blank in both its columns, uses the built-in value
#' (NOTE naming the missing rows); an \code{aes.plotopts} with none of
#' \code{temp.window}, \code{rain.windows} (e.g. another function's pltop tab, or a pooled .xlsx read with
#' \code{readxl::read_excel()}, which gives only its first tab) is not used
#' (NOTE). A \code{rain.windows} value that cannot be read as
#' \code{HH:MM-HH:MM;...} uses the built-in windows (NOTE):
#' \describe{
#'   \item{\code{temp.window}}{Clock times, default \code{"20:00;24:00"}:
#'     the night's max and min temperature are taken from readings in this
#'     window on the night's date. An end time at or before the start time
#'     runs past midnight into the next morning (e.g. \code{"18:00;01:00"} =
#'     18:00 on the night's date to 01:00 the next day).}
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
#'     are \code{legend.groupval.colors} (default \code{"grey"}; its first
#'     colour is used) (an old \code{bar.mean.fill} row is read as
#'     \code{legend.groupval.colors} when that row is blank or missing,
#'     WARNING). The PNG is saved at
#'     \code{$plot.dimensions} (fig.list) when given, else
#'     \code{plot.width} + \code{ggsave.width.pad} by \code{plot.height} +
#'     \code{ggsave.height.pad}, as batz.plot.bar_activity.site saves.
#'     Panel names too long for the panels go on two lines, and the rain
#'     note is wrapped to the plot width.}
#' }
#'
#' \strong{Mean per ARU.} For each night in the window and each species,
#' the bar is \code{$passes.total / $aru.active_count} of the
#' \code{$aru.label} picked by \code{$plot.set}; a night with no row is 0.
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
#'   \code{$spp.id}, \code{$date}, \code{$observation.count} (the mean),
#'   \code{$group}, \code{$aru.label}, \code{$detectors} (active ARUs)), \code{$nights} (one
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
#' plfr.1daysb <- batz.generate.pltfr_bat.calls(vetted.acoustics, save.auto = FALSE)
#' weather <- read.csv("weather.csv")
#' aru.list <- read.csv("Norcross_20261125155329.aru.list.csv")
#' fl <- data.frame(plot = TRUE, plot.type = "barline_meancalls.weather", plot.set = "All ARUs",
#'                  date.start = "5/28/2026", date.end = "7/15/2026")
#' batz.plot.barline_meancalls.weather(data = plfr.1daysb, aru.list = aru.list, fig.list = fl,
#'                                     weather = weather, project.name = "Norcross")
#' }
#' @section Axis labels:
#' Axis labels that would overlap are left out
#' (\code{ggplot2::guide_axis(check.overlap = TRUE)} on the X and Y axes, and
#' on the second axis when there is one): the first and last labels are
#' kept first, then the middle one, then the labels between them.
#'
#' @section Plot spacing:
#' So a batz.plot.bar_activity.site plot and a
#' batz.plot.barline_meancalls.weather plot of the same size have panels of
#' the same size in the same place, the saved PNG keeps fixed room around
#' the panels: \code{space.yaxe.left} (left Y axis labels and title),
#' \code{space.yaxe.right} (right Y axis labels and title - kept also when
#' the plot has no right axis) and \code{space.legend} (legend and caption
#' under the X axis title - kept also when the plot has none). Each is
#' \code{"AUTO"} (default: 4-digit labels and one title line on the left,
#' 2-digit labels and one title line on the right, a one-row legend and a
#' 2-line caption below), a number in \code{ggsave.units}, or \code{"NONE"}.
#' A side that needs more room keeps it, with a NOTE giving the value to set
#' in both plot types. Panel titles too long for the panel go on two lines.
#' Use the same text settings in both plotopts tabs.
#'
#' @section Text and line settings:
#' Every text element has six settings (rows in the plotopts tab, same names
#' in every batz.plot.* tab): \code{<element>.size} (pt), \code{.face}
#' (plain, bold, italic, bold.italic), \code{.color}, \code{.angle}
#' (degrees), \code{.hjust} and \code{.vjust} (0 = left / bottom, 0.5 =
#' centre, 1 = right / top). Elements: \code{plot.title}, \code{plot.caption}, \code{axis.title.x}, \code{axis.title.y}, \code{axis.title.y.right}, \code{axis.text.x}, \code{axis.text.y}, \code{axis.text.y.right}, \code{legend.title}, \code{legend.text}, \code{strip.text} (\code{strip.text} = facet panel titles).
#' \code{axis.title.size}, \code{axis.title.face} and \code{axis.text.size}
#' set both axes; an element's own row wins. \code{font.family}: one font
#' for all text (sans, serif, mono or an installed font). Blank keeps the
#' plot's own value.
#'
#' Lines, points, bars and tiles (blank = the value shown in the plotopts
#' tab): \code{bar.outline.color}, \code{bar.outline.linewidth}, \code{temp.max.linewidth}, \code{temp.min.linewidth}, \code{temp.max.point.color}, \code{temp.min.point.color}, \code{temp.max.point.shape}, \code{temp.min.point.shape}, \code{temp.max.point.size}, \code{temp.min.point.size}, \code{rain.outline.color}, \code{rain.outline.linewidth}.
#' Colours: a name or #hex, "NA" = none; linewidth in mm; shape 0-25 or a
#' name (circle, square, triangle ...); linetype solid, dashed, dotted,
#' dotdash, longdash or twodash.
#'
#' @export
batz.plot.barline_meancalls.weather <- function(data,
                                                aru.list,
                                                fig.list = batz.util_session.default("fig.list", NULL),
                                                aes.plotopts = batz.util_session.default("pltop", NULL),
                                                weather,
                                                sm.logs = NULL,
                                                project.name = batz.util_session.default("project.name", "new.project"),
                                                save.auto = TRUE,
                                                dir.save = getwd(),
                                                aes.style = "override.value",
                                                ...,
                                                beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.plot.barline_meancalls.weather")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  if (!missing(weather) && util_is.layered(weather)) weather <- util_df.layer(weather, "weather", "batz.plot.barline_meancalls.weather")
  if (!missing(weather)) weather <- util_headers.std(weather)   # headings with "." or "_"
  if (!missing(aru.list) && util_is.layered(aru.list)) aru.list <- util_df.layer(aru.list, "aru.list", "batz.plot.barline_meancalls.weather")
  if (!missing(aru.list)) aru.list <- util_headers.std(aru.list)   # headings with "." or "_"
  if (util_is.layered(fig.list)) fig.list <- util_df.layer(fig.list, "fig.list", "batz.plot.barline_meancalls.weather", need = c("plot", "plot.type", "plot.set"))
  fig.list <- util_headers.std(fig.list)   # headings with "." or "_"
  FN <- "batz.plot.barline_meancalls.weather"
  PLOT.TYPE <- "barline_meancalls.weather"
  FIG.LIST.REQUIRED <- c("plot", "plot.type", "plot.set")
  FIG.LIST.OPTIONAL <- c("plot.name", "plot.pool", "date.start", "date.end", "date.interval")
  sv <- util_saver(save.auto, FN, plot = TRUE)
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop(FN, ' needs the ggplot2 package: install.packages("ggplot2")', call. = FALSE)
  dots <- plotutil_dots(...)
  gone.in <- intersect(c("mobile.nights", "n.detectors"), names(dots))          # removed inputs / settings: ignored
  if (length(gone.in)) {
    cat(sprintf("WARNING: %s - %s no longer used (the bars are $passes.total / $aru.active_count of batz.generate.pltfr_bat.calls output) - ignored.\n",
                FN, paste(gone.in, collapse = " / ")))
    dots[gone.in] <- NULL
  }
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, FN)
  po.builtin <- tryCatch(batz.db(paste0("plotopts.", FN)), error = function(e) NULL)   # built-in pltop.barline_meancalls.weather
  ## standard headers (e.g. "default value" / "Default.Value" -> default.value), so the values are read and the
  ## built-in rows added below land in aes.plotopts' own columns
  if (is.data.frame(aes.plotopts)) aes.plotopts <- canonicalize.headers(aes.plotopts, c("parameter", "default.value", "override.value"))$df
  po <- if (is.data.frame(aes.plotopts)) aes.plotopts else po.builtin
  if (is.data.frame(aes.plotopts) && is.data.frame(po.builtin)) {     # a setting missing from aes.plotopts: the built-in value
    has <- if ("parameter" %in% names(po)) plotutil_param_key(po$parameter) else character(0)
    gone <- as.character(po.builtin$parameter)[!plotutil_param_key(po.builtin$parameter) %in% has]
    if (!any(plotutil_param_key(c("temp.window", "rain.windows")) %in% has)) {   # not this function's table
      cat(sprintf("NOTE: %s - aes.plotopts has none of this function's own settings (temp.window, rain.windows): is it another function's pltop tab, or a pooled .xlsx read with read_excel() (only its first tab)? - the built-in settings are used.\n", FN))
      po <- po.builtin
    } else if (length(gone))
      cat(sprintf("NOTE: %s - aes.plotopts has no row for %s - the built-in value(s) used.%s\n", FN,
                  if (length(gone) > 8) sprintf("%d settings (%s, ...)", length(gone), paste(head(gone, 5), collapse = ", ")) else paste(gone, collapse = ", "),
                  if (length(gone) > 8) " To list them all, rebuild it with batz.generate_plotopts()." else ""))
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
  data <- util_count.header(data, FN)                            # old $observations.count / $obs (WARNING)
  if (!is.data.frame(weather) || !nrow(weather)) stop(FN, ": weather must be a data frame with rows.", call. = FALSE)
  if (!is.data.frame(aru.list) || !nrow(aru.list)) stop(FN, ": aru.list must be a data frame with rows.", call. = FALSE)
  cd <- list(spp = pick(data, c("species", "spp.id", "sppid")), date = pick(data, c("date", "date.monitoringnight")),
             obs = pick(data, "passes.total"), aru = pick(data, "aru.label"),
             det = if (is.na(nc <- plotutil_nights_col(data))) pick(data, "aru.active_count") else nc)
  cw <- list(site = pick(weather, c("aru.name", "site")), st = pick(weather, "station.code"), dt = pick(weather, "date.time"), tc = pick(weather, "temperature.c"),
             tf = pick(weather, "temperature.f"), pmi = pick(weather, "precipitation.mm_interval"),
             pii = pick(weather, "precipitation.in_interval"), pm = pick(weather, "precipitation.mm"), pin = pick(weather, "precipitation.in"))
  ca <- list(aru = pick(aru.list, "aru.name"), lab = pick(aru.list, "aru.label"), sr = pick(aru.list, "sunregion"),
             d0 = pick(aru.list, "date.start"), d1 = pick(aru.list, "date.end"))
  mh <- function(pre, nm, cols) { m <- nm[is.na(unlist(cols))]; if (length(m)) paste0(pre, " $", m) else character(0) }
  miss <- c(mh("data", c("species", "date", "passes.total", "aru.label", "aru.active_count"), cd),
            mh("weather", c("aru.name (or $site)", "date.time"), list(cw$site, cw$dt)),
            if (is.na(cw$tc) && is.na(cw$tf)) "weather $temperature.c (or $temperature.f)",
            if (all(is.na(c(cw$pmi, cw$pii, cw$pm, cw$pin)))) "weather $precipitation.mm_interval (or $precipitation.mm)",
            mh("aru.list", c("aru.name", "aru.label", "sunregion", "date.start", "date.end"), ca))
  if (length(miss)) stop(FN, ": missing headers: ", paste(miss, collapse = ", "),
                         if (any(grepl("^data ", miss))) " - data must be batz.generate.pltfr_bat.calls() output" else "", call. = FALSE)
  ## one set per $aru.label (e.g. "All ARUs"); bar = $passes.total / $aru.active_count, the mean per active ARU
  b <- data.frame(spp = as.character(data[[cd$spp]]), date = rdate(data[[cd$date]]), obs = num(data[[cd$obs]]),
                  aru = trimws(as.character(data[[cd$aru]])), det = num(data[[cd$det]]),
                  name = if (!is.na(cn <- pick(data, "aru.name"))) trimws(as.character(data[[cn]])) else NA_character_,
                  stringsAsFactors = FALSE)
  if (any(is.na(b$date))) { cat(sprintf("NOTE: %s - %d data row(s) with an unreadable $date dropped.\n", FN, sum(is.na(b$date)))); b <- b[!is.na(b$date), ] }
  b$obs[is.na(b$obs)] <- 0
  log.nights <- util_sm.log_nights(sm.logs, FN)                 # nights each ARU ran (NULL without sm.logs)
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

  ## ---- fig.list rows ----------------------------------------------------------------
  if (is.null(fig.list)) {
    regs <- unique(b$aru)
    jobs <- lapply(regs, function(r) list(plot.set = paste0(r, ";"), .pool = "dodge", .pool.name = ""))
    cat(sprintf("NOTE: %s - no fig.list: one plot per $aru.label (%s).\n", FN, paste(regs, collapse = ", ")))
  } else {
    fl <- plotutil_figlist_na(fig.list)
    if (!"plot.type" %in% names(fl) || !"plot.set" %in% names(fl)) stop(FN, ": fig.list needs $plot.type and $plot.set.", call. = FALSE)
    keep <- trimws(fl$plot.type) %in% c(PLOT.TYPE, FN) & (if ("plot" %in% names(fl)) toupper(trimws(as.character(fl$plot))) %in% c("TRUE", "1") else TRUE)
    if (!any(keep)) cat(sprintf("NOTE: %s - no fig.list row with $plot = TRUE and $plot.type = \"%s\".\n", FN, PLOT.TYPE))
    ## $plot.pool: checked (ERROR and row left out when it can't be drawn); "separate" = one row per name
    rows <- fl[which(keep), , drop = FALSE]
    if (!"plot.name" %in% names(rows)) rows$plot.name <- rep(NA_character_, nrow(rows))
    rows <- plotutil_pool_rows(rows, PLOT.TYPE, function(job, job.label) {
      n <- plotutil_set_names(job$plot.set, c(b$aru, b$name), job.label); if (length(n)) n else unique(b$aru) })
    jobs <- lapply(seq_len(nrow(rows)), function(i) as.list(rows[i, , drop = FALSE]))
  }

  ## ---- one plot per row: mean per active ARU --------------------------------------
  out <- list(); nights.all <- list(); data.all <- list()
  for (job in jobs) {
    lab0 <- if (blank(job$plot.name)) trimws(as.character(job$plot.set)[1]) else trimws(as.character(job$plot.name))
    set.r <- plotutil_set_names(job$plot.set, c(b$aru, b$name), lab0)
    b.j <- b                                                      # plot.set = an $aru.name: the rows recorded by that ARU alone
    for (q in set.r) if (any(hit <- key(b$name) == key(q) & !is.na(b$name) & key(b$aru) != key(q))) {
      cat(sprintf("NOTE: %s - plot.set '%s' is an $aru.name - the rows recorded by that ARU alone are used ($aru.label: %s).\n",
                  FN, q, paste(unique(b$aru[hit]), collapse = ", ")))
      b.j$aru[hit] <- q
    }
    sets <- unique(b.j$aru)                                       # the $aru.label(s) plotted: $plot.set, blank = all, else the data's only label
    asked <- set.r
    if (!length(set.r)) set.r <- sets else {
      hit <- sets[match(key(set.r), key(sets))]
      if (all(is.na(hit)) && length(sets) == 1) {
        cat(sprintf("NOTE: %s - plot.set '%s': data has one $aru.label ('%s') - used.\n", FN, paste(set.r, collapse = "; "), sets)); hit <- sets
      } else if (anyNA(hit) && !all(is.na(hit))) cat(sprintf("NOTE: '%s' - $plot.set name(s) not found in data: %s.\n", lab0, paste(set.r[is.na(hit)], collapse = ", ")))
      if (all(is.na(hit))) { cat(sprintf("NOTE: %s - plot.set '%s' is not a %s of data (%s) - skipped.\n", FN, paste(set.r, collapse = "; "), "$aru.label", paste(sets, collapse = ", "))); next }
      set.r <- unique(hit[!is.na(hit)])
    }
    pool.mode <- job$.pool
    r <- if (length(asked)) paste(asked, collapse = "; ") else if (length(set.r) == 1) set.r else "all"
    k <- r; if (k %in% names(out)) k <- paste0(k, "_", length(out) + 1)   # the plot's name: its plot.set (r becomes the sun region)
    if (!r %in% al$sr) {                                          # sun region for the window and weather
      srs <- unique(al$sr[!is.na(al$sr) & nzchar(al$sr)])
      own.sr <- unique(al$sr[(key(al$aru) %in% key(set.r) | key(al$lab) %in% key(set.r)) & !is.na(al$sr) & nzchar(al$sr)])
      if (length(srs) == 1) { cat(sprintf("NOTE: %s - plot.set '%s' is not a $sunregion of aru.list - its only sun region '%s' is used for the dates and weather.\n", FN, r, srs)); r <- srs
      } else if (length(own.sr)) { r <- own.sr[1]; cat(sprintf("NOTE: %s - '%s': sun region '%s' is used for the dates and weather%s.\n", FN, k, r,
                                                              if (length(own.sr) > 1) paste0(" (the names are in ", paste(own.sr, collapse = ", "), ")") else "")) }
    }
    ar <- al[al$sr == r, , drop = FALSE]
    if (!nrow(ar)) { cat(sprintf("NOTE: %s - sun region '%s' is not in aru.list - skipped.\n", FN, r)); next }
    ds <- if (!blank(job$date.start)) rdate(job$date.start) else min(ar$d0, na.rm = TRUE)
    de <- if (!blank(job$date.end)) rdate(job$date.end) else max(ar$d1, na.rm = TRUE)
    if (is.na(ds) || is.na(de) || de < ds) { cat(sprintf("NOTE: %s - sun region %s: no usable date window - skipped.\n", FN, r)); next }
    nights <- seq(ds, de, by = "day")
    sta <- b.j[b.j$aru %in% set.r & b.j$date %in% nights, , drop = FALSE]
    if (!nrow(sta)) { cat(sprintf("NOTE: %s - sun region %s: no data in the window - skipped.\n", FN, r)); next }
    ## "separate" / "dodge": each name's mean per monitoring night; "sum" / "stacked": totals;
    ## "mean": totals, divided over the names together by batz.plot.bar_activity.site
    d2 <- do.call(rbind, lapply(set.r, function(q) {
      sq <- sta[sta$aru == q, , drop = FALSE]
      if (!nrow(sq)) return(NULL)
      nr <- data.frame(date.parsed = sq$date, .name = q, aru.name = ifelse(is.na(sq$name), q, sq$name), aru.monitoringnights_count = sq$det)
      nd <- plotutil_monitor_nights(nr, ".name", log.nights, lab0, quiet = TRUE)
      tot <- stats::aggregate(obs ~ date + spp, sq, sum)
      grid <- expand.grid(date = nights, spp = unique(sta$spp), stringsAsFactors = FALSE)
      grid$obs <- tot$obs[match(paste(grid$date, grid$spp), paste(tot$date, tot$spp))]; grid$obs[is.na(grid$obs)] <- 0
      grid$det <- unname(nd[format(grid$date)]); grid$det[is.na(grid$det)] <- 0
      n <- pmax(grid$det, 1)
      data.frame(spp.id = grid$spp, date = format(grid$date), observation.count = if (pool.mode %in% c("separate", "dodge")) grid$obs / n else grid$obs,
                 group = if (length(set.r) == 1) k else q, aru.label = q, aru.monitoringnights_count = grid$det, detectors = n, stringsAsFactors = FALSE)
    }))
    data.all[[k]] <- cbind(sunregion = r, d2)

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
      tv <- if (tw[2] > tw[1]) ws$temp[ws$date == n & ws$hour >= tw[1] & ws$hour < tw[2]]
            else c(ws$temp[ws$date == n & ws$hour >= tw[1]], ws$temp[ws$date == n + 1 & ws$hour < tw[2]])   # past midnight: into the next morning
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
    nights.all[[k]] <- nt
    out[[k]] <- list(job = job, pool = if (pool.mode == "separate") "dodge" else pool.mode, d2 = d2, nights = nt, ds = ds, de = de)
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
    ## the label's mean bars; blank layout columns take the fig.list template's values
    fl1 <- as.data.frame(lapply(job, function(x) as.character(x)[1]), check.names = FALSE, stringsAsFactors = FALSE)
    fl1 <- fl1[setdiff(names(fl1), c(own, "plot", "plot.type", "plot.set", "plot.group", "plot.pool", ".pool", ".pool.name", "date.start", "date.end"))]
    fl1 <- cbind(data.frame(plot = TRUE, plot.type = "bar_activity.site",
                            plot.set = paste0(unique(o$d2$group), ";", collapse = ""), plot.group = "group", plot.pool = o$pool,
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
    n.nm <- length(unique(o$d2$group))
    if (length(gvc) < n.nm) gvc <- unique(c(gvc, "#1f78b4", "#d95f02", "#1b9e77", "#7570b3", "#e7298a", "#e6ab02", "#a6761d", "#666666"))
    if (length(gvc) < 2) gvc <- c(gvc, "#1f78b4")
    bar.cols <- list(legend.groupval.colors = paste(gvc[seq_len(max(2, min(n.nm, length(gvc))))], collapse = ";"))
    if (is.null(dots$bar.alldetections.fill)) bar.cols$bar.alldetections.fill <- gvc[1]
    pass.b <- setdiff(pass, names(bar.cols))
    if (!blank(job$plot.name) && !blank(job$.pool.name)) fl1$plot.name <- paste0(trimws(job$plot.name), ": ", job$.pool.name)
    args <- c(list(data = o$d2, aru.list = NULL, fig.list = fl1, aes.plotopts = po.bar, aes.style = aes.style,
                   project.name = "", dir.save = NULL, save.auto = TRUE), dots[pass.b], bar.cols)
    res <- utils::capture.output(rb <- do.call(batz.plot.bar_activity.site, args))
    if (!length(rb$ggplots)) {
      why <- grep("NOTE|WARNING|Error", res, value = TRUE)
      cat(sprintf("NOTE: %s - plot.set %s: no bar plot made%s.\n", FN, r,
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
    sty <- function(k, d) plotutil_style(g1, k, d)                 # drawing settings (blank: the default)
    rc <- splt(g1("rain.colors")); nonec <- g1("rain.none.color"); if (blank(nonec)) nonec <- "white"
    fillc <- ifelse(is.na(nt$rain.window), nonec, rc[pmin(nt$rain.window, length(rc))])
    rs <- data.frame(xmin = nt$date - 0.5, xmax = nt$date + 0.5, ymin = top * 1.04, ymax = top * 1.12, fill = fillc)
    for (fc in unique(rs$fill))
      g <- g + ggplot2::geom_rect(data = rs[rs$fill == fc, , drop = FALSE], ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                                  fill = fc, colour = sty("rain.outline.color", "grey60"), linewidth = sty("rain.outline.linewidth", 0.1), inherit.aes = FALSE)
    tcol.max <- g1("temp.max.linecolor"); if (blank(tcol.max)) tcol.max <- "red"
    tcol.min <- g1("temp.min.linecolor"); if (blank(tcol.min)) tcol.min <- "blue"
    tcols <- stats::setNames(c(tcol.max, tcol.min), c(lab.max, lab.min))
    tw.lab <- gsub(";", "-", g1("temp.window"))
    ttl <- g1("yaxe.title.right"); if (blank(ttl)) ttl <- sprintf("Temperature %s (\u00b0C)", tw.lab)
    brk <- pretty(t.sc); brk <- brk[brk >= t.sc[1] & brk <= t.sc[2]]
    g <- g +
      ## each line its own colour (the bar plot's colour scale stays free); the legend keys take the same colours
      ggplot2::geom_line(data = tl[tl$what == lab.max, ], ggplot2::aes(x = date, y = y, linetype = what), colour = tcol.max,
                         linewidth = sty("temp.max.linewidth", 0.5), inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::geom_line(data = tl[tl$what == lab.min, ], ggplot2::aes(x = date, y = y, linetype = what), colour = tcol.min,
                         linewidth = sty("temp.min.linewidth", 0.5), inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::geom_point(data = tl[tl$what == lab.max, ], ggplot2::aes(x = date, y = y), colour = sty("temp.max.point.color", tcol.max),
                          shape = sty("temp.max.point.shape", 19), size = sty("temp.max.point.size", 0.6), inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::geom_point(data = tl[tl$what == lab.min, ], ggplot2::aes(x = date, y = y), colour = sty("temp.min.point.color", tcol.min),
                          shape = sty("temp.min.point.shape", 19), size = sty("temp.min.point.size", 0.6), inherit.aes = FALSE, na.rm = TRUE) +
      ggplot2::scale_linetype_manual(name = NULL, breaks = c(lab.max, lab.min),
                                     values = stats::setNames(c(g1("temp.max.linetype"), g1("temp.min.linetype")), c(lab.max, lab.min)),
                                     guide = ggplot2::guide_legend(order = 3, override.aes = list(colour = unname(tcols))))
    g <- suppressMessages(g + ggplot2::scale_y_continuous(limits = c(0, top * 1.12), breaks = p$break.pos, labels = p$break.labels,
                                                          name = paste0("\n", g1("yaxe.title")),   # as batz.plot.bar_activity.site
                                                          sec.axis = ggplot2::sec_axis(~ t.sc[1] + . / top * diff(t.sc), name = ttl, breaks = brk)))
    dims <- p$dims                                                # saved size, as batz.plot.bar_activity.site: $plot.dimensions,
    wdt <- if (!is.null(dims)) dims[1] else num(g1("plot.width")) + num(g1("ggsave.width.pad"))      # else plot size + pad
    hgt <- if (!is.null(dims)) dims[2] else num(g1("plot.height")) + num(g1("ggsave.height.pad"))
    un <- if (!is.null(dims)) "in" else g1("ggsave.units"); dpi <- num(g1("ggsave.dpi")); if (is.na(dpi)) dpi <- 300
    w.in <- if (identical(un, "cm")) wdt / 2.54 else if (identical(un, "mm")) wdt / 25.4 else wdt
    ## panel names too long for the panels are wrapped when saved (plotutil_space, as batz.plot.bar_activity.site)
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
      f <- sv$out(g, f, function(.f) plotutil_ggsave(.f, g, width = wdt, height = hgt, units = un, dpi = dpi,
                                                                     space = plotutil_space_settings(function(k) tryCatch(g1(k), error = function(e) NULL))))
      if (sv$save) files <- c(files, f)
    }
  }
  dd <- do.call(rbind, data.all); rownames(dd) <- NULL
  nn <- do.call(rbind, nights.all); rownames(nn) <- NULL
  invisible(list(plots = plots, data = dd, nights = nn, files = files))
  })
}
