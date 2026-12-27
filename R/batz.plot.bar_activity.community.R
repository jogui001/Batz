#' Bar plot of one species' activity and site detections per community
#'
#' For each community (\code{$community}) draws, side by side in its own
#' color: a pale bar for the number of sites sampled and a solid bar for the
#' number of sites where the species was detected (right axis), with a
#' narrow black bar for passes per monitoring night (left axis, log
#' scale). Communities can be split into labelled panels (e.g. by
#' \code{$project}). The input is the table made by
#' \code{\link{batz.generate.pltfr_bat.group}}. One PNG is saved per
#' \code{fig.list} row whose \code{$plot.type} is \code{"bar_activity.community"}.
#'
#' @param data (required) Data frame from \code{\link{batz.generate.pltfr_bat.group}}.
#'   Headers are matched ignoring case and "." / "_" / space differences.
#'   Required columns: \code{$year}, \code{$community}, \code{$species},
#'   \code{$observation.count}, \code{$sites_sampled},
#'   \code{$sites_detected}, \code{$date.monitoringnight_sampled},
#'   \code{$date.monitoringnight_detected}, \code{$project}. A column named
#'   in a fig.list row's \code{$plot.group} must also exist, or that row is
#'   skipped (NOTE).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param fig.list (required, unless \code{fig.list} is an object in your R session) Data frame, one row per plot. Required columns:
#'   \code{$plot.type}, \code{$plot.name}, \code{$plot.species},
#'   \code{$plot.set}, \code{$xaxe.title}, \code{$yaxe.title}. Optional:
#'   \code{$plot.year}, \code{$plot.group}, \code{$plot.pool}, \code{$facet.label},
#'   \code{$community.exclude}, \code{$yaxe.title.right}. A row can also
#'   override any \code{aes.plotopts} parameter with a column of the same
#'   name. See Details.
#'   Cells holding "NA" (a heading not used by this plot type, as in
#'   \code{\link{batz.generate_figlist}}) or the template's
#'   \code{"optional_<example>"} (an optional heading left as it is, e.g.
#'   \code{"optional_2026-04-03"}) are treated as blank.
#'   Only rows whose \code{$plot} is \code{TRUE} or \code{1} are
#'   plotted; rows with \code{FALSE}, any other entry or a blank are
#'   skipped (NOTE). A fig.list with no \code{$plot} column has every
#'   row plotted (NOTE).
#'   \code{fig.list} can also be the path to a \code{.csv} or \code{.xlsx}
#'   (its \code{fig.list} tab), or a list of data frames such as the template
#'   workbook loaded with \code{batz.prep_load.files()} (its
#'   \code{$fig.list} table). Headers are matched ignoring case and
#'   "." / "_" / space (\code{time_start} is read as \code{$time.start}).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) Data frame of plot settings (plotopts), normally
#'   \verb{pltop.bar_activity.community.csv}. Required columns: \code{$category},
#'   \code{$parameter}, \code{$default.value}. The custom style column
#'   (named by \code{aes.style}) and \code{$notes} are optional. See
#'   "plotopts" in Details.
#'   Default \code{NULL}: the built-in settings are used (NOTE): the
#'   \code{pltop.bar_activity.community} tab of Batz_reference_db, carried by the
#'   package. A data frame given here is used instead.
#'   (The old argument name \code{aes.default} is still read, with a WARNING.)
#'   Optional rows \code{plot.title.face}, \code{axis.title.face} and
#'   \code{legend.title.face} (\code{"plain"}, \code{"bold"}, \code{"italic"},
#'   \code{"bold.italic"}) set the title fonts; a missing row gives bold.
#'   \code{plot.zero} (the fig.list column \code{$plot.zero}, the plotopts row or typed into the call), default
#'   \code{FALSE}: values of 0 (bars, tiles, cells) are not drawn; \code{TRUE}
#'   draws them.
#'   \code{aes.plotopts} can also be the path to a settings .csv file, or to a
#'   pooled .xlsx workbook (e.g. from \code{\link{batz.generate_plotopts}} or
#'   Batz_reference_db): its tab \verb{pltop.bar_activity.community} is read.
#'   Text sizes and faces (rows \code{plot.title.size}, \code{plot.title.face},
#'   \code{axis.title.size}, \code{axis.title.face}, \code{axis.title.x.size},
#'   \code{axis.title.y.size}, \code{axis.text.size}, \code{axis.text.x.size},
#'   \code{axis.text.y.size}, \code{legend.title.size}, \code{legend.title.face},
#'   \code{legend.text.size}, \code{strip.text.size} (panel titles),
#'   \code{strip.text.face}): a blank row keeps the function's own value; the
#'   \code{.x} / \code{.y} rows override the general one for that axis.
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{"new.project"}) Character, default \code{"new.project"}. First part
#'   of each saved file name.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved; each plot is only printed (drawn).
#'   \code{"BOTH"}: each plot is saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the PNGs are
#'   saved in (created if needed).
#'   A legend at the top or bottom that is wider than the saved image is
#'   wrapped over two or more lines, and the saved height grows by the
#'   extra legend height so the panels keep their size.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Name of the
#'   \code{aes.plotopts} column checked first for each parameter. When that
#'   column does not exist, or its cell is blank, \code{$default.value} is
#'   used. With the default, an old \code{$overide.value} column is still
#'   read when there is no \code{$override.value} column. A non-blank
#'   fig.list value of the same name wins over both.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. TRUE simplifies
#'   accented letters and removes other non-ASCII characters in \code{data}
#'   (local copy only). FALSE leaves them as they are.
#' @param strip.special.plotopts (optional, default = \code{FALSE}) Logical, default \code{FALSE}. Same
#'   clean-up for \code{fig.list} and \code{aes.plotopts}. FALSE keeps their
#'   text, but a cell that cannot be read in this R session stops the
#'   function with an error. TRUE strips them instead.
#' @param ... (optional) Plot settings typed into the call, named as the
#'   \code{aes.plotopts} \code{$parameter} rows (or fig.list setting
#'   columns), e.g. \code{legend.position = "bottom"},
#'   \code{plot.width = 8}. A vector is joined with ";". Each setting is
#'   taken from the function call, then the fig.list row, then \code{aes.plotopts} (its custom-style column, then
#'   \code{$default.value}). A setting given here does not need a row in
#'   \code{aes.plotopts}. A NOTE lists the settings used and any name the
#'   function does not use.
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
#' @return Invisibly, a list with \code{$plots} and \code{$ggplots}, one
#'   element per plot made, named by \code{$plot.name} (\code{"rowN"} when
#'   blank). Each \code{$plots} element holds:
#'   \describe{
#'     \item{\code{$bars}}{One row per community: \code{$group},
#'       \code{$community}, \code{$observation.count}, \code{$sites_sampled},
#'       \code{$sites_detected}, \code{$date.monitoringnight_sampled},
#'       \code{$date.monitoringnight_detected}, \code{$passes.per.night},
#'       \code{$color}.}
#'     \item{\code{$settings}}{List: \code{$species}, \code{$year},
#'       \code{$plot.group}, \code{$passes.per}, \code{$yaxe.left.breaks},
#'       \code{$yaxe.right.breaks}, \code{$right.to.left} (scale factor from
#'       right-axis to left-axis units).}
#'     \item{\code{$file}}{Saved PNG name (\code{NA} when no PNG was saved).}
#'   }
#'   \code{$ggplots} holds the ggplot objects (empty when ggplot2 is not
#'   installed). Files written: one PNG per plot in \code{dir.save}, named
#'   \verb{<project.name>_<plot.name>_<year>_<YYYYMMDDHHMMSS>.png}.
#'
#' @details
#' \strong{fig.list columns.} List cells are separated by ";" or ",".
#' \describe{
#'   \item{\code{$plot.type}}{Must be \code{"bar_activity.community"} (the function name without \code{batz.plot.}; the full name and the old value \code{"bar.bat.group"} are also read, NOTE); other rows are
#'     skipped with a NOTE. Rows with a blank \code{$plot.type} are dropped,
#'     and exact duplicate rows are removed.}
#'   \item{\code{$plot.name}}{Used in the file name and as the list name.}
#'   \item{\code{$plot.species}}{Exactly one species, matched to
#'     \code{$species} ignoring case (otherwise an error). Also the plot
#'     title.}
#'   \item{\code{$plot.year}}{Optional. \code{$year} value to plot; blank =
#'     \code{"all"} (all years pooled).}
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
#'   \item{\code{$facet.label}}{
#'     Optional. Other names for the panels or blocks of the plot:
#'     \code{name=label} pairs separated by ";" (e.g.
#'     \code{"lano=Silver-haired; AllDet=All bats"} or
#'     \code{"South=Kajiado; North=NKRCP"}), or just labels in panel order.
#'     Case, spaces, dots and underscores in a name are ignored. Panels without
#'     a label keep their name; a name that matches no panel is listed in a NOTE. Also
#'     replaces the old \code{$group.labels} (still read, WARNING).}
#'   \item{\code{$community.exclude}}{Optional. Communities to leave out.}
#'   \item{\code{$xaxe.title}, \code{$yaxe.title}}{X-axis and left-axis
#'     titles.}
#'   \item{\code{$yaxe.title.right}}{Optional. Right-axis title; blank =
#'     \code{"Number of Sites"}.}
#' }
#' A row with no data for its species and year, or no communities left after
#' \code{$plot.set} / \code{$community.exclude}, makes no plot (NOTE).
#'
#' \strong{Bars.} Rows of the same community within a panel are summed.
#' Communities are sorted alphabetically within each panel. The black bar is
#' \code{$observation.count} divided by monitoring nights: with
#' \code{passes.per = "sampled"} by \code{$date.monitoringnight_sampled}
#' (all site-nights in the community), with \code{"detected"} by
#' \code{$date.monitoringnight_detected} (only site-nights with the
#' species). Other values stop with an error. A community with 0 passes has
#' no black bar.
#'
#' \strong{Axes.} The left axis is \code{log1p}-scaled (so 0 can be shown)
#' with breaks \code{yaxe.left.breaks}. The right axis is linear with breaks
#' \code{yaxe.right.breaks}. The two are lined up so the top left break and
#' the top right break sit at the same height; data above either is still
#' drawn (the axis extends).
#'
#' \strong{Colors.} \code{community.colors} is a list of
#' \code{community=#hex} pairs. A community not in the list gets a color
#' from \code{grDevices::hcl.colors(n, "Dark 3")} and a NOTE. The pale bar
#' uses the same color at \code{sampled.alpha}.
#'
#' \strong{plotopts (aes.plotopts).} These \code{$parameter} rows must exist,
#' or the function stops listing the missing ones: \code{passes.per},
#' \code{yaxe.left.breaks}, \code{yaxe.right.breaks},
#' \code{community.colors}, \code{sampled.alpha}, \code{bar.width},
#' \code{passes.bar.width}, \code{passes.bar.color},
#' \code{bar.outline.color}, \code{bar.outline.linewidth},
#' \code{passes.legend.label}, \code{community.legend.title},
#' \code{legend.position}, \code{legend.nrow}, \code{strip.fill},
#' \code{strip.text.size}, \code{plot.title.size}, \code{plot.title.face}
#' (plain, bold, italic or bold.italic; others give plain),
#' \code{plot.title.hjust}, \code{axis.title.size}, \code{axis.text.size},
#' \code{legend.text.size}, \code{legend.title.size}, \code{ggsave.dpi},
#' \code{ggsave.units}, \code{ggsave.width.pad}, \code{ggsave.height.pad},
#' \code{plot.width}, \code{plot.height}. A numeric setting that is not a
#' number stops with an error. The PNG size is \code{plot.width} +
#' \code{ggsave.width.pad} by \code{plot.height} + \code{ggsave.height.pad},
#' in \code{ggsave.units}, at \code{ggsave.dpi}, on a white background.
#'
#' If ggplot2 is not installed, only the prepared data is returned.
#'
#' \strong{Saved size.}
#' \describe{
#'   \item{\code{$plot.dimensions}}{Optional fig.list column: width x height
#'     of the saved PNG in inches. "1/3 page" = 6 x 3.5, "1/2 page" = 6.5 x 4,
#'     "2/3 page" = 6.5 x 6, "1 page" = 6.5 x 7.5, "1/3 ppt" = 6 x 3,
#'     "1/2 ppt" = 12 x 3, "2/3 ppt" = 8 x 6, "1 ppt" = 12 x 6 (case and
#'     spaces ignored), or any "W x H" in \code{ggsave.units} (e.g. "7 x 4"
#'     inches, or "18 x 10" with \code{ggsave.units} cm), or with its own unit
#'     ("18 x 10 cm", "180 x 100 mm"). It replaces plot.width, plot.height and
#'     the pads. Blank or "NA":
#'     the plotopts size settings are used; any other entry gives a NOTE and
#'     the plotopts size. The old spelling $plot.dimentions is also read, and it
#'     can be typed into the call (e.g. plot.dimensions = "1/2 page").}
#'   \item{\code{$plot.zero}}{Optional fig.list column: FALSE (default) =
#'     values of 0 (bars, tiles, cells) are not drawn; TRUE draws them. Can
#'     also be set in plotopts or typed into the call (plot.zero = TRUE).}
#'   \item{\code{$plot.zero_sites.sampled}}{Optional: plot.zero for the sites-sampled bars only
#'     (FALSE = 0 not drawn). Wins over $plot.zero at the same level (call,
#'     fig.list, plotopts); blank uses $plot.zero.}
#'   \item{\code{$plot.zero_sites.detected}}{Optional: plot.zero for the sites-detected bars only
#'     (FALSE = 0 not drawn). Wins over $plot.zero at the same level (call,
#'     fig.list, plotopts); blank uses $plot.zero.}
#'   \item{\code{$plot.zero_passes.per.night}}{Optional: plot.zero for the passes-per-night bars only
#'     (FALSE = 0 not drawn). Wins over $plot.zero at the same level (call,
#'     fig.list, plotopts); blank uses $plot.zero.}
#' }
#'
#' @seealso \code{\link{batz.generate.pltfr_bat.group}},
#'   \code{\link{batz.generate_plotopts}}
#'
#' @examples
#' \dontrun{
#' vetted <- read.csv("South_North_combined_vetted_1.csv", check.names = FALSE)
#' plfr <- batz.generate.pltfr_bat.group(vetted, groupby.date = "date-12",
#'                                           write.output = FALSE)
#' fig.list <- read.csv("fig.list_bar.bat.group.csv", check.names = FALSE)
#' plotopts <- read.csv("pltop.bar_activity.community.csv", check.names = FALSE)
#' res <- batz.plot.bar_activity.community(plfr, fig.list, plotopts,
#'                                project.name = "south.north")
#' res$plots[[1]]$bars
#' }
#'
#' @section Axis labels:
#' Axis labels that would overlap are left out
#' (\code{ggplot2::guide_axis(check.overlap = TRUE)} on the X and Y axes, and
#' on the second axis when there is one): the first and last labels are
#' kept first, then the middle one, then the labels between them.
#'
#' @section Text and line settings:
#' Every text element has six settings (rows in the plotopts tab, same names
#' in every batz.plot.* tab): \code{<element>.size} (pt), \code{.face}
#' (plain, bold, italic, bold.italic), \code{.color}, \code{.angle}
#' (degrees), \code{.hjust} and \code{.vjust} (0 = left / bottom, 0.5 =
#' centre, 1 = right / top). Elements: \code{plot.title}, \code{axis.title.x}, \code{axis.title.y}, \code{axis.title.y.right}, \code{axis.text.x}, \code{axis.text.y}, \code{axis.text.y.right}, \code{legend.title}, \code{legend.text}, \code{strip.text} (\code{strip.text} = facet panel titles).
#' \code{axis.title.size}, \code{axis.title.face} and \code{axis.text.size}
#' set both axes; an element's own row wins. \code{font.family}: one font
#' for all text (sans, serif, mono or an installed font). Blank keeps the
#' plot's own value.
#'
#' Lines, points, bars and tiles (blank = the value shown in the plotopts
#' tab): \code{sampled.bar.outline.color}, \code{sampled.bar.outline.linewidth}, \code{passes.bar.outline.color}, \code{passes.bar.outline.linewidth}.
#' Colours: a name or #hex, "NA" = none; linewidth in mm; shape 0-25 or a
#' name (circle, square, triangle ...); linetype solid, dashed, dotted,
#' dotdash, longdash or twodash.
#'
#' @export
batz.plot.bar_activity.community <- function(data,
                                             fig.list = batz.util_session.default("fig.list"),
                                             aes.plotopts = batz.util_session.default("pltop", NULL),
                                             project.name = batz.util_session.default("project.name", "new.project"),
                                             save.auto = TRUE,
                                             dir.save = getwd(),
                                             aes.style = "override.value",
                                             strip.special = TRUE,
                                             strip.special.plotopts = FALSE,
                                             ...,
                                             beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  sv <- util_saver(save.auto, "batz.plot.bar_activity.community", plot = TRUE)   # TRUE save / FALSE / "print" / "generate <n>"

  ## settings typed into the call: used before fig.list and plotopts
  plot.inputs <- plotutil_plot_inputs(plotutil_dots(...), "batz.plot.bar_activity.community")

  FN <- "batz.plot.bar_activity.community"
  PLOT.TYPE <- "bar_activity.community"

  ## ---- special characters ----------------------------------------------
  objname.fig.list <- paste(deparse(substitute(fig.list)), collapse = "")
  objname.aes.plotopts <- paste(deparse(substitute(aes.plotopts)), collapse = "")
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.plot.bar_activity.community")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  if (util_is.layered(fig.list)) fig.list <- util_df.layer(fig.list, "fig.list", "batz.plot.bar_activity.community", need = c("plot", "plot.type", "plot.set"))
  fig.list <- util_headers.std(fig.list)   # headings with "." or "_"
  fig.list <- plotutil_figlist_na(fig.list)       # "NA" = heading not used by this plot type
  fig.list <- plotutil_figlist_plot(fig.list, "batz.plot.bar_activity.community")   # only rows with $plot = TRUE or 1
  if (is.data.frame(fig.list) && nrow(fig.list) == 0) return(invisible(list(plots = list(), ggplots = list())))
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_aes_legacy(plotutil_dots(...), "batz.plot.bar_activity.community")   # old argument name aes.default / plotopts
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, "batz.plot.bar_activity.community")   # data frame, settings .csv path or pooled .xlsx path
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_default_plotopts("batz.plot.bar_activity.community")   # built-in settings
  for (a in c("data", "fig.list", "aes.plotopts")) {
    if (!is.data.frame(get(a))) stop(sprintf("%s: `%s` must be a data frame.", FN, a), call. = FALSE)
  }
  data <- special.strip(data, strip.special)$df
  if (isTRUE(strip.special.plotopts)) {
    fig.list <- special.strip(fig.list, TRUE)$df
    aes.plotopts <- special.strip(aes.plotopts, TRUE)$df
  } else {
    special.check.plotopts(fig.list, "fig.list", objname.fig.list, FN)
    special.check.plotopts(aes.plotopts, "aes.plotopts", objname.aes.plotopts, FN)
  }

  ## ---- header checks -----------------------------------------------------
  DATA.REQUIRED <- c("year", "community", "species", "observation.count", "sites_sampled",
                     "sites_detected", "date.monitoringnight_sampled",
                     "date.monitoringnight_detected", "project")
  FIG.LIST.REQUIRED <- c("plot.type", "plot.name", "plot.species", "plot.set",
                         "xaxe.title", "yaxe.title")
  FIG.LIST.OPTIONAL <- c("plot.year", "plot.group", "plot.pool", "facet.label", "community.exclude",
                         "yaxe.title.right", "plot.dimensions", "plot.zero",
                         "plot.zero_sites.sampled", "plot.zero_sites.detected", "plot.zero_passes.per.night")
  AES.DEFAULT.REQUIRED <- c("category", "parameter", "default.value")
  AES.DEFAULT.REQUIRED.PARAMETERS <- c(
    "passes.per", "yaxe.left.breaks", "yaxe.right.breaks", "community.colors",
    "sampled.alpha", "bar.width", "passes.bar.width", "passes.bar.color",
    "bar.outline.color", "bar.outline.linewidth", "passes.legend.label",
    "community.legend.title", "legend.position", "legend.nrow",
    "strip.fill", "strip.text.size", "plot.title.size", "plot.title.face",
    "plot.title.hjust", "axis.title.size", "axis.text.size", "legend.text.size",
    "legend.title.size", "ggsave.dpi", "ggsave.units", "ggsave.width.pad",
    "ggsave.height.pad", "plot.width", "plot.height")

  data.canon <- canonicalize.headers(data, DATA.REQUIRED)
  fig.canon <- canonicalize.headers(fig.list, c(FIG.LIST.REQUIRED, FIG.LIST.OPTIONAL))
  fig.canon$missing <- setdiff(fig.canon$missing, FIG.LIST.OPTIONAL)
  aes.canon <- canonicalize.headers(aes.plotopts, AES.DEFAULT.REQUIRED)
  missing.msg <- function(canon, label) {
    if (length(canon$missing) > 0) sprintf("%s is missing these headers: %s", label,
                                            paste(canon$missing, collapse = ", "))
  }
  problems <- c(missing.msg(data.canon, "data"), missing.msg(fig.canon, "fig.list"),
                missing.msg(aes.canon, "aes.plotopts"))
  if ("parameter" %in% names(aes.canon$df)) {
    req.par <- plotutil_required_left(AES.DEFAULT.REQUIRED.PARAMETERS, plot.inputs)
    miss.par <- req.par[!plotutil_param_key(req.par) %in% plotutil_param_key(aes.canon$df$parameter)]
    if (length(miss.par) > 0) problems <- c(problems, sprintf(
      "aes.plotopts is missing these required $parameter rows: %s - it may be an older copy of pltop.bar_activity.community.csv",
      paste(miss.par, collapse = ", ")))
  }
  if (length(problems) > 0) stop(paste(problems, collapse = "\n\n"), call. = FALSE)
  data <- data.canon$df
  fig.list <- fig.canon$df
  aes.plotopts <- aes.canon$df

  ## ---- helpers -----------------------------------------------------------
  blank <- function(v) is.null(v) || length(v) == 0 || is.na(v) || !nzchar(trimws(as.character(v)))
  split.list <- function(v) {
    if (blank(v)) return(character(0))
    x <- trimws(gsub('"', "", strsplit(as.character(v), "[;,]")[[1]]))
    x[nzchar(x)]
  }
  key <- function(v) tolower(trimws(as.character(v)))
  get.default <- function(param) {
    if (!is.null(v.in <- plotutil_input_get(plot.inputs, param))) return(v.in)   # function call first
    i <- which(plotutil_param_key(aes.plotopts$parameter) == plotutil_param_key(param))[1]
    if (is.na(i)) return("")
    val <- as.character(aes.plotopts$default.value[i])
    if (!is.na(aes.col <- plotutil_aes_style_col(aes.plotopts, aes.style))) {
      ov <- aes.plotopts[[aes.col]][i]
      if (!blank(ov)) val <- as.character(ov)
    }
    if (is.na(val)) "" else val
  }
  plotutil_plot_inputs_check(plot.inputs, c(AES.DEFAULT.REQUIRED.PARAMETERS, aes.plotopts$parameter, names(fig.list), "plot.dimensions", "plot.dimentions"), "batz.plot.bar_activity.community")
  get.setting <- function(job, param) {
    if (!is.null(v.in <- plotutil_input_get(plot.inputs, param))) return(v.in)   # function call, then fig.list, then plotopts
    if (param %in% names(job) && !blank(job[[param]])) return(as.character(job[[param]]))
    get.default(param)
  }
  num.setting <- function(job, param) {
    v <- suppressWarnings(as.numeric(get.setting(job, param)))
    if (length(v) == 0 || is.na(v)) stop(sprintf("%s: setting '%s' = '%s' is not a number.",
                                                 FN, param, get.setting(job, param)), call. = FALSE)
    v
  }
  num.list <- function(job, param) {
    v <- suppressWarnings(as.numeric(split.list(get.setting(job, param))))
    v <- sort(unique(v[!is.na(v) & v >= 0]))
    if (length(v) == 0) stop(sprintf("%s: setting '%s' has no usable numbers.", FN, param), call. = FALSE)
    v
  }
  face.of <- function(job, p) {
    f <- key(get.setting(job, p))
    if (f %in% c("plain", "bold", "italic", "bold.italic")) f else "bold"
  }
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))

  jobs <- fig.list[!is.na(fig.list$plot.type) & nzchar(trimws(fig.list$plot.type)), , drop = FALSE]
  jobs <- jobs[!duplicated(jobs), , drop = FALSE]
  if (nrow(jobs) == 0) stop(FN, ": fig.list has no plot rows (every $plot.type is blank).", call. = FALSE)

  have.gg <- requireNamespace("ggplot2", quietly = TRUE)
  if (!have.gg) cat("ggplot2 is not installed - returning prepared data only, no PNG produced.\n")
  if (have.gg && sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  plots <- list(); ggplots <- list()

  ## $plot.pool: checked (ERROR and row left out when it can't be drawn); "separate" = one row per name
  set.known <- function(job) {                                     # the names of $plot.group, else the communities
    g <- plotutil_job_text(job, "plot.group"); gc <- if (nzchar(g)) canonicalize.headers(data, g) else NULL
    if (is.null(gc)) trimws(as.character(data$community)) else if (length(gc$missing)) character(0) else trimws(as.character(gc$df[[g]]))
  }
  jobs <- plotutil_pool_rows(jobs, PLOT.TYPE, function(job, job.label) {
    n <- plotutil_set_names(job$plot.set, set.known(job), job.label)
    if (length(n)) n else sort(unique(set.known(job)))
  })

  for (j in seq_len(nrow(jobs))) {
    job <- jobs[j, , drop = FALSE]
    job.label <- if (blank(job$plot.name)) sprintf("row%d", j) else trimws(job$plot.name)
    job.label <- plotutil_pool_title(job.label, job)
    if (!plotutil_plot_type_ok(job$plot.type, "batz.plot.bar_activity.community")) {
      cat(sprintf("NOTE: fig.list row '%s' has plot.type = '%s' - skipped.\n", job.label, job$plot.type))
      next
    }

    spp <- split.list(job$plot.species)
    if (length(spp) != 1) stop(sprintf("%s: fig.list row '%s' needs exactly one $plot.species.", FN, job.label), call. = FALSE)
    year <- if ("plot.year" %in% names(job) && !blank(job$plot.year)) trimws(as.character(job$plot.year)) else "all"
    d <- data[key(data$species) == key(spp) & key(data$year) == key(year), , drop = FALSE]
    if (nrow(d) == 0) {
      cat(sprintf("NOTE: fig.list row '%s' - no rows for species '%s', year '%s' - no plot made.\n",
                  job.label, spp, year))
      next
    }

    group.col <- if ("plot.group" %in% names(job) && !blank(job$plot.group)) trimws(job$plot.group) else ""
    if (nzchar(group.col)) {
      gc <- canonicalize.headers(d, group.col)
      if (length(gc$missing) > 0) {
        cat(sprintf("NOTE: fig.list row '%s' - $plot.group '%s' is not a column of data - skipped.\n", job.label, group.col))
        next
      }
      d$group <- trimws(as.character(gc$df[[group.col]]))
    } else {
      d$group <- ""
    }
    on <- if (nzchar(group.col)) d$group else d$community
    sel <- plotutil_set_names(job$plot.set, on, job.label)
    if (length(sel) > 0) {
      plotutil_set_missing(sel, on, job.label)
      d <- d[key(on) %in% key(sel), , drop = FALSE]
    }
    excl <- split.list(if ("community.exclude" %in% names(job)) job$community.exclude else "")
    d <- d[!key(d$community) %in% key(excl), , drop = FALSE]
    if (nrow(d) == 0) {
      cat(sprintf("NOTE: fig.list row '%s' matched 0 communities - no plot made.\n", job.label))
      next
    }

    ## one row per community (pooled across rows if a community appears twice in a group)
    ## $plot.pool "sum" / "mean": the names added up - groups: one panel, communities: one bar
    pool.mode <- job$.pool
    if (pool.mode %in% c("sum", "mean")) {
      if (nzchar(group.col)) d$group <- "" else d$community <- if (pool.mode == "sum") "Sum" else "Mean"
      group.col <- ""
    }
    agg.cols <- c("observation.count", "sites_sampled", "sites_detected",
                  "date.monitoringnight_sampled", "date.monitoringnight_detected")
    for (cc in agg.cols) d[[cc]] <- num(d[[cc]])
    bars <- stats::aggregate(d[agg.cols], by = list(group = d$group, community = d$community), FUN = sum)
    groups <- unique(bars$group)
    if (nzchar(group.col) && length(sel) > 0) {
      o <- match(key(groups), key(sel)); groups <- groups[order(is.na(o), o, groups)]
    } else groups <- sort(groups)
    co <- if (!nzchar(group.col) && length(sel) > 0 && pool.mode == "dodge") match(key(bars$community), key(sel)) else rep(0L, nrow(bars))   # $plot.set order
    bars <- bars[order(match(bars$group, groups), co, tolower(bars$community)), , drop = FALSE]
    rownames(bars) <- NULL

    passes.per <- key(get.setting(job, "passes.per"))
    if (!passes.per %in% c("sampled", "detected")) {
      stop(sprintf("%s: passes.per = '%s' - use 'sampled' or 'detected'.", FN, passes.per), call. = FALSE)
    }
    den <- if (passes.per == "sampled") bars$date.monitoringnight_sampled else bars$date.monitoringnight_detected
    bars$passes.per.night <- if (pool.mode == "sum") bars$observation.count else ifelse(den > 0, bars$observation.count / den, 0)
    if (pool.mode == "sum") cat(sprintf("NOTE: '%s' - $plot.pool = \"sum\": the passes bars are total passes, not passes per night.\n", job.label))

    ## colors
    pairs <- split.list(get.setting(job, "community.colors"))
    cmap <- setNames(trimws(sub("^[^=]*=", "", pairs)), key(sub("=.*$", "", pairs)))
    bars$color <- unname(cmap[key(bars$community)])
    no.col <- is.na(bars$color) | !nzchar(bars$color)
    if (any(no.col)) {
      cat(sprintf("NOTE: '%s' - no community.colors entry for: %s - default colors used.\n",
                  job.label, paste(bars$community[no.col], collapse = ", ")))
      bars$color[no.col] <- grDevices::hcl.colors(sum(no.col), "Dark 3")
    }

    hd <- plotutil_facet_relabel(stats::setNames(groups, groups), if (nzchar(group.col)) plotutil_job_text(job, "facet.label") else "", job.label, FN)
    heading <- function(g) unname(hd[match(as.character(g), names(hd))])

    l.breaks <- num.list(job, "yaxe.left.breaks")
    r.breaks <- num.list(job, "yaxe.right.breaks")
    k <- log1p(max(l.breaks)) / max(r.breaks)            # right-axis units -> left (log1p) units
    top <- max(log1p(max(l.breaks)), log1p(max(bars$passes.per.night)), k * max(bars$sites_sampled))

    settings <- list(species = spp, year = year, plot.group = group.col, passes.per = passes.per,
                     yaxe.left.breaks = l.breaks, yaxe.right.breaks = r.breaks, right.to.left = k)
    plots[[job.label]] <- list(bars = bars[, c("group", "community", agg.cols, "passes.per.night", "color")],
                               settings = settings, file = NA_character_)
    cat(sprintf("Prepared '%s': %d communit%s in %d panel(s), max passes per night %.1f.\n", job.label,
                nrow(bars), if (nrow(bars) == 1) "y" else "ies", length(groups), max(bars$passes.per.night)))
    if (!have.gg) next

    ## ---- plot ---------------------------------------------------------------
    pd <- bars
    pd$community <- factor(pd$community, levels = unique(pd$community))
    pd$panel <- factor(heading(pd$group), levels = unique(heading(groups)))
    pd$y.sampled <- pd$sites_sampled * k
    pd$y.detected <- pd$sites_detected * k
    pd$y.passes <- log1p(pd$passes.per.night)
    fills <- setNames(pd$color, as.character(pd$community))
    bw <- num.setting(job, "bar.width")
    pw <- num.setting(job, "passes.bar.width")
    right.title <- if ("yaxe.title.right" %in% names(job) && !blank(job$yaxe.title.right)) job$yaxe.title.right else "Number of Sites"
    passes.lab <- get.setting(job, "passes.legend.label")

    ## FALSE: bars with 0 are not drawn - one setting per data set (plot.zero_<data>, else plot.zero)
    zero.of <- function(nm) plotutil_zero_set(nm, plot.inputs, job, get.default)
    z.s <- zero.of("sites.sampled"); z.d <- zero.of("sites.detected"); z.p <- zero.of("passes.per.night")
    sty <- function(k, d) plotutil_style(function(x) get.setting(job, x), k, d)   # drawing settings (blank: the default)
    pass.out <- sty("passes.bar.outline.color", get.setting(job, "passes.bar.color"))
    g <- ggplot2::ggplot(pd, ggplot2::aes(x = community)) +
      ggplot2::geom_col(data = if (z.s) pd else pd[pd$sites_sampled != 0, , drop = FALSE],
                        ggplot2::aes(y = y.sampled, fill = community), width = bw,
                        alpha = num.setting(job, "sampled.alpha"), show.legend = FALSE,
                        colour = sty("sampled.bar.outline.color", NA), linewidth = sty("sampled.bar.outline.linewidth", 0.5)) +
      ggplot2::geom_col(data = if (z.d) pd else pd[pd$sites_detected != 0, , drop = FALSE],
                        ggplot2::aes(y = y.detected, fill = community), width = bw,
                        color = get.setting(job, "bar.outline.color"),
                        linewidth = num.setting(job, "bar.outline.linewidth")) +
      ggplot2::geom_col(data = if (z.p) pd else pd[pd$passes.per.night > 0, , drop = FALSE],
                        ggplot2::aes(y = y.passes, color = passes.lab), width = pw,
                        fill = get.setting(job, "passes.bar.color"), linewidth = sty("passes.bar.outline.linewidth", 0.5)) +
      ggplot2::scale_fill_manual(values = fills, breaks = names(fills),
                                 name = plotutil_title(get.setting(job, "community.legend.title")),
                                 guide = ggplot2::guide_legend(nrow = num.setting(job, "legend.nrow"), byrow = TRUE,
                                                               order = 2,
                                                               override.aes = list(alpha = 1))) +
      ggplot2::scale_color_manual(values = setNames(pass.out, passes.lab),
                                  name = NULL,
                                  guide = ggplot2::guide_legend(order = 1,
                                    override.aes = list(fill = get.setting(job, "passes.bar.color")))) +
      ggplot2::scale_y_continuous(breaks = log1p(l.breaks), labels = format(l.breaks, trim = TRUE),
                                  limits = c(0, top), expand = ggplot2::expansion(mult = c(0, 0.04)),
                                  sec.axis = ggplot2::sec_axis(~ . / k, breaks = r.breaks, name = right.title)) +
      ggplot2::labs(title = spp, x = get.setting(job, "xaxe.title"), y = get.setting(job, "yaxe.title")) +
      ggplot2::theme_bw() +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                     strip.background = ggplot2::element_rect(fill = get.setting(job, "strip.fill")),
                     strip.text = ggplot2::element_text(face = "bold", size = num.setting(job, "strip.text.size")),
                     plot.title = ggplot2::element_text(face = face.of(job, "plot.title.face"),
                                                        size = num.setting(job, "plot.title.size"),
                                                        hjust = num.setting(job, "plot.title.hjust")),
                     axis.title = ggplot2::element_text(size = num.setting(job, "axis.title.size"),
                                                        face = plotutil_face(get.setting(job, "axis.title.face"))),
                     axis.text = ggplot2::element_text(size = num.setting(job, "axis.text.size")),
                     legend.position = get.setting(job, "legend.position"),
                     legend.box = "horizontal",
                     legend.text = ggplot2::element_text(size = num.setting(job, "legend.text.size")),
                     legend.title = ggplot2::element_text(size = num.setting(job, "legend.title.size"),
                                                          face = plotutil_face(get.setting(job, "legend.title.face"))))
    if (nzchar(group.col)) g <- g + ggplot2::facet_grid(. ~ panel, scales = "free_x", space = "free_x")
    g <- g + plotutil_text_theme(function(k) get.setting(job, k))   # text sizes / faces (fig.list, plotopts)
    g <- plotutil_check_overlap(g)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
    ggplots[[job.label]] <- g

    fname <- sprintf("%s_%s_%s_%s.png", project.name, job.label, year, format(Sys.time(), "%Y%m%d%H%M%S"))
    dims <- plotutil_plot_dimensions(job, plot.inputs, job.label, "batz.plot.bar_activity.community", units = get.setting(job, "ggsave.units"))   # $plot.dimensions (returned in inches)
    sv$out(g, file.path(dir.save, fname), function(.f) plotutil_ggsave(.f, plot = g,
                    width = if (!is.null(dims)) dims[1] else num.setting(job, "plot.width") + num.setting(job, "ggsave.width.pad"),
                    height = if (!is.null(dims)) dims[2] else num.setting(job, "plot.height") + num.setting(job, "ggsave.height.pad"),
                    units = if (!is.null(dims)) "in" else get.setting(job, "ggsave.units"), dpi = num.setting(job, "ggsave.dpi"),
                    bg = "white"))
    plots[[job.label]]$file <- fname
  }

  if (length(plots) == 0) cat("No plots were made - see NOTE messages above.\n")
  invisible(list(plots = plots, ggplots = ggplots))
  })
}
