#' Heatmap of bat activity by date and time of day (v2)
#'
#' Draws ggplot2 heatmaps of observation counts (\code{$observation.count})
#' with date on the X axis and time of day on the Y axis, and saves each as
#' a PNG. Built for the output of \code{\link{batz.generate.pltfr_bat.calls}}
#' (e.g. with \code{groupby.interval = "15 min"}), but works on any data frame
#' with a date column, a time column and a count column.
#'
#' @details
#' \strong{Two ways to run it.} With \code{fig.list = NULL}, one PNG is saved
#' per \code{$group} x \code{$spp.id} combination in \code{data}, named
#' \verb{<project.name>_<group>_<spp.id>_<YYYYMMDD>to<YYYYMMDD>.png} (first
#' and last date of that combination). With a \code{fig.list}, each row with
#' \code{$plot.type = "heatmap_activity.species"} makes one faceted plot or one plot
#' per facet (see \strong{fig.list} below).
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
#' \strong{Where each setting comes from.} Every setting (\code{date.col}
#' through \code{time.interval}, plus plotopts-only settings such as
#' \code{plot.width}) is taken from, in order: (1) the function call: the
#' argument, if you passed it, or a plotopts setting typed into \code{...}
#' (e.g. \code{legend.position = "top"}); (2) the fig.list row's column of
#' that name, if filled; (3) \code{aes.plotopts} (its \code{aes.style}
#' column, then \code{$default.value}); (4) the argument's default or the
#' built-in default below. Plotopts-only
#' settings and their built-in defaults: \code{legend.title}
#' ("Number of Observations"), \code{legend.position} ("bottom"),
#' \code{midline.color} ("black"), \code{midline.linewidth} (0.6),
#' \code{facpan.numcol} (1, facet columns), \code{facpan.hgt} (3, height
#' per facet row when faceted), \code{plot.width} (10), \code{plot.height}
#' (6), \code{ggsave.units} ("in"), \code{ggsave.dpi} (300),
#' \code{plot.title.size} (12), \code{axis.title.size} (12),
#' \code{axis.text.size} (10), \code{strip.text.size} (10),
#' \code{legend.title.size} (11), \code{legend.text.size} (10),
#' \code{date.format} ("\%d \%b"; \code{"/n"} starts a new line),
#' \code{xaxe.interval} (blank = automatic; a number of 2 or more gives that
#' many evenly spaced date labels), \code{xaxe.title} (blank = "Monitoring
#' Night" or "Date"), \code{yaxe.title} ("Time of Day"). See
#' \code{pltop.heatmap_activity.species.csv}.
#'
#' \strong{Day layout.} With \code{date.col = "date.monitoringnight"} the Y
#' axis runs from noon to noon and a line (\code{midline.color}) marks
#' 00:00 (midnight). With \code{date.col = "date.calendar"}
#' (\code{"date.calander"} is also accepted) it runs from midnight to
#' midnight and the line marks 12:00 (noon); any other name also uses the
#' calendar layout, with a NOTE. Time runs upward from \code{time.start}
#' (bottom) to \code{time.end} (top); if \code{time.end} is not after
#' \code{time.start} within the day, the full day is plotted with a NOTE.
#' Records outside the range are not shown (NOTE with their count).
#'
#' \strong{Date column.} If \code{data} has a column named \code{date.col}
#' (case and \code{"."}/\code{"_"} ignored) it is used. Otherwise, for a
#' frame with \code{$date} and \code{$groupby.date}, \code{$date} is used,
#' \code{$groupby.date} telling whether it holds monitoring nights or
#' calendar dates (a \code{batz.generate.pltfr_bat.calls()} frame: monitoring
#' nights). Records before noon are moved to the next calendar day
#' (or previous monitoring night) when the layout differs from the date
#' type. Dates may be \code{Date}, date-time, or text such as
#' \code{2026-08-14}, \code{8/14/2026} or \code{20260814}.
#'
#' \strong{Time and counts.} Only the time of day is read from
#' \code{time.col} (e.g. \code{"2026-08-14 21:15:00"}, \code{"21:15"},
#' \code{"21:15:00"} or \code{"9:15 PM"}). Each record goes in the bin its
#' time falls in, and counts in the same date and bin are summed; empty
#' bins are 0. Rows with an unreadable date, time or count are dropped with
#' a NOTE. Old count headers \code{$observations.count} and \code{$obs} are
#' still accepted (used as \code{$observation.count}, with a WARNING). If \code{data} was pooled at a coarser interval than
#' \code{bin.intervals} (\code{$pool.interval}), a NOTE says each pool's
#' count goes in the bin of its start time.
#' A \code{batz.generate.pltfr_bat.calls()} frame is read as it is:
#' \code{$species} is used as \code{$spp.id}, \code{$aru.label} as
#' \code{$group}, \code{$passes.total} as \code{$observation.count} and
#' \code{$period.start} as \code{$pool.start} (the default \code{time.col}).
#'
#' \strong{Colour scale (\code{bin.scale}).}
#' \itemize{
#'   \item \code{"discrete"} (default): \code{bin.values} are the upper
#'     limits of each bin. With \code{c(0, 1, 10, 25, 50)} the bins are 0,
#'     1, 2-10, 11-25, 26-50 and 51+, so \code{bin.colors} needs one more
#'     colour than \code{bin.values}. Every bin is shown in the legend, even
#'     when no cell falls in it.
#'   \item \code{"continuous"}: a gradient from \code{min(bin.values)} to
#'     \code{max(bin.values)}, with \code{bin.colors} spread evenly. Counts
#'     above the top value get the top colour; legend ticks are at
#'     \code{bin.values}, the top one labelled e.g. \code{"20+"}.
#' }
#'
#' \strong{Named palettes.} \code{bin.colors} may be a list of colours or
#' ONE palette name from \pkg{viridis}/\pkg{viridisLite} (\code{"magma"},
#' \code{"viridis"}, ...), \pkg{scico} (\code{"batlow"}, \code{"lajolla"},
#' ...), \pkg{RColorBrewer} (\code{"YlOrRd"}, ...), \code{"Okabe-Ito"}
#' (base R) or the colorspace HCL palettes (\code{"Heat"}, \code{"Sunset"},
#' ...; drawn with base R's \code{grDevices::hcl.colors()}, which gives the
#' same colours as the \pkg{colorspace} package). Name
#' the package to be exact (\code{"scico::batlow"},
#' \code{"colorspace::YlOrRd"}); put \code{"-"} in front to reverse
#' (\code{"-magma"}). The right number of colours is taken from the
#' palette (9 for a continuous scale). colorspace has its own versions of
#' many viridis, scico and RColorBrewer palettes under the same names; a
#' bare name uses the first match in the order viridis, scico,
#' RColorBrewer, Okabe-Ito, colorspace and prints a NOTE when it clashes.
#' Only \pkg{scico} palettes need an extra package (\code{install.packages("scico")});
#' the others come with Batz.
#'
#' \strong{fig.list.} Same format as the other batz fig.list plot
#' functions. Required columns:
#' \describe{
#'   \item{\code{$plot.type}}{\code{"heatmap_activity.species"} (the function name without \code{batz.plot.}; the full name and the old value \code{"activity.heatmap"} are also read, NOTE); other rows are
#'     skipped with a NOTE.}
#'   \item{\code{$plot.name}}{Plot title and first part of the file name.}
#'   \item{\code{$facet.header}}{\code{"sppid"} (the only value
#'     implemented; other rows are skipped).}
#'   \item{\code{$facet.plot}}{\code{TRUE}: one faceted plot. \code{FALSE}:
#'     one plot per facet (facets with no data are skipped). If the column
#'     is missing, \code{TRUE} is used with a WARNING.}
#'   \item{\code{$facet.set}}{A preset (e.g. \code{"NE"}) or an ordered list
#'     (\code{"AllDet;lano;labo"}); the order is the facet order.}
#'   \item{\code{$all.detections}}{\code{TRUE} adds All detections as the
#'     first facet. It uses the \code{"All Detections"} rows of
#'     \code{data}, or the sum of every species row if there are none. The
#'     old headers \code{$all.dectections} and \code{$Alldect} are still
#'     accepted with a WARNING.}
#'   \item{\code{$40khzmyo}}{\code{TRUE} adds a 40kHzMyo facet (its own
#'     facet; a heatmap cannot overlay it).}
#'   \item{\code{$facet.label_format}}{Format of species facet titles
#'     (\code{"common_name"}, \code{"scientific_name"}, \code{"label_name"}
#'     (e.g. "Big brown (EPFU)"), \code{"label2_name"} (e.g. "Big brown bat
#'     (EPFU)"), \code{"label3_name"} (e.g. "Arizona bat (MYOC)"),
#'     \code{"code4"}, \code{"code6"}, \code{"both"}; blank =
#'     \code{"common_name"}). An
#'     older fig.list whose \code{$facet.label} holds these formats is read
#'     as \code{$facet.label_format} (WARNING).}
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
#'   \item{\code{$date.start}, \code{$date.end}}{
#'     First and last night of the plot (m/d/Y, Y-m-d or m/d/y). Blank = the
#'     first / last night in the data. Several dates separated by ";" in both
#'     (or in one, the other blank) are several windows, first with first and
#'     so on: only the nights in them are plotted.}
#'   \item{Optional: \code{$date.interval}}{X-axis label dates, separated by
#'     ";" (e.g. \code{"6/26/2026; 7/1/2026; 7/15/2026"}; m/d/Y, Y-m-d or
#'     m/d/y). The dates within \code{$date.start} to \code{$date.end} are the
#'     labels. When it holds any date, \code{$xaxe.interval} is ignored (no
#'     date within the window: no date labels, NOTE). Dates outside the window
#'     or not readable are left out (NOTE). Blank, or no readable date:
#'     \code{$xaxe.interval} is used.}
#' }
#' Optional: any setting named above (e.g. \code{$bin.scale},
#' \code{$bin.colors}, \code{$time.start}, \code{$date.format}). File names
#' are
#' \verb{<plot.name>_F_<facet.first>to<facet.last>_<plot.set>_<YYYYMMDD>to<YYYYMMDD>_<YYYYMMDDHHMMSS>.png}
#' (faceted) or
#' \verb{<plot.name>_<facet>_<plot.set>_<YYYYMMDD>to<YYYYMMDD>_<YYYYMMDDHHMMSS>.png}
#' (one per facet), with \code{"all"} for a blank \code{plot.set}. Names
#' over 100 characters are shortened as described in
#' \code{\link{batz.plot.bar_activity.site}}. See
#' \code{heat2.figlist.csv} for an example.
#'
#' @param data (required) Data frame to plot. Needs a date column (see Details), the
#'   \code{time.col} column and \code{$observation.count} (old
#'   \code{$observations.count} / \code{$obs} also read, WARNING).
#'   \code{$group} and \code{$spp.id} are used to split and select plots.
#'   Normally \code{batz.generate.pltfr_bat.calls()} output with
#'   \code{groupby.interval} under a day (\code{$species},
#'   \code{$aru.label}, \code{$passes.total}, \code{$period.start}; see
#'   Details).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param fig.list (optional, default = \code{fig.list} if that object is in your R session, else \code{NULL}) Optional data frame, one row per plot (see Details).
#'   \code{NULL} (default) = one plot per group x spp.id.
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
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) Optional plot-settings data frame
#'   (\code{pltop.heatmap_activity.species.csv}) with \code{$category},
#'   \code{$parameter}, \code{$default.value}, plus the \code{aes.style}
#'   column. Default \code{NULL}: the built-in settings are used (NOTE): the
#'   \code{pltop.heatmap_activity.species} tab of Batz_reference_db, carried by the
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
#'   Batz_reference_db): its tab \verb{pltop.heatmap_activity.species} is read.
#'   Text sizes and faces (rows \code{plot.title.size}, \code{plot.title.face},
#'   \code{axis.title.size}, \code{axis.title.face}, \code{axis.title.x.size},
#'   \code{axis.title.y.size}, \code{axis.text.size}, \code{axis.text.x.size},
#'   \code{axis.text.y.size}, \code{legend.title.size}, \code{legend.title.face},
#'   \code{legend.text.size}, \code{strip.text.size} (panel titles),
#'   \code{strip.text.face}): a blank row keeps the function's own value; the
#'   \code{.x} / \code{.y} rows override the general one for that axis.
#' @param sm.logs (optional, default = \code{NULL}) Detector logs, to tell a night an ARU ran
#'   without a bat from a night it did not run: the output of
#'   \code{\link{batz.merge_sm.logfiles}}, or a folder of
#'   \verb{*_Summary*.txt} files. See "Monitoring nights" in Details.
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{"new.project"}) Character, default \code{"new.project"}. First part
#'   of the file name when \code{fig.list = NULL} (fig.list plots are named
#'   from \code{$plot.name}).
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
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the PNG(s) are
#'   saved in (created if needed).
#'   A legend at the top or bottom that is wider than the saved image is
#'   wrapped over two or more lines, and the saved height grows by the
#'   extra legend height so the panels keep their size.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Column of
#'   \code{aes.plotopts} that overrides \code{$default.value} when filled. An
#'   old \code{overide.value} column is still read when
#'   \code{aes.style = "override.value"} and there is no
#'   \code{override.value} column.
#' @param bin.colors (optional, default = \code{c("white", "#FFFF80", "#FFFF00", "#FFAA00", "#FF5500", "#FF0000")}) Character, default \code{c("white", "#FFFF80",
#'   "#FFFF00", "#FFAA00", "#FF5500", "#FF0000")}. Colours (separated by
#'   \code{";"} in fig.list/plotopts) or one palette name (see Details).
#' @param bin.intervals (optional, default = \code{"15 min"}) Character, default \code{"15 min"}. Height of each
#'   time bin, e.g. \code{"15 min"}, \code{"30 min"}, \code{"1 hour"}. Must
#'   divide evenly into 24 hours.
#' @param bin.scale (optional, default = \code{"discrete"}) Character, default \code{"discrete"}; or
#'   \code{"continuous"}. See Details, "Colour scale".
#' @param bin.values (optional, default = \code{c(0, 1, 10, 25, 50)}) Numeric, default \code{c(0, 1, 10, 25, 50)} (or text
#'   \code{"0;1;10;25;50"} in fig.list/plotopts), in increasing order. See
#'   Details, "Colour scale".
#' @param date.col (optional, default = \code{"date.monitoringnight"}) Character, default \code{"date.monitoringnight"}. Date
#'   column, and the day layout: \code{"date.monitoringnight"} (noon to
#'   noon) or \code{"date.calendar"} (midnight to midnight).
#' @param time.col (optional, default = \code{"pool.start"}) Character, default \code{"pool.start"}. Column holding
#'   each record's time of day.
#' @param time.end (optional, default = \code{"08:00"}) Character, default \code{"08:00"}. Time at the top of
#'   the Y axis (HH:MM). With \code{"date.monitoringnight"} it may be after
#'   midnight.
#' @param time.interval (optional, default = \code{"1 hour"}) Character, default \code{"1 hour"}. Spacing of the
#'   Y-axis labels.
#' @param time.start (optional, default = \code{"15:00"}) Character, default \code{"15:00"}. Time at the bottom
#'   of the Y axis (HH:MM).
#' @param ... (optional) Plotopts settings typed into the call (e.g.
#'   \code{legend.position = "top"}, \code{plot.width = 8}); a vector is
#'   joined with ";". Used before the fig.list row and \code{aes.plotopts}
#'   (see "Where each setting comes from"). A NOTE lists the settings used
#'   and any name the function does not use.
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
#' @return Invisibly, a list:
#'   \describe{
#'     \item{data}{The binned counts, one row per plot, facet, date and time
#'       bin: \code{$facet}, \code{$date}, \code{$time} (bin start, HH:MM),
#'       \code{$observation.count}, \code{$count.bin} (legend bin;
#'       \code{NA} for a continuous scale) and \code{$plot} (file name
#'       without \code{.png}). \code{NULL} if nothing was plotted.}
#'     \item{plots}{Named list of ggplot objects (names = file names without
#'       \code{.png}).}
#'     \item{files}{Paths of the saved PNG files.}
#'   }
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
#' }
#'
#' @examples
#' \dontrun{
#' plfr <- batz.generate.pltfr_bat.calls(vetted.merged, groupby.interval = "15 min", save.auto = FALSE)
#'
#' # no fig.list: one plot per ARU label x species
#' batz.plot.heatmap_activity.species(plfr[plfr$species == "lano", ],
#'   project.name = "Riverpoint", dir.save = "C:/path/to/figures")
#'
#' # continuous scale with a named palette
#' batz.plot.heatmap_activity.species(plfr, bin.scale = "continuous",
#'   bin.values = c(0, 1, 10, 12, 20), bin.colors = "scico::lajolla")
#'
#' # fig.list + plot settings files
#' heat2.figlist <- read.csv("heat2.figlist.csv", check.names = FALSE)
#' plotopts <- read.csv("pltop.heatmap_activity.species.csv", check.names = FALSE)
#' batz.plot.heatmap_activity.species(plfr, fig.list = heat2.figlist,
#'   aes.plotopts = plotopts, dir.save = "C:/path/to/figures")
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
#' centre, 1 = right / top). Elements: \code{plot.title}, \code{axis.title.x}, \code{axis.title.y}, \code{axis.text.x}, \code{axis.text.y}, \code{legend.title}, \code{legend.text}, \code{strip.text} (\code{strip.text} = facet panel titles).
#' \code{axis.title.size}, \code{axis.title.face} and \code{axis.text.size}
#' set both axes; an element's own row wins. \code{font.family}: one font
#' for all text (sans, serif, mono or an installed font). Blank keeps the
#' plot's own value.
#'
#' Lines, points, bars and tiles (blank = the value shown in the plotopts
#' tab): \code{tile.color}, \code{tile.linewidth}, \code{midline.linetype}.
#' Colours: a name or #hex, "NA" = none; linewidth in mm; shape 0-25 or a
#' name (circle, square, triangle ...); linetype solid, dashed, dotted,
#' dotdash, longdash or twodash.
#'
#' @export
batz.plot.heatmap_activity.species <- function(data,
                                               fig.list = batz.util_session.default("fig.list", NULL),
                                               aes.plotopts = batz.util_session.default("pltop", NULL),
                                               sm.logs = NULL,
                                               project.name = batz.util_session.default("project.name", "new.project"),
                                               save.auto = TRUE,
                                               dir.save = getwd(),
                                               aes.style = "override.value",
                                               bin.colors = c("white", "#FFFF80", "#FFFF00", "#FFAA00", "#FF5500", "#FF0000"),
                                               bin.intervals = "15 min",
                                               bin.scale = "discrete",
                                               bin.values = c(0, 1, 10, 25, 50),
                                               date.col = "date.monitoringnight",
                                               time.col = "pool.start",
                                               time.end = "08:00",
                                               time.interval = "1 hour",
                                               time.start = "15:00",
                                               ...,
                                               beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.plot.heatmap_activity.species")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  if (util_is.layered(fig.list)) fig.list <- util_df.layer(fig.list, "fig.list", "batz.plot.heatmap_activity.species", need = c("plot", "plot.type", "plot.set"))
  fig.list <- util_headers.std(fig.list)   # headings with "." or "_"
  sv <- util_saver(save.auto, "batz.plot.heatmap_activity.species", plot = TRUE)   # TRUE save / FALSE / "print" / "generate <n>"

  FN <- "batz.plot.heatmap_activity.species"
  ## settings typed into the call: used before fig.list and plotopts
  plot.inputs <- plotutil_plot_inputs(plotutil_dots(...), FN)
  fig.list <- plotutil_figlist_na(fig.list)       # "NA" = heading not used by this plot type
  fig.list <- plotutil_figlist_plot(fig.list, "batz.plot.heatmap_activity.species")   # only rows with $plot = TRUE or 1
  if (is.data.frame(fig.list) && nrow(fig.list) == 0) return(invisible(list(data = NULL, plots = list(), files = character(0))))
  PLOT.TYPE <- "heatmap_activity.species"
  if (!is.data.frame(data)) stop("`data` must be a data frame.")
  if (nrow(data) == 0) stop("`data` has 0 rows - nothing to plot.")
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("ggplot2 is required - install.packages(\"ggplot2\").")

  ## ---- settings: function call (argument or ...) > fig.list row > aes.plotopts > argument / built-in default
  arg.names <- c("date.col", "time.col", "bin.intervals", "bin.values", "bin.colors", "bin.scale",
                 "time.start", "time.end", "time.interval")
  arg.given <- c(date.col = !missing(date.col), time.col = !missing(time.col),
                 bin.intervals = !missing(bin.intervals), bin.values = !missing(bin.values),
                 bin.colors = !missing(bin.colors), bin.scale = !missing(bin.scale),
                 time.start = !missing(time.start), time.end = !missing(time.end),
                 time.interval = !missing(time.interval))
  arg.vals <- mget(arg.names, envir = environment())
  ## plotopts-only settings and their built-in defaults
  OPT.DEFAULTS <- list(
    legend.title = "Number of Observations", legend.position = "bottom",
    midline.color = "black", midline.linewidth = "0.6",
    facpan.numcol = "1", facpan.hgt = "3",
    plot.width = "10", plot.height = "6", ggsave.units = "in", ggsave.dpi = "300",
    plot.title.size = "10", axis.title.size = "10", axis.text.size = "10",
    strip.text.size = "10", legend.title.size = "10", legend.text.size = "10",
    plot.title.face = "bold", axis.title.face = "bold", legend.title.face = "bold", plot.zero = "FALSE",
    date.format = "%d %b", date.interval = "", xaxe.interval = "", xaxe.title = "", yaxe.title = "Time of Day"
  )
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_aes_legacy(plotutil_dots(...), FN)   # old argument name aes.default / plotopts
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, "batz.plot.heatmap_activity.species")   # data frame, settings .csv path or pooled .xlsx path
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_default_plotopts(FN)   # built-in settings
  if (!is.null(aes.plotopts)) {
    if (!is.data.frame(aes.plotopts)) stop("`aes.plotopts` must be a data frame (e.g. read.csv(\"pltop.heatmap_activity.species.csv\")).")
    ad.canon <- canonicalize.headers(aes.plotopts, c("category", "parameter", "default.value"))
    if (length(ad.canon$missing) > 0) {
      stop("aes.plotopts is missing these headers: ", paste(ad.canon$missing, collapse = ", "))
    }
    aes.plotopts <- ad.canon$df
  }
  opt.lookup <- function(param) {
    if (is.null(aes.plotopts)) return(NA_character_)
    i <- which(plotutil_param_key(aes.plotopts$parameter) == plotutil_param_key(param))
    if (length(i) == 0) return(NA_character_)
    if (!is.na(aes.col <- plotutil_aes_style_col(aes.plotopts, aes.style))) {
      o <- aes.plotopts[[aes.col]][i[1]]
      if (!is.na(o) && nzchar(trimws(as.character(o)))) return(as.character(o))
    }
    v <- aes.plotopts$default.value[i[1]]
    if (is.na(v) || !nzchar(trimws(as.character(v)))) NA_character_ else as.character(v)
  }
  setting <- function(job, param) {
    if (param %in% arg.names && arg.given[[param]]) return(arg.vals[[param]])
    if (!is.null(v.in <- plotutil_input_get(plot.inputs, param))) return(v.in)
    if (!is.null(job) && param %in% names(job)) {
      v <- job[[param]]
      if (length(v) == 1 && !is.na(v) && nzchar(trimws(as.character(v)))) return(trimws(as.character(v)))
    }
    v <- opt.lookup(param)
    if (!is.na(v)) return(v)
    if (param %in% arg.names) return(arg.vals[[param]])
    OPT.DEFAULTS[[param]]
  }
  plotutil_plot_inputs_check(plot.inputs, c(names(OPT.DEFAULTS), arg.names, if (!is.null(aes.plotopts)) aes.plotopts$parameter,
                                             if (is.data.frame(fig.list)) names(fig.list), "plot.dimensions", "plot.dimentions"), FN)
  num.opt <- function(job, param) {
    v <- suppressWarnings(as.numeric(setting(job, param)))
    if (length(v) != 1 || is.na(v)) as.numeric(OPT.DEFAULTS[[param]]) else v
  }

  ## ---- data columns that don't depend on settings
  log.nights <- util_sm.log_nights(sm.logs, FN)                  # nights each ARU ran (NULL without sm.logs)
  data <- util_pltfr.calls_in(data, "batz.plot.heatmap_activity.species")   # old $obs / $observations.count (WARNING)
  std <- standardize.headers(names(data))
  count.idx <- match("observation_count", std)
  count.idx <- count.idx[!is.na(count.idx)]
  if (length(count.idx) == 0) stop("`data` needs an $observation.count column (old $observations.count / $obs also read).")
  group.idx <- match("group", std)
  spp.idx <- match("spp_id", std)

  ## ---- one "job" per plot request
  if (is.null(fig.list)) {
    jobs <- list(list(job = NULL, mode = "legacy"))
  } else {
    if (!is.data.frame(fig.list)) stop("`fig.list` must be a data frame (e.g. read.csv(\"heat2.figlist.csv\")).")
    fig.list <- plotutil_figlist_legacy(fig.list, FN)
    FIG.LIST.REQUIRED <- c("plot.type", "plot.name", "facet.header", "facet.plot", "facet.set",
                           "all.detections", "40khzmyo", "facet.label_format", "plot.set",
                           "date.start", "date.end")
    fl.canon <- canonicalize.headers(fig.list, FIG.LIST.REQUIRED)
    if (length(fl.canon$missing) > 0) stop("fig.list is missing these headers: ", paste(fl.canon$missing, collapse = ", "))
    fig.list <- canonicalize.headers(fl.canon$df, c("plot.group", "plot.pool", arg.names, names(OPT.DEFAULTS)))$df
    rows <- fig.list[!is.na(fig.list$plot.type) & nzchar(trimws(fig.list$plot.type)), , drop = FALSE]
    rows <- rows[!duplicated(rows), , drop = FALSE]
    ## $plot.pool: checked (ERROR and row left out when it can't be drawn); "separate" = one row per name
    rows <- plotutil_pool_rows(rows, PLOT.TYPE, function(job, job.label) {
      gc <- plotutil_group_col(job, data, c("group", "aru.label", "aru.name"), job.label); if (is.na(gc)) return(character(0))
      n <- plotutil_set_names(job$plot.set, c(as.character(data[[gc]]), if ("aru.name" %in% names(data)) as.character(data$aru.name)), job.label)
      if (length(n)) n else sort(unique(as.character(data[[gc]])))
    })
    if (!nrow(rows)) { cat("No plots were generated - see the messages above.\n"); return(invisible(list(data = NULL, plots = list(), files = character(0)))) }
    jobs <- list()
    for (j in seq_len(nrow(rows))) {
      if (!plotutil_plot_type_ok(rows$plot.type[j], FN)) {
        cat(sprintf("NOTE: %s - fig.list row %d has plot.type = '%s' - skipped (this function only draws plot.type = '%s').\n",
                    FN, j, rows$plot.type[j], PLOT.TYPE))
        next
      }
      jobs[[length(jobs) + 1]] <- list(job = rows[j, , drop = FALSE], mode = "figlist", row = j)
    }
    if (length(jobs) == 0) stop("fig.list has no plot.type = \"", PLOT.TYPE, "\" rows - nothing to plot.")
  }

  if (sv$save) dir.create(dir.save, showWarnings = FALSE, recursive = TRUE)
  all.binned <- list()
  plots <- list()
  files <- character(0)

  for (jb in jobs) {
    job <- jb$job
    job.label <- if (is.null(job)) "data" else if (nzchar(trimws(job$plot.name))) trimws(job$plot.name) else sprintf("row %d", jb$row)
    if (!is.null(job)) job.label <- plotutil_pool_title(job.label, job)

    ## ---- resolve this job's settings
    date.col.j <- setting(job, "date.col")
    time.col.j <- setting(job, "time.col")
    night.mode <- grepl("monitoringnight", date.col.j, ignore.case = TRUE)
    if (!night.mode && !grepl("calend|calander", date.col.j, ignore.case = TRUE)) {
      cat("NOTE: date.col = \"", date.col.j, "\" is not a monitoring-night column - using the calendar-day ",
          "layout (midnight to midnight).\n", sep = "")
    }
    day.offset <- if (night.mode) 720 else 0
    bin.int.j <- setting(job, "bin.intervals")
    bin.mins <- heatmap2.parse.interval(bin.int.j, "bin.intervals")
    if (1440 %% bin.mins != 0) {
      stop("`bin.intervals` = \"", bin.int.j, "\" must divide evenly into 24 hours (e.g. \"15 min\", \"30 min\", \"1 hour\").")
    }
    label.mins <- heatmap2.parse.interval(setting(job, "time.interval"), "time.interval")
    bin.vals <- heatmap2.parse.values(setting(job, "bin.values"))
    scale.mode <- tolower(trimws(setting(job, "bin.scale")))
    if (!scale.mode %in% c("discrete", "continuous")) {
      stop("`bin.scale` = \"", scale.mode, "\" must be \"discrete\" or \"continuous\".")
    }
    if (scale.mode == "continuous" && length(bin.vals) < 2) {
      stop("`bin.scale = \"continuous\"` needs at least two `bin.values` (the bottom and top of the scale).")
    }
    bin.cols <- heatmap2.resolve.colors(setting(job, "bin.colors"),
                                        n = if (scale.mode == "discrete") length(bin.vals) + 1 else NA,
                                        scale.mode = scale.mode, fn.name = FN)
    t.start <- setting(job, "time.start"); t.end <- setting(job, "time.end")
    y.start <- (heatmap2.parse.clock(t.start, "time.start") - day.offset) %% 1440
    y.end   <- (heatmap2.parse.clock(t.end, "time.end") - day.offset) %% 1440
    if (y.end <= y.start) {
      if (y.end == 0) {
        y.end <- 1440
      } else {
        cat(sprintf("NOTE: time.end (%s) is not after time.start (%s) within a %s day - plotting the full day instead.\n",
                    t.end, t.start, if (night.mode) "noon-to-noon" else "midnight-to-midnight"))
        y.start <- 0; y.end <- 1440
      }
    }

    ## ---- records for this job's date/time columns
    data.j <- data; std.j <- std; group.j <- group.idx; sets <- character(0)
    if (!is.null(job)) {
      gc <- plotutil_group_col(job, data, c("group", "aru.label", "aru.name"), job.label)
      if (nzchar(plotutil_job_text(job, "plot.group")) && is.na(gc)) next
      if (!is.na(gc)) {
        group.j <- match(gc, names(data))
        sets <- plotutil_set_names(job$plot.set, c(as.character(data[[gc]]), if ("aru.name" %in% names(data)) as.character(data$aru.name)), job.label)
        data.j <- plotutil_set_by_aruname(data, sets, gc, job.label, FN)   # $aru.name as plot.set
        plotutil_set_missing(sets, data.j[[gc]], job.label)
      }
    }
    rec <- heatmap2.records(data.j, std.j, count.idx[1], group.j, spp.idx, date.col.j, time.col.j,
                            night.mode, day.offset, bin.mins)
    if (is.null(rec)) next

    ## ---- which plots/facets this job draws
    if (jb$mode == "legacy") {
      combos <- unique(rec[, c("group", "spp.id")])
      combos <- combos[order(combos$group, combos$spp.id), , drop = FALSE]
      panels <- lapply(seq_len(nrow(combos)), function(k) {
        sub <- rec[rec$group == combos$group[k] & rec$spp.id == combos$spp.id[k], , drop = FALSE]
        sub$facet <- combos$spp.id[k]
        list(rec = sub, group = combos$group[k], spp = combos$spp.id[k])
      })
      plot.units <- lapply(panels, function(pn) list(rec = pn$rec, facets = pn$spp, faceted = FALSE,
                                                     title = paste(pn$group, "-", pn$spp),
                                                     fname = sprintf("%s_%s_%s_%sto%s.png",
                                                                     heatmap2.file.token(project.name), heatmap2.file.token(pn$group),
                                                                     heatmap2.file.token(pn$spp), format(min(pn$rec$date), "%Y%m%d"),
                                                                     format(max(pn$rec$date), "%Y%m%d")),
                                                     d.start = min(pn$rec$date), d.end = max(pn$rec$date)))
    } else {
      if (!identical(tolower(trimws(job$facet.header)), "sppid")) {
        cat(sprintf("NOTE: %s - '%s' has facet.header = '%s' - skipped ($facet.header = \"sppid\" is the only value implemented so far).\n",
                    FN, job.label, job$facet.header))
        next
      }
      faceted <- !identical(toupper(trimws(as.character(job$facet.plot))), "FALSE")
      facets <- plotutil_resolve_facet_set(job$facet.set, job.label, FN)
      if (isTRUE(as.logical(job$all.detections)) && !("All detections" %in% facets)) facets <- c("All detections", facets)
      if (isTRUE(as.logical(job[["40khzmyo"]])) && !("40khzmyo" %in% facets)) facets <- c(facets, "40khzmyo")

      ## the $plot.set names; $plot.pool: "dodge" = a panel for each, "sum" / "mean" = added up
      if (length(sets) > 0) rec <- rec[tolower(trimws(rec$group)) %in% tolower(sets), , drop = FALSE]
      if (!nrow(rec)) { cat(sprintf("NOTE: %s - '%s' matched 0 rows of data - no plot.\n", FN, job.label)); next }
      pool.mode <- job$.pool
      blank <- function(v) length(v) == 0 || is.na(v) || !nzchar(trimws(as.character(v)))
      dw <- plotutil_date_window(job$date.start, job$date.end, rec$date, job.label)
      d.start <- dw$start; d.end <- dw$end
      if (!is.null(dw$days)) rec <- rec[as.numeric(rec$date) %in% as.numeric(dw$days), , drop = FALSE]
      rec <- rec[rec$date >= d.start & rec$date <= d.end, , drop = FALSE]
      if (!nrow(rec)) { cat(sprintf("NOTE: %s - '%s' matched 0 rows of data - no plot.\n", FN, job.label)); next }
      if (pool.mode == "mean") {
        dn <- plotutil_parse_date(as.character(data.j[[if ("date" %in% std) match("date", std) else match(standardize.headers(date.col.j), std)]]))
        nr <- data.j; nr$date.parsed <- dn; nr$.name <- if (is.na(group.j)) "all" else as.character(data.j[[group.j]])
        if (length(sets)) nr <- nr[tolower(trimws(nr$.name)) %in% tolower(sets), , drop = FALSE]
        nights <- plotutil_monitor_nights(nr, ".name", log.nights, job.label)
        rec$count <- plotutil_pool_sum(rec$count, rec$date, nights)
      }
      name.levels <- if (pool.mode == "dodge") plotutil_set_order(rec$group, sets) else character(0)

      ## species of each record, as facet names
      simple <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))
      rec.spp <- simple(rec$spp.id)
      is.alldet <- rec.spp %in% c("alldetections", "alldet")
      is.khz <- rec.spp %in% c("40khzmyo", "40kmyo")
      rec.common <- rep(NA_character_, nrow(rec))
      if (any(!is.alldet & !is.khz)) {
        utils::capture.output(rc <- batz.batusa_recode.names(rec$spp.id[!is.alldet & !is.khz], batname.format.out = "common_name"))
        rec.common[!is.alldet & !is.khz] <- rc
      }
      facet.recs <- list()
      for (fc in facets) {
        sf <- simple(fc)
        if (sf == "alldetections") {
          sub <- rec[is.alldet, , drop = FALSE]
          if (nrow(sub) == 0 && nrow(rec) > 0) {
            sub <- rec[!is.khz, , drop = FALSE]
            cat(sprintf("NOTE: %s - '%s' data has no \"All Detections\" rows - All detections = every species row summed.\n", FN, job.label))
          }
        } else if (sf == "40khzmyo") {
          sub <- rec[is.khz, , drop = FALSE]
        } else {
          sub <- rec[!is.na(rec.common) & simple(rec.common) == sf, , drop = FALSE]
        }
        facet.recs[[fc]] <- sub
      }
      labs <- plotutil_facet_labels(facets, setting(job, "facet.label_format"), job.label, FN, alt = plotutil_job_text(job, "facet.label"))
      ids <- plotutil_facet_id(facets, "sppid")
      set.tok <- if (length(sets) > 0) sets else ""
      if (pool.mode %in% c("sum", "mean")) set.tok <- paste0(paste(if (length(sets)) sets else "all", collapse = "+"), "-", pool.mode)
      ## "dodge" with several names: a panel per name (and species), titled "<name>" or "<name> - <species>"
      by.name <- length(name.levels) > 1
      pan <- function(n, fl) if (length(facets) == 1 || !faceted) n else paste(n, "-", fl)
      if (faceted) {
        allrec <- do.call(rbind, lapply(facets, function(fc) {
          s <- facet.recs[[fc]]; if (nrow(s) == 0) return(NULL)
          s$facet <- if (by.name) pan(name.levels[match(tolower(trimws(s$group)), tolower(trimws(name.levels)))], labs[[fc]]) else labs[[fc]]; s }))
        if (is.null(allrec)) {
          cat(sprintf("NOTE: %s - '%s' matched 0 rows of data - no plot.\n", FN, job.label)); next
        }
        plot.units <- list(list(rec = allrec, facets = if (by.name) unlist(lapply(facets, function(fc) pan(name.levels, labs[[fc]]))) else unname(labs[facets]), faceted = TRUE, title = job.label,
                                fname = plotutil_figlist_filename(job$plot.name, ids, TRUE, set.tok, d.start, d.end, fn.name = FN),
                                d.start = d.start, d.end = d.end))
      } else {
        plot.units <- list()
        for (k in seq_along(facets)) {
          s <- facet.recs[[facets[k]]]
          if (nrow(s) == 0) {
            cat(sprintf("NOTE: %s - '%s' facet '%s' has no data in range - no plot for it.\n", FN, job.label, labs[[facets[k]]]))
            next
          }
          s$facet <- if (by.name) name.levels[match(tolower(trimws(s$group)), tolower(trimws(name.levels)))] else labs[[facets[k]]]
          plot.units[[length(plot.units) + 1]] <- list(
            rec = s, facets = if (by.name) name.levels else unname(labs[[facets[k]]]), faceted = by.name, title = if (by.name) paste(job.label, "-", labs[[facets[k]]]) else job.label,
            fname = plotutil_figlist_filename(job$plot.name, ids[k], FALSE, set.tok, d.start, d.end, fn.name = FN),
            d.start = d.start, d.end = d.end)
        }
      }
    }

    ## ---- draw and save each plot
    for (pu in plot.units) {
      out <- heatmap2.draw(pu, job = job, setting = setting, num.opt = num.opt, bin.mins = bin.mins,
                           bin.vals = bin.vals, bin.cols = bin.cols, scale.mode = scale.mode,
                           y.start = y.start, y.end = y.end, label.mins = label.mins,
                           day.offset = day.offset, night.mode = night.mode, fn.name = FN,
                           t.start = t.start, t.end = t.end)
      fname <- file.path(dir.save, pu$fname)
      n.rows <- if (pu$faceted) ceiling(length(pu$facets) / max(1, num.opt(job, "facpan.numcol"))) else 1
      height <- if (pu$faceted && n.rows > 1) num.opt(job, "facpan.hgt") * n.rows + 1.5 / plotutil_to_inch(1, setting(job, "ggsave.units")) else num.opt(job, "plot.height")
      out$plot <- out$plot + plotutil_text_theme(function(k) setting(job, k))   # text sizes / faces (call, fig.list, plotopts)
      out$plot <- plotutil_check_overlap(out$plot)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
      dims <- plotutil_plot_dimensions(job, plot.inputs, job.label, FN, units = setting(job, "ggsave.units"))   # $plot.dimensions (returned in inches)
      sv$out(out$plot, fname, function(.f) plotutil_ggsave(.f, plot = out$plot, width = if (!is.null(dims)) dims[1] else num.opt(job, "plot.width"),
                      height = if (!is.null(dims)) dims[2] else height,
                      units = if (!is.null(dims)) "in" else setting(job, "ggsave.units"), dpi = num.opt(job, "ggsave.dpi")))
      key <- sub("\\.png$", "", basename(fname))
      plots[[key]] <- out$plot
      out$grid$plot <- key
      all.binned[[length(all.binned) + 1]] <- out$grid
      files <- c(files, fname)
    }
  }

  binned <- if (length(all.binned) > 0) do.call(rbind, all.binned) else NULL
  if (!is.null(binned)) rownames(binned) <- NULL
  invisible(list(data = binned, plots = plots, files = files))
  })
}


#' Build per-record bins for batz.plot.heatmap_activity.species() (internal)
#'
#' Reads the date, time, count, group and spp.id columns of \code{data},
#' converts monitoring-night/calendar dates to the layout in use, drops
#' unusable rows (with a NOTE) and returns one row per record with its
#' time \code{$bin} (minutes from the day start). \code{NULL} if nothing is
#' usable.
#' @keywords internal
#' @noRd
heatmap2.records <- function(data, std, count.idx, group.idx, spp.idx, date.col, time.col,
                             night.mode, day.offset, bin.mins) {
  counts.raw <- suppressWarnings(as.numeric(data[[count.idx]]))

  date.idx <- match(standardize.headers(date.col), std)
  if (!is.na(date.idx)) {
    source.night <- night.mode
  } else {
    gbd.idx <- match("groupby_date", std)
    d.idx <- match("date", std)
    if (is.na(gbd.idx) || is.na(d.idx)) {
      stop("`data` has no `", date.col, "` column (and no $date + $groupby.date to use instead).")
    }
    gbd <- unique(as.character(data[[gbd.idx]]))
    gbd.night <- grepl("monitoringnight", gbd, ignore.case = TRUE)
    if (length(unique(gbd.night)) > 1) stop("`data`'s $groupby.date mixes monitoring-night and calendar dates.")
    date.idx <- d.idx
    source.night <- gbd.night[1]
  }
  dates <- heatmap2.parse.date(data[[date.idx]], names(data)[date.idx])

  time.idx <- match(standardize.headers(time.col), std)
  if (is.na(time.idx)) stop("`data` has no `", time.col, "` column.")
  clock <- heatmap2.time.of.day(data[[time.idx]])

  ## monitoring-night dates <-> calendar dates: a record before noon
  ## belongs to the next calendar day after its monitoring night
  if (source.night && !night.mode) {
    dates <- dates + ifelse(!is.na(clock) & clock < 720, 1, 0)
    cat("NOTE: dates are monitoring nights - records before noon moved to the next calendar day for the calendar layout.\n")
  } else if (!source.night && night.mode) {
    dates <- dates - ifelse(!is.na(clock) & clock < 720, 1, 0)
    cat("NOTE: dates are calendar days - records before noon moved to the previous monitoring night.\n")
  }

  groups <- if (!is.na(group.idx)) as.character(data[[group.idx]]) else rep("allgroups", nrow(data))
  spps   <- if (!is.na(spp.idx)) as.character(data[[spp.idx]]) else rep("allspp", nrow(data))

  bad <- is.na(dates) | is.na(clock) | is.na(counts.raw)
  if (any(bad)) cat(sprintf("NOTE: %d row(s) had an unreadable date, time or count - dropped.\n", sum(bad)))
  keep <- !bad
  if (!any(keep)) {
    cat("NOTE: `data` has no rows with a usable date, time and count - nothing to plot.\n")
    return(NULL)
  }

  if ("pool.interval" %in% names(data)) {
    pool.lab <- unique(as.character(data$pool.interval[keep]))
    pool.mins <- suppressWarnings(vapply(pool.lab, function(p) tryCatch(heatmap2.parse.interval(p, "pool.interval"),
                                                                        error = function(e) NA_real_), numeric(1)))
    if (any(!is.na(pool.mins) & pool.mins > bin.mins)) {
      cat(sprintf("NOTE: data was pooled at %s, coarser than bin.intervals (%g min) - each pool's count goes in the bin its start time falls in.\n",
                  paste(pool.lab, collapse = ", "), bin.mins))
    }
  }

  pos <- (clock[keep] - day.offset) %% 1440
  data.frame(group = groups[keep], spp.id = spps[keep], date = dates[keep],
             bin = floor(pos / bin.mins) * bin.mins, count = counts.raw[keep],
             stringsAsFactors = FALSE)
}


#' Draw one heatmap for batz.plot.heatmap_activity.species() (internal)
#'
#' \code{pu$rec} holds the records (with \code{$facet}) and
#' \code{pu$facets} the facet labels in order. Fills a full date x time-bin
#' grid per facet (empty = 0) and returns \code{list(plot, grid)}.
#' @keywords internal
#' @noRd
heatmap2.draw <- function(pu, job, setting, num.opt, bin.mins, bin.vals, bin.cols, scale.mode,
                          y.start, y.end, label.mins, day.offset, night.mode, fn.name, t.start, t.end) {
  rec <- pu$rec
  all.dates <- seq(pu$d.start, pu$d.end, by = "day")
  all.bins <- seq(0, 1440 - bin.mins, by = bin.mins)
  grids <- lapply(pu$facets, function(fc) {
    sub <- rec[rec$facet == fc, , drop = FALSE]
    g <- expand.grid(date = all.dates, bin = all.bins)
    if (nrow(sub) > 0) {
      agg <- stats::aggregate(count ~ date + bin, data = sub, FUN = sum)
      g <- merge(g, agg, by = c("date", "bin"), all.x = TRUE)
    } else {
      g$count <- NA_real_
    }
    g$count[is.na(g$count)] <- 0
    g$facet <- fc
    g
  })
  grid <- do.call(rbind, grids)
  n.outside <- sum(rec$count[rec$bin + bin.mins <= y.start | rec$bin >= y.end])
  if (n.outside > 0) {
    cat(sprintf("NOTE: %s - '%s': %s observation(s) fall outside time.start-time.end (%s-%s) and are not shown.\n",
                fn.name, pu$title, format(n.outside), t.start, t.end))
  }
  grid <- grid[grid$bin + bin.mins > y.start & grid$bin < y.end, , drop = FALSE]
  grid$y <- grid$bin + bin.mins / 2
  grid$facet <- factor(grid$facet, levels = pu$facets)
  grid <- grid[order(grid$facet, grid$date, grid$bin), , drop = FALSE]

  ## ---- fill scale
  top.label <- paste0(format(floor(max(bin.vals)) + 1, trim = TRUE), "+")
  if (scale.mode == "discrete") {
    bin.labels <- character(length(bin.vals) + 1)
    for (i in seq_along(bin.vals)) {
      if (i == 1) {
        bin.labels[i] <- format(bin.vals[i], trim = TRUE)
      } else {
        lo <- floor(bin.vals[i - 1]) + 1
        bin.labels[i] <- if (lo >= bin.vals[i]) format(bin.vals[i], trim = TRUE) else
          paste0(format(lo, trim = TRUE), "-", format(bin.vals[i], trim = TRUE))
      }
    }
    bin.labels[length(bin.labels)] <- top.label
    grid$count.bin <- factor(bin.labels[findInterval(grid$count, bin.vals, left.open = TRUE) + 1], levels = bin.labels)
    ## every bin keeps its colour in the legend, used or not (2026-10-09 fix:
    ## ggplot2 >= 3.5 leaves unused legend keys blank unless the layer has
    ## show.legend = TRUE)
    fill.aes <- ggplot2::aes(fill = count.bin)
    fill.scale <- ggplot2::scale_fill_manual(values = stats::setNames(bin.cols, bin.labels), limits = bin.labels,
                                             drop = FALSE, name = plotutil_title(setting(job, "legend.title")))
    fill.guide <- ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5,
                                                               override.aes = list(fill = unname(bin.cols))))
  } else {
    lim <- range(bin.vals)
    brk.labels <- format(bin.vals, trim = TRUE)
    brk.labels[length(brk.labels)] <- paste0(format(max(bin.vals), trim = TRUE), "+")
    fill.aes <- ggplot2::aes(fill = count)
    fill.scale <- ggplot2::scale_fill_gradientn(colours = bin.cols, limits = lim, breaks = bin.vals, labels = brk.labels,
                                                oob = function(x, range = c(0, 1), only.finite = TRUE) pmin(pmax(x, range[1]), range[2]),
                                                name = plotutil_title(setting(job, "legend.title")))
    fill.guide <- ggplot2::guides(fill = ggplot2::guide_colourbar(title.position = "top", title.hjust = 0.5,
                                                                  barwidth = grid::unit(12, "lines")))
  }

  ## ---- axes
  clock.label <- function(m) {
    m <- (m + day.offset) %% 1440
    sprintf("%02d:%02d", m %/% 60, m %% 60)
  }
  y.breaks <- seq(y.start, y.end, by = label.mins)
  y.labels <- clock.label(y.breaks)
  if (y.end == 1440 && !night.mode) y.labels[y.breaks == 1440] <- "24:00"
  date.fmt <- gsub("/n", "\n", setting(job, "date.format"), fixed = TRUE)
  n.x <- suppressWarnings(as.numeric(setting(job, "xaxe.interval")))
  date.int <- plotutil_date_interval(setting(job, "date.interval"), pu$d.start, pu$d.end, pu$title)
  x.scale <- if (!is.null(date.int)) {                                 # $date.interval replaces $xaxe.interval
    ggplot2::scale_x_date(breaks = date.int, date_labels = date.fmt)
  } else if (!is.na(n.x) && n.x >= 2) {
    ggplot2::scale_x_date(breaks = seq(pu$d.start, pu$d.end, length.out = round(n.x)), date_labels = date.fmt)
  } else {
    ggplot2::scale_x_date(date_labels = date.fmt)
  }
  x.title <- setting(job, "xaxe.title")
  if (!nzchar(x.title)) x.title <- if (night.mode) "Monitoring Night" else "Date"

  zero <- plotutil_plot_zero(setting(job, "plot.zero"))              # FALSE: tiles with 0 are not drawn
  p <- ggplot2::ggplot(if (zero) grid else grid[grid$count != 0, , drop = FALSE], ggplot2::aes(x = date, y = y)) +
    ggplot2::geom_tile(fill.aes, width = 1, height = bin.mins, show.legend = TRUE,
                       colour = plotutil_style(function(k) setting(job, k), "tile.color", NA),
                       linewidth = plotutil_style(function(k) setting(job, k), "tile.linewidth", 0.1)) +
    fill.scale + x.scale +
    ggplot2::scale_y_continuous(breaks = y.breaks, labels = y.labels) +
    ggplot2::coord_cartesian(ylim = c(y.start, y.end), expand = FALSE) +
    ggplot2::labs(x = x.title, y = setting(job, "yaxe.title"), title = pu$title) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid       = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.background  = ggplot2::element_rect(fill = "white", color = NA),
      panel.border     = ggplot2::element_rect(fill = NA, color = "black", linewidth = 0.5),
      axis.ticks       = ggplot2::element_line(color = "black", linewidth = 0.3),
      legend.position  = setting(job, "legend.position"),
      legend.key       = ggplot2::element_rect(color = "grey60", linewidth = 0.3),
      plot.title       = ggplot2::element_text(size = num.opt(job, "plot.title.size"), face = plotutil_face(setting(job, "plot.title.face"))),
      axis.title       = ggplot2::element_text(size = num.opt(job, "axis.title.size"), face = plotutil_face(setting(job, "axis.title.face"))),
      axis.text        = ggplot2::element_text(size = num.opt(job, "axis.text.size")),
      strip.text       = ggplot2::element_text(size = num.opt(job, "strip.text.size")),
      legend.title     = ggplot2::element_text(size = num.opt(job, "legend.title.size"), face = plotutil_face(setting(job, "legend.title.face"))),
      legend.text      = ggplot2::element_text(size = num.opt(job, "legend.text.size"))
    ) +
    fill.guide
  if (720 > y.start && 720 < y.end) {
    p <- p + ggplot2::geom_hline(yintercept = 720, color = setting(job, "midline.color"),
                                 linewidth = num.opt(job, "midline.linewidth"),
                                 linetype = plotutil_style(function(k) setting(job, k), "midline.linetype", "solid"))
  }
  if (isTRUE(pu$faceted)) {
    p <- p + ggplot2::facet_wrap(~facet, ncol = max(1, num.opt(job, "facpan.numcol")), drop = FALSE)
  }

  grid$time <- clock.label(grid$bin)
  out.grid <- data.frame(facet = as.character(grid$facet), date = grid$date, time = grid$time,
                         observation.count = grid$count, stringsAsFactors = FALSE)
  out.grid$count.bin <- if (scale.mode == "discrete") as.character(grid$count.bin) else NA_character_
  list(plot = p, grid = out.grid)
}


#' bin.values from a number vector or "0;1;10;25;50" text (internal)
#' @keywords internal
#' @noRd
heatmap2.parse.values <- function(x) {
  v <- if (is.numeric(x)) x else suppressWarnings(as.numeric(trimws(strsplit(paste(x, collapse = ";"), "[;,]")[[1]])))
  if (length(v) < 1 || any(is.na(v)) || is.unsorted(v, strictly = TRUE)) {
    stop("`bin.values` must be numbers in increasing order, e.g. c(0, 1, 10, 25, 50) or \"0;1;10;25;50\".")
  }
  v
}


#' Known palette names, by package (internal)
#'
#' Used to find which package a bare palette name belongs to (and to spot
#' clashes). Installed packages are asked for their own current list;
#' these built-in lists are only used when a package isn't installed, so
#' the NOTE can say which package to install.
#' @keywords internal
#' @noRd
heatmap2.palette.names <- function() {
  scico.names <- if (requireNamespace("scico", quietly = TRUE)) scico::scico_palette_names() else
    c("acton", "bam", "bamako", "bamO", "batlow", "batlowK", "batlowW", "berlin", "bilbao", "broc", "brocO",
      "buda", "bukavu", "cork", "corkO", "davos", "devon", "fes", "glasgow", "grayC", "hawaii", "imola",
      "lajolla", "lapaz", "lipari", "lisbon", "managua", "navia", "naviaW", "nuuk", "oleron", "oslo",
      "roma", "romaO", "tofino", "tokyo", "turku", "vanimo", "vik", "vikO")
  brewer.names <- rownames(RColorBrewer::brewer.pal.info)
  cs.names <- grDevices::hcl.pals()   # base R's copy of the colorspace HCL palettes
  list(viridis = c("magma", "inferno", "plasma", "viridis", "cividis", "rocket", "mako", "turbo"),
       scico = scico.names, RColorBrewer = brewer.names, `Okabe-Ito` = "Okabe-Ito", colorspace = cs.names)
}


#' Turn bin.colors into a colour vector (internal)
#'
#' \code{x}: colours (vector, or one string separated by ";") or one
#' palette name, optionally "pkg::name" and/or a leading "-" (reverse).
#' \code{n}: colours needed (discrete); \code{NA} for continuous (any
#' number >= 2 of given colours is used as-is; a palette gives 9).
#' @keywords internal
#' @noRd
heatmap2.resolve.colors <- function(x, n, scale.mode, fn.name) {
  x <- as.character(x)
  if (length(x) == 1) x <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  x <- x[nzchar(x)]
  is.color <- function(v) vapply(v, function(cc) !inherits(try(grDevices::col2rgb(cc), silent = TRUE), "try-error"), logical(1))

  if (length(x) == 1 && !is.color(x)) {
    ## ---- a palette name
    spec <- x
    rev.flag <- startsWith(spec, "-")
    if (rev.flag) spec <- substring(spec, 2)
    pkg <- NA_character_
    if (grepl("::", spec, fixed = TRUE)) {
      pkg <- sub("::.*$", "", spec)
      spec <- sub("^.*::", "", spec)
    }
    simple <- function(v) gsub("[^a-z0-9]", "", tolower(v))
    pkg.alias <- c(viridis = "viridis", viridislite = "viridis", scico = "scico", rcolorbrewer = "RColorBrewer",
                   brewer = "RColorBrewer", colorspace = "colorspace", okabeito = "Okabe-Ito", grdevices = "Okabe-Ito")
    known <- heatmap2.palette.names()
    hits <- names(known)[vapply(known, function(nm) simple(spec) %in% simple(nm), logical(1))]
    if (!is.na(pkg)) {
      p2 <- pkg.alias[simple(pkg)]
      if (is.na(p2)) stop(sprintf("%s: bin.colors = '%s' - '%s' is not one of viridis, scico, RColorBrewer, colorspace, Okabe-Ito.", fn.name, x, pkg))
      if (!(p2 %in% hits)) stop(sprintf("%s: bin.colors = '%s' - no palette '%s' in %s.", fn.name, x, spec, p2))
      use <- p2
    } else {
      if (length(hits) == 0) {
        stop(sprintf("%s: bin.colors = '%s' is not a colour or a known palette (viridis, scico, RColorBrewer, Okabe-Ito, colorspace).", fn.name, x))
      }
      use <- hits[1]
      if (length(hits) > 1) {
        cat(sprintf("NOTE: %s - palette '%s' is in %s; used %s. Write e.g. '%s::%s' to pick another.\n",
                    fn.name, spec, paste(hits, collapse = " and "), use, hits[2], spec))
      }
    }
    name <- known[[use]][simple(known[[use]]) == simple(spec)][1]
    if (is.na(name)) name <- spec
    k <- if (is.na(n)) 9 else n
    need <- function(p) if (!requireNamespace(p, quietly = TRUE)) stop(sprintf("%s: bin.colors palette '%s' needs the %s package - install.packages(\"%s\").", fn.name, x, p, p))
    cols <- switch(use,
      viridis = viridisLite::viridis(k, option = name),
      scico = { need("scico"); scico::scico(k, palette = name) },
      RColorBrewer = {
        mx <- RColorBrewer::brewer.pal.info[name, "maxcolors"]
        base <- RColorBrewer::brewer.pal(max(3, min(k, mx)), name)
        if (k > mx) grDevices::colorRampPalette(base)(k) else base[seq_len(k)]
      },
      `Okabe-Ito` = {
        base <- unname(grDevices::palette.colors(palette = "Okabe-Ito"))
        if (k > length(base)) {
          cat(sprintf("NOTE: %s - Okabe-Ito has %d colours; %d needed - colours were blended to fill.\n", fn.name, length(base), k))
          grDevices::colorRampPalette(base)(k)
        } else base[seq_len(k)]
      },
      colorspace = grDevices::hcl.colors(k, palette = name))
    cols <- unname(as.character(cols))
    if (rev.flag) cols <- rev(cols)
    return(cols)
  }

  ## ---- a list of colours
  bad <- x[!is.color(x)]
  if (length(bad) > 0) stop(sprintf("%s: bin.colors has value(s) that aren't colours: %s.", fn.name, paste(bad, collapse = ", ")))
  if (!is.na(n) && length(x) != n) {
    stop(sprintf("%s: bin.colors needs %d colours for bin.scale = \"discrete\" (one more than bin.values, for counts above the top value) - got %d.",
                 fn.name, n, length(x)))
  }
  if (is.na(n) && length(x) < 2) stop(sprintf("%s: bin.scale = \"continuous\" needs at least 2 colours (or a palette name).", fn.name))
  x
}


#' Helpers for batz.plot.heatmap_activity.species() (internal)
#'
#' \code{heatmap2.parse.interval()} turns \code{"15 min"},
#' \code{"1 hour"} etc. into minutes; \code{heatmap2.parse.clock()} turns
#' \code{"15:00"} into minutes from midnight; \code{heatmap2.time.of.day()}
#' pulls the time of day out of a date-time or time value;
#' \code{heatmap2.parse.date()} reads a date column in one of the common
#' formats; \code{heatmap2.file.token()} makes a value safe for a file name.
#' @keywords internal
#' @noRd
heatmap2.parse.interval <- function(x, arg) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) stop("`", arg, "` must be one text value, e.g. \"15 min\" or \"1 hour\".")
  s <- tolower(gsub("\\s+", "", x))
  m <- regmatches(s, regexec("^([0-9]*\\.?[0-9]+)?(minutes|minute|mins|min|m|hours|hour|hrs|hr|h)$", s))[[1]]
  if (length(m) == 0) stop("`", arg, "` = \"", x, "\" not recognized - use a number and minutes or hours, e.g. \"15 min\" or \"1 hour\".")
  n <- if (nzchar(m[2])) as.numeric(m[2]) else 1
  mins <- n * if (substr(m[3], 1, 1) == "h") 60 else 1
  if (!is.finite(mins) || mins < 1 || abs(mins - round(mins)) > 1e-9 || mins > 1440) {
    stop("`", arg, "` = \"", x, "\" must be a whole number of minutes, from 1 minute to 24 hours.")
  }
  mins
}

#' @keywords internal
#' @noRd
heatmap2.parse.clock <- function(x, arg) {
  m <- regmatches(trimws(x), regexec("^([0-9]{1,2}):([0-9]{2})(:([0-9]{2}))?$", trimws(x)))[[1]]
  if (length(m) == 0) stop("`", arg, "` = \"", x, "\" must be a time like \"15:00\".")
  h <- as.numeric(m[2]); mi <- as.numeric(m[3])
  if (h > 24 || mi > 59 || (h == 24 && mi > 0)) stop("`", arg, "` = \"", x, "\" is not a valid time.")
  h * 60 + mi
}

#' @keywords internal
#' @noRd
heatmap2.time.of.day <- function(x) {
  x <- trimws(as.character(x))
  m <- regmatches(x, regexec("(^|[ T])([0-9]{1,2}):([0-9]{2})(:([0-9]{2}))?\\s*([AaPp][Mm])?", x))
  vapply(m, function(p) {
    if (length(p) == 0) return(NA_real_)
    h <- as.numeric(p[3]); mi <- as.numeric(p[4]); sec <- if (nzchar(p[6])) as.numeric(p[6]) else 0
    ampm <- tolower(p[7])
    if (ampm == "pm" && h < 12) h <- h + 12
    if (ampm == "am" && h == 12) h <- 0
    if (h > 23 || mi > 59) return(NA_real_)
    h * 60 + mi + sec / 60
  }, numeric(1))
}

#' @keywords internal
#' @noRd
heatmap2.parse.date <- function(x, label) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(format(x, "%Y-%m-%d")))
  x <- trimws(as.character(x))
  x <- sub("[ T].*$", "", x)                 # drop any time part
  present <- x[!is.na(x) & nzchar(x)]
  for (fmt in c("%Y-%m-%d", "%m/%d/%Y", "%Y/%m/%d", "%m/%d/%y", "%Y%m%d")) {
    d <- as.Date(present, format = fmt)
    if (length(present) > 0 && !any(is.na(d)) && all(as.numeric(format(d, "%Y")) > 1900)) {
      return(as.Date(x, format = fmt))
    }
  }
  stop("Could not read the dates in $", label, " - expected e.g. 2026-08-14 or 8/14/2026.")
}

#' @keywords internal
#' @noRd
heatmap2.file.token <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]+", "-", trimws(as.character(x)))
  if (!nzchar(x)) "NA" else x
}
