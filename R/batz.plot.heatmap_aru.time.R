#' Plot an SM4Bat detector's operational-time heatmap
#'
#' Draws a night-by-time-of-night heatmap of how many minutes an SM4Bat
#' detector was recording in each interval of the night, from an
#' already-summarized per-interval table (\code{$mins.oper},
#' \code{$mins2.noon.mon}). Dawn, Dusk and Midnight reference lines are drawn
#' as in \code{\link{batz.plot.barfloat_detect.1st.last}}. The Y axis is the
#' time of night on a Noon-to-Noon axis, limited by \code{time.start} and
#' \code{time.end} (or by the ARUs' recording schedule); the X axis is the
#' date. All text is in \code{font.family} (default Arial). One single-panel PNG is
#' saved per \code{fig.list} row whose \code{$plot.type} is
#' \code{"heatmap_aru.time"}.
#'
#' @param data (required) Data frame of per-ARU, per-interval operational-time records.
#'   Required columns: \code{$aru.name}, \code{$date.monitoringnight},
#'   \code{$mins.oper} (minutes recorded in the interval),
#'   \code{$mins2.noon.mon} (minutes from that night's noon to the interval).
#'   A column named exactly \code{aru} is used as \code{$aru.name} when there
#'   is no \code{aru.name} column. Optional: \code{$aru.schedule} (as in
#'   \code{\link{batz.generate.pltfr_sm4}} output), used for the Y-axis
#'   limits when \code{time.start} or \code{time.end} is blank.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param suntimes (optional, default = \code{suntimes} if that object is in your R session, else \code{NULL}) Optional, default \code{NULL}: no Dawn and Dusk lines are
#'   drawn (the Midnight line still is). Otherwise a data frame of sunrise
#'   and sunset times, e.g. the output of
#'   \code{\link{batz.generate_suntimes.arulist}}. Required columns:
#'   \code{$aru.name}, \code{$date}, \code{$date.monitoringnight},
#'   \code{$sunregion}, \code{$time.zone}, \code{$sunregion.type},
#'   \code{$schedule1}, \code{$schedule2}, \code{$sunset},
#'   \code{$sunset.unix}, \code{$sunrise}, \code{$sunrise.unix},
#'   \code{$sunrise.monitoringnight}, \code{$sunrise.monitoringnight.unix}
#'   (old spellings \code{schedual1} / \code{schedual2} are still accepted).
#'   Only \code{$aru.name}, \code{$date}, \code{$time.zone}, \code{$sunset}
#'   (Dusk) and \code{$sunrise.monitoringnight} (Dawn: the sunrise that ends
#'   the night starting on \code{$date}) are used for drawing.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param fig.list (required, unless \code{fig.list} is an object in your R session) Data frame, one row per plot. Required columns:
#'   \code{$plot.type}, \code{$plot.name}, \code{$plot.set},
#'   \code{$date.format}, \code{$date.start}, \code{$date.end},
#'   \code{$xaxe.interval}, \code{$xaxe.title}, \code{$yaxe.title}.
#'   Optional: \code{$date.interval}, \code{$facet.label}, \code{$time.start}, \code{$time.end},
#'   \code{$time.interval}. Other columns (species and facet columns of a
#'   shared fig.list) are ignored.
#'   See Details.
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
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) Data frame of plot settings (plotopts), one row per
#'   parameter, e.g. \verb{pltop.heatmap_aru.time.csv}. Required columns:
#'   \code{$category}, \code{$parameter}, \code{$default.value}. The custom
#'   style column (named by \code{aes.style}) and \code{$notes} are
#'   optional. See "plotopts" in Details.
#'   Default \code{NULL}: the built-in settings are used (NOTE): the
#'   \code{pltop.heatmap_aru.time} tab of Batz_reference_db, carried by the
#'   package. A data frame given here is used instead.
#'   (The old argument name \code{aes.default} is still read, with a WARNING.)
#'   Optional rows \code{plot.title.face}, \code{axis.title.face} and
#'   \code{legend.title.face} (\code{"plain"}, \code{"bold"}, \code{"italic"},
#'   \code{"bold.italic"}) set the title fonts; a missing row gives bold.
#'   \code{plot.zero} (the fig.list column \code{$plot.zero}, the plotopts row or typed into the call), default
#'   \code{FALSE}: values of 0 (bars, tiles, cells) are not drawn; \code{TRUE}
#'   draws them.
#'   Optional row \code{strip.text.size}: size of the facet panel titles
#'   (a missing row gives 10).
#'   Optional rows \code{font.family} (default \code{"Arial"}) and
#'   \code{legend.scalebar} (\code{"below"} or \code{"right"}, default
#'   \code{"below"}); see "plotopts" in Details.
#'   \code{aes.plotopts} can also be the path to a settings .csv file, or to a
#'   pooled .xlsx workbook (e.g. from \code{\link{batz.generate_plotopts}} or
#'   Batz_reference_db): its tab \verb{pltop.heatmap_aru.time} is read.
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
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder every PNG is
#'   saved into.
#'   A legend at the top or bottom that is wider than the saved image is
#'   wrapped over two or more lines, and the saved height grows by the
#'   extra legend height so the panels keep their size.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Name of the
#'   \code{aes.plotopts} column checked first for each parameter. When that
#'   column does not exist, or its cell is blank, \code{$default.value} is
#'   used. With the default, an old \code{$overide.value} column is still
#'   read when there is no \code{$override.value} column.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. TRUE simplifies
#'   accented letters and removes other non-ASCII characters (e.g. degree or
#'   micro signs) in \code{data} and \code{suntimes}, before any header
#'   check. FALSE leaves them as they are.
#' @param strip.special.plotopts (optional, default = \code{FALSE}) Logical, default \code{FALSE}. Same
#'   clean-up for the settings tables \code{fig.list} and
#'   \code{aes.plotopts}. FALSE leaves them untouched (plot text keeps its
#'   symbols), but a cell that cannot be read in this R session stops the
#'   function with an error naming the table, the number of bad characters
#'   and the first rows per header. TRUE strips them instead.
#' @param ... (optional) Plot settings typed into the call, named as the
#'   \code{aes.plotopts} \code{$parameter} rows (or fig.list setting
#'   columns), e.g. \code{legend.position = "bottom"},
#'   \code{legend.scalebar = "right"}, \code{font.family = "Arial"},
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
#' @return Invisibly, a list with \code{$plots} and \code{$ggplots}, keyed by
#'   the row number among the kept \code{fig.list} rows (\code{"1"},
#'   \code{"2"}, ...). Both are empty lists when no plot is made. Each
#'   \code{$plots} entry holds:
#'   \describe{
#'     \item{\code{$job.label}, \code{$job}}{Plot title (\code{$plot.name},
#'       or \code{"row N"}) and the \code{fig.list} row.}
#'     \item{\code{$pd}}{Plotted tile rows: the \code{data} columns plus
#'       \code{$date.parsed} and \code{$tile.time}.}
#'     \item{\code{$sdb}}{Suntimes rows used, plus \code{$date.parsed},
#'       \code{$dusk.time}, \code{$dawn.time}, \code{$midnight.time}, with
#'       one extra row copied at each end (half a day outside the date
#'       window) so the lines reach the panel edges.}
#'     \item{\code{$bin.minutes}}{Tile height in minutes (see Details).}
#'     \item{\code{$tz}}{Time zone used.}
#'     \item{\code{$y.start}, \code{$y.end}, \code{$y.interval}}{Y-axis
#'       limits and the minutes between Y labels (see "Y axis" in Details).}
#'     \item{\code{$date.start}, \code{$date.end}}{X-axis date window.}
#'     \item{\code{$plot.set.val}}{The \code{$plot.set} value.}
#'   }
#'   \code{$ggplots} holds the ggplot objects (empty when ggplot2 is not
#'   installed).
#'
#'   Files written: one PNG per plot in \code{dir.save}, named
#'   \verb{<project.name>_<plot.name>_<YYYYMMDD>to<YYYYMMDD>_<YYYYMMDDHHMMSS>.png}
#'   (\code{$date.start} to \code{$date.end}, then a time stamp). A
#'   \code{Saved:} line with the full path is printed per file.
#'
#' @details
#' \strong{fig.list columns.} Required headers are matched ignoring case and
#' "." / "_" / space differences.
#' \describe{
#'   \item{\code{$plot.type}}{Only \code{"heatmap_aru.time"} (the function name without \code{batz.plot.}; the full name and the old value \code{"sm4.heatmap"} are also read, NOTE) rows are plotted;
#'     other values are skipped with a NOTE. Rows with a blank
#'     \code{$plot.type} are dropped. Exact duplicate rows are removed
#'     (NOTE).}
#'   \item{\code{$plot.name}}{Plot title and part of the file name. Blank
#'     gives \code{"row N"}.}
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
#'   \item{\code{$date.format}}{X-axis date label format (strftime style).
#'     A literal "/n" becomes a line break. Blank gives \code{"\%b-\%d"}
#'     (NOTE).}
#'   \item{\code{$xaxe.interval}}{
#'     Dates labelled on the X axis: a number = that many, evenly spaced;
#'     \code{"2 day"} or \code{"1 week"} = one every 2 days or every week. Not
#'     used when \code{$date.interval} holds dates.}
#'   \item{\code{$xaxe.title}, \code{$yaxe.title}}{Axis titles.}
#'   \item{\code{$time.start}, \code{$time.end}, \code{$time.interval}}{
#'     Optional Y-axis settings, see "Y axis". Like every setting, they can
#'     also be typed into the call (e.g. \code{time.start = "18:00"}) or
#'     given in \code{aes.plotopts}.}
#' }
#'
#' \strong{Y axis.}
#' \itemize{
#'   \item \code{time.start}: lowest time on the Y axis, \code{"HH:MM"}
#'     (e.g. \code{"18:00"}). Blank (default): 1 hour before the earliest
#'     Dusk (\code{$sunset}) of the plotted \code{suntimes}, rounded down to
#'     the full hour (e.g. Dusk 20:35 -> 19:35 -> \code{"19:00"}). Without
#'     \code{suntimes} (or no matching rows) a blank \code{time.start} comes
#'     from \code{$aru.schedule} (below).
#'   \item \code{time.end}: highest time on the Y axis, \code{"HH:MM"}
#'     (e.g. \code{"08:00"}, the next morning). The axis runs Noon to Noon,
#'     so a time before noon is the next morning; \code{"12:00"} is the
#'     next noon. A \code{time.end} not after \code{time.start} gives the
#'     full Noon-to-Noon axis (NOTE).
#'   \item \code{time.interval}: minutes between Y-axis labels, default
#'     \code{60} (\code{"30 min"} and \code{"2 hour"} are also read).
#'     Labels are on clock times that are multiples of it (60: every full
#'     hour; 30: every hour and half hour; 120: every second hour from
#'     midnight).
#'   \item A blank \code{time.end} (and a blank \code{time.start} when there
#'     is no Dusk) comes from the
#'     \code{$aru.schedule} of the plotted rows: the earliest
#'     \code{$time.on} and the latest \code{$time.off} of those schedules
#'     in the \code{aru.scheduals} tab of Batz_reference_db (several
#'     schedules, or a ";" list, are pooled). \code{time.start} is rounded
#'     down and \code{time.end} up to a multiple of \code{time.interval}
#'     (60: nearest hour; 30: nearest half hour; 120: nearest 2 hours).
#'     \itemize{
#'       \item Sunset and sunrise times use the earliest sunset and the
#'         latest sunrise (\code{$sunrise.monitoringnight}) of the plotted
#'         \code{suntimes}, plus the schedule's offset.
#'       \item \code{"deployment"} / \code{"recovery"},
#'         \code{"observed continuous"} and schedules that cross noon give
#'         the full Noon-to-Noon axis; \code{"observed HH:MM-HH:MM"} (from
#'         \code{batz.generate.pltfr_sm4}) uses those times.
#'       \item With no \code{$aru.schedule} column, a blank or unknown
#'         schedule, or a sun-based schedule without \code{suntimes}, the
#'         range of the plotted intervals is used (NOTE).
#'     }
#'   \item Tiles and lines outside the limits are cut off at the panel edge.
#' }
#'
#' \strong{Tiles.} Each \code{data} row is one tile, placed at its
#' \code{$date.monitoringnight} (X) and \code{$mins2.noon.mon} (Y, on the
#' Noon-to-Noon axis) and filled by \code{$mins.oper}. The data is
#' not re-binned. The tile height is the most common gap between
#' consecutive \code{$mins2.noon.mon} values within each night (rounded to
#' 0.1 minute), or 15 minutes when it cannot be worked out. A partial first
#' or last interval is drawn at full height but with its lower
#' \code{$mins.oper} color. Tiles that cross the panel edge are clipped to
#' it.
#'
#' \strong{Reference lines.} Dusk is \code{$sunset} and Dawn is
#' \code{$sunrise.monitoringnight}, both placed on the shared axis; Midnight
#' is a straight line at 00:00. The lines run across the suntimes dates and
#' are extended flat to the panel edges. The time zone is the first
#' \code{$time.zone} of the matched suntimes rows (UTC when there are
#' none). No matching suntimes rows only gives a NOTE (no lines).
#'
#' \strong{plotopts (aes.plotopts).} Each setting is read from the first row
#' whose \code{$parameter} matches the name (ignoring case and
#' spaces). The value is the \code{aes.style} column when that cell is not
#' blank, otherwise \code{$default.value}. Every setting is read from the
#' function call first, then a fig.list column of the same name (e.g. a
#' \code{$strip.text.size} column), then plotopts. These \code{$parameter} rows must exist (case and spaces ignored), or
#' the function stops listing the missing ones:
#' \code{yaxe.labelformat}, \code{yaxe.break.labels}, \code{dawn.linetype}, \code{dawn.color},
#' \code{dusk.linetype}, \code{dusk.color}, \code{midnight.linetype},
#' \code{midnight.color}, \code{panel.border.linewidth},
#' \code{reference.line.legend.title}, \code{fill.max}, \code{fill.colors},
#' \code{fill.legend.title}, \code{tile.color}, \code{tile.linewidth},
#' \code{plot.title.size}, \code{plot.title.hjust}, \code{axis.title.size},
#' \code{axis.text.size}, \code{legend.text.size},
#' \code{legend.title.size}, \code{legend.position},
#' \code{panel.spacing.x}, \code{ggsave.dpi}, \code{ggsave.units},
#' \code{ggsave.width.pad}, \code{ggsave.height.pad}, \code{plot.width},
#' \code{plot.height}.
#' \itemize{
#'   \item Y labels (every \code{time.interval}, see "Y axis") are times
#'     formatted with \code{yaxe.labelformat} (e.g. \code{"\%H:\%M"}).
#'     A non-blank ";"-separated \code{yaxe.break.labels} with one label per
#'     break is used instead; with a different count the formatted times are
#'     used (NOTE).
#'   \item Fill: a continuous gradient through the ";"-separated
#'     \code{fill.colors} (fewer than 2 colors gives a 7-color viridis
#'     ramp), from 0 to \code{fill.max} (an unusable value gives 15).
#'     Values above \code{fill.max} are out of range and drawn grey.
#'   \item \code{legend.position}: \code{"bottom"} (default), \code{"top"},
#'     \code{"left"} or \code{"right"}; any other value gives a NOTE and
#'     \code{"bottom"}. The colorbar direction follows
#'     \code{legend.scalebar.direction}.
#'   \item \code{legend.scalebar.direction}: \code{"horizontal"} (the
#'     colorbar runs left to right), \code{"vertical"} (bottom to top) or
#'     \code{"auto"} (default; blank or a missing row = auto): left to right
#'     when the legend is at the bottom or top, otherwise bottom to top.
#'   \item \code{legend.box}: how the Dawn / Dusk / Midnight legend and the
#'     colorbar are arranged: \code{"vertical"} (one column, left-aligned),
#'     \code{"horizontal"} (side by side) or \code{"auto"} (default; blank or
#'     a missing row = auto): one column when the legend is on the left or
#'     right, side by side at the bottom or top.
#'   \item \code{legend.scalebar}: where the colorbar sits next to its title
#'     (\code{fill.legend.title}): \code{"below"} (default) = the bar under
#'     the words; \code{"right"} = the bar to the right of the words. Any other
#'     value gives a NOTE and \code{"below"}. A missing row gives
#'     \code{"below"}.
#'   \item \code{font.family}: font of all text (titles, axis labels, legend,
#'     panel titles), default \code{"Arial"} (a missing or blank row gives
#'     Arial). A font that is not installed gives a NOTE and R's default sans
#'     font.
#'   \item Default text: every label 10 pt (\code{axis.text.size},
#'     \code{legend.text.size}, \code{strip.text.size}); every title 10 pt
#'     bold (\code{plot.title.size} / \code{plot.title.face},
#'     \code{axis.title.size} / \code{axis.title.face},
#'     \code{legend.title.size} / \code{legend.title.face}).
#'   \item The Midnight line width is half of \code{panel.border.linewidth},
#'     so it looks as thick as the panel border.
#'   \item The PNG size is \code{plot.width} + \code{ggsave.width.pad} by
#'     \code{plot.height} + \code{ggsave.height.pad}, in
#'     \code{ggsave.units}, at \code{ggsave.dpi}.
#' }
#'
#' \strong{Input checks.} Special characters are stripped or checked
#' (\code{strip.special}, \code{strip.special.plotopts}). Required headers
#' of all four inputs are matched and renamed to the expected spelling.
#' Missing headers, missing plotopts rows and duplicate column names are
#' reported together in one error. If ggplot2 is not installed, only the
#' prepared data is returned.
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
#' @seealso \code{\link{batz.plot.barfloat_detect.1st.last}},
#'   \code{\link{batz.generate_suntimes.arulist}},
#'   \code{\link{batz.generate_plotopts}}
#'
#' @examples
#' \dontrun{
#' result <- batz.plot.heatmap_aru.time(
#'   data = sm4.activity,
#'   fig.list = fig.list,
#'   suntimes = aru.suntimes,
#'   aes.plotopts = plotopts.sm4heatmap,
#'   project.name = "gome"
#' )
#' result$ggplots[[1]]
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
#' tab): \code{dusk.linewidth}, \code{dawn.linewidth}, \code{midnight.linewidth}.
#' Colours: a name or #hex, "NA" = none; linewidth in mm; shape 0-25 or a
#' name (circle, square, triangle ...); linetype solid, dashed, dotted,
#' dotdash, longdash or twodash.
#'
#' @export
batz.plot.heatmap_aru.time <- function(data,
                                       suntimes = batz.util_session.default("suntimes", NULL),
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
  sv <- util_saver(save.auto, "batz.plot.heatmap_aru.time", plot = TRUE)   # TRUE save / FALSE / "print" / "generate <n>"

  ## settings typed into the call: used before fig.list and plotopts
  plot.inputs <- plotutil_plot_inputs(plotutil_dots(...), "batz.plot.heatmap_aru.time")

  ## strip.special (2026-09-30, per Josh - see @details): remove non-ASCII
  ## special characters from every data-frame input before anything else
  ## (header standardization/checks included). special.strip() returns
  ## non-data-frames unchanged and only modifies these local copies.
  objname.fig.list <- paste(deparse(substitute(fig.list)), collapse = "")
  objname.aes.plotopts <- paste(deparse(substitute(aes.plotopts)), collapse = "")
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.plot.heatmap_aru.time")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  if (util_is.layered(fig.list)) fig.list <- util_df.layer(fig.list, "fig.list", "batz.plot.heatmap_aru.time", need = c("plot", "plot.type", "plot.set"))
  fig.list <- util_headers.std(fig.list)   # headings with "." or "_"
  if (util_is.layered(suntimes)) suntimes <- util_df.layer(suntimes, "suntimes", "batz.plot.heatmap_aru.time")
  suntimes <- util_headers.std(suntimes)   # headings with "." or "_"
  fig.list <- plotutil_figlist_na(fig.list)       # "NA" = heading not used by this plot type
  fig.list <- plotutil_figlist_plot(fig.list, "batz.plot.heatmap_aru.time")   # only rows with $plot = TRUE or 1
  fig.list <- plotutil_figlist_labelformat(fig.list, "batz.plot.heatmap_aru.time")   # old $facet.label (a name format)
  if (is.data.frame(fig.list) && nrow(fig.list) == 0) return(invisible(list(plots = list(), ggplots = list())))
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_aes_legacy(plotutil_dots(...), "batz.plot.heatmap_aru.time")   # old argument name aes.default / plotopts
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, "batz.plot.heatmap_aru.time")   # data frame, settings .csv path or pooled .xlsx path
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_default_plotopts("batz.plot.heatmap_aru.time")   # built-in settings
  data <- special.strip(data, strip.special)$df
  ## fig.list is a settings table, not data - stripped only when
  ## strip.special.plotopts = TRUE (2026-10-02, per Josh); otherwise checked
  ## for characters that can't be read, with a readable error.
  if (isTRUE(strip.special.plotopts)) {
    fig.list <- special.strip(fig.list, TRUE)$df
  } else {
    special.check.plotopts(fig.list, "fig.list", objname.fig.list, "batz.plot.heatmap_aru.time")
  }
  has.sun <- !is.null(suntimes)                  # no suntimes: no Dawn / Dusk lines
  if (has.sun) suntimes <- special.strip(suntimes, strip.special)$df
  ## aes.plotopts is a settings table, not data - stripped only when
  ## strip.special.plotopts = TRUE (2026-10-02, per Josh); otherwise checked
  ## for characters that can't be read, with a readable error.
  if (isTRUE(strip.special.plotopts)) {
    aes.plotopts <- special.strip(aes.plotopts, TRUE)$df
  } else {
    special.check.plotopts(aes.plotopts, "aes.plotopts", objname.aes.plotopts, "batz.plot.heatmap_aru.time")
  }

  ## $aru -> $aru.name compatibility shim - see @details. Runs BEFORE the
  ## required-header check, since canonicalize.headers() only reconciles
  ## casing/separator style, never a genuinely different column name.
  if ("aru" %in% names(data) && !("aru.name" %in% names(data))) {
    names(data)[names(data) == "aru"] <- "aru.name"
  }

  PLOT.TYPE <- "heatmap_aru.time"

  DATA.REQUIRED <- c("aru.name", "date.monitoringnight", "mins.oper", "mins2.noon.mon")
  ## Round twenty-six, 2026-09-25 (per Josh's package-wide suntimes header
  ## rename): $suns/$suns.unix/$sunr/$sunr.unix/$sunr.mon/$sunr.mon.unix are
  ## now $sunset/$sunset.unix/$sunrise/$sunrise.unix/
  ## $sunrise.monitoringnight/$sunrise.monitoringnight.unix - NOT
  ## backward-compatible - see @details.
  SUNTIMES.REQUIRED <- c("aru.name", "date", "date.monitoringnight", "sunregion", "time.zone",
                          "sunregion.type", "schedule1", "schedule2", "sunset",
                          "sunset.unix", "sunrise", "sunrise.unix", "sunrise.monitoringnight",
                          "sunrise.monitoringnight.unix")
  ## Deliberately a smaller subset of fig.list.csv's full column set - see
  ## @details for why no species/facet-related columns are read here.
  FIG.LIST.REQUIRED <- c("plot.type", "plot.name", "plot.set", "date.format",
                          "date.start", "date.end", "xaxe.interval",
                          "xaxe.title", "yaxe.title")
  FIG.LIST.OPTIONAL <- c("plot.group", "plot.pool", "date.interval", "facet.label", "time.start", "time.end", "time.interval", "plot.dimensions", "plot.zero")   # read directly when present
  AES.DEFAULT.REQUIRED <- c("category", "parameter", "default.value")

  AES.DEFAULT.REQUIRED.PARAMETERS <- c(
    "yaxe.labelformat", "yaxe.break.labels",
    "dawn.linetype", "dawn.color", "dusk.linetype", "dusk.color",
    "midnight.linetype", "midnight.color", "panel.border.linewidth",
    "reference.line.legend.title",
    "fill.max", "fill.colors", "fill.legend.title", "tile.color", "tile.linewidth",
    "plot.title.size", "plot.title.hjust", "axis.title.size", "axis.text.size",
    "legend.text.size", "legend.title.size", "legend.position", "panel.spacing.x",
    "ggsave.dpi", "ggsave.units", "ggsave.width.pad", "ggsave.height.pad",
    "plot.width", "plot.height"
  )

  data              <- canonicalize.headers(data, "aru.schedule")$df   # optional column, any case / separator
  data.canon        <- canonicalize.headers(data, DATA.REQUIRED)
  suntimes.canon    <- if (has.sun) canonicalize.headers(suntimes, SUNTIMES.REQUIRED) else list(df = NULL, missing = character(0))
  fig.list.canon    <- canonicalize.headers(fig.list, FIG.LIST.REQUIRED)
  aes.plotopts.canon <- canonicalize.headers(aes.plotopts, AES.DEFAULT.REQUIRED)

  missing.msg <- function(canon, label) {
    if (length(canon$missing) > 0) {
      return(sprintf("%s is missing these headers: %s", label, paste(canon$missing, collapse = ", ")))
    }
    NULL
  }
  check.parameters <- function(df, required, label) {
    if (!("parameter" %in% names(df))) return(NULL)
    missing <- required[!plotutil_param_key(required) %in% plotutil_param_key(df$parameter)]
    if (length(missing) > 0) {
      return(sprintf("%s is missing these required $parameter rows: %s - it may be an older copy missing settings added since it was last saved",
                      label, paste(missing, collapse = ", ")))
    }
    NULL
  }
  check.duplicates <- function(df, label) {
    nm <- names(df)
    dups <- unique(nm[duplicated(nm)])
    if (length(dups) > 0) {
      return(sprintf("%s has duplicate column name(s): %s - every column name must be unique",
                      label, paste(dups, collapse = ", ")))
    }
    NULL
  }

  problems <- c(
    missing.msg(data.canon, "data"),
    missing.msg(suntimes.canon, "suntimes"),
    missing.msg(fig.list.canon, "fig.list"),
    missing.msg(aes.plotopts.canon, "aes.plotopts"),
    check.parameters(aes.plotopts.canon$df, plotutil_required_left(AES.DEFAULT.REQUIRED.PARAMETERS, plot.inputs), "aes.plotopts"),
    check.duplicates(data, "data"),
    if (has.sun) check.duplicates(suntimes, "suntimes"),
    check.duplicates(fig.list, "fig.list"),
    check.duplicates(aes.plotopts, "aes.plotopts")
  )
  if (length(problems) > 0) {
    stop(paste(problems, collapse = "\n\n"))
  }

  data        <- data.canon$df
  suntimes    <- suntimes.canon$df
  fig.list    <- fig.list.canon$df
  aes.plotopts <- aes.plotopts.canon$df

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

  parse.flex.datetime <- function(x, tz) {
    out <- as.POSIXct(rep(NA_character_, length(x)), tz = tz)
    for (fmt in c("%m/%d/%Y %H:%M", "%Y-%m-%d %H:%M:%S", "%m/%d/%Y %H:%M:%S", "%Y-%m-%d %H:%M")) {
      still.na <- is.na(out) & nzchar(trimws(as.character(x)))
      if (!any(still.na)) break
      parsed <- as.POSIXct(x, format = fmt, tz = tz)
      out[still.na] <- parsed[still.na]
    }
    out
  }

  cur.job <- NULL                                  # fig.list row being plotted (set in the loops below)
  get.default <- function(param) {
    if (!is.null(v.in <- plotutil_input_get(plot.inputs, param))) return(v.in)   # function call first
    if (!is.null(cur.job) && param %in% names(cur.job)) {                         # then the fig.list row
      v <- cur.job[[param]]
      if (length(v) == 1 && !is.na(v) && nzchar(trimws(as.character(v))) && toupper(trimws(as.character(v))) != "NA") return(as.character(v))
    }
    row.idx <- which(plotutil_param_key(aes.plotopts$parameter) == plotutil_param_key(param))
    if (length(row.idx) == 0) return(NA_character_)
    val <- as.character(aes.plotopts$default.value[row.idx[1]])
    if (!is.na(aes.col <- plotutil_aes_style_col(aes.plotopts, aes.style))) {
      override <- aes.plotopts[[aes.col]][row.idx[1]]
      if (!is.na(override) && nzchar(trimws(as.character(override)))) {
        val <- as.character(override)
      }
    }
    val
  }
  plotutil_plot_inputs_check(plot.inputs, c(AES.DEFAULT.REQUIRED.PARAMETERS, aes.plotopts$parameter, names(fig.list), "plot.dimensions", "plot.dimentions", "font.family", "legend.scalebar", "legend.scalebar.direction", "legend.box"), "batz.plot.heatmap_aru.time")

  get.setting <- function(job, param) {
    if (!is.null(v.in <- plotutil_input_get(plot.inputs, param))) return(v.in)   # function call, then fig.list, then plotopts
    if (param %in% names(job)) {
      v <- job[[param]]
      if (!is.null(v) && !is.na(v) && nzchar(trimws(as.character(v)))) {
        return(as.character(v))
      }
    }
    get.default(param)
  }

  jobs <- fig.list[!is.na(fig.list$plot.type) & nzchar(trimws(fig.list$plot.type)), , drop = FALSE]
  if (nrow(jobs) == 0) {
    stop("fig.list has no plot rows (every row's $plot.type is blank) - nothing to plot.")
  }

  n.jobs.before.dedup <- nrow(jobs)
  jobs <- jobs[!duplicated(jobs), , drop = FALSE]
  n.fig.list.duplicates.removed <- n.jobs.before.dedup - nrow(jobs)
  if (n.fig.list.duplicates.removed > 0) {
    cat(sprintf("NOTE: removed %d exact duplicate row(s) from fig.list before plotting (%d distinct row(s) remain).\n",
                 n.fig.list.duplicates.removed, nrow(jobs)))
  }

  ## $plot.pool: checked (ERROR and row left out when it can't be drawn); "separate" = one row per name
  jobs <- plotutil_pool_rows(jobs, "heatmap_aru.time", function(job, job.label) {
    gc <- plotutil_group_col(job, data, c("aru.name"), job.label); if (is.na(gc)) return(character(0))
    n <- plotutil_set_names(job$plot.set, c(as.character(data[[gc]]), as.character(data$aru.name)), job.label)
    if (length(n)) n else unique(as.character(data[[gc]]))
  })

  plots <- list()
  y.ref.date <- as.Date("1970-01-02")

  for (j in seq_len(nrow(jobs))) {
    job <- jobs[j, ]
    cur.job <- job
    job.label <- if (nzchar(trimws(job$plot.name))) job$plot.name else sprintf("row %d", j)
    job.label <- plotutil_pool_title(job.label, job)
    job.key <- as.character(j)

    if (!plotutil_plot_type_ok(job$plot.type, "batz.plot.heatmap_aru.time")) {
      cat(sprintf("NOTE: fig.list row for '%s' has plot.type = '%s' - skipped.\n", job.label, job$plot.type))
      next
    }

    ## $plot.set: the names plotted, one panel each in that order; blank = all. Names matched ignoring case, spaces, "." and "_".
    ak <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))
    pd <- data
    group.col <- plotutil_group_col(job, pd, "aru.name", job.label)
    if (is.na(group.col)) next
    pd$.name <- as.character(pd[[group.col]])
    sets <- plotutil_set_names(job$plot.set, c(pd$.name, as.character(pd$aru.name)), job.label)
    plot.set.val <- paste(sets, collapse = "; ")
    if (length(sets)) {
      by.aru <- !ak(pd$.name) %in% ak(sets) & ak(pd$aru.name) %in% ak(sets)
      pd$.name[by.aru] <- as.character(pd$aru.name)[by.aru]
      pd <- pd[ak(pd$.name) %in% ak(sets), , drop = FALSE]
    }
    miss <- sets[!ak(sets) %in% ak(pd$.name)]
    if (length(miss)) cat(sprintf("NOTE: '%s' - $plot.set name(s) not found in data: %s.\n", job.label, paste(miss, collapse = ", ")))
    facet.keys <- if (length(sets)) unique(ak(sets)) else unique(ak(pd$.name))
    facet.keys <- facet.keys[facet.keys %in% ak(pd$.name)]
    facet.labs <- vapply(facet.keys, function(k) pd$.name[ak(pd$.name) == k][1], character(1))
    names(facet.labs) <- facet.keys
    facet.labs[] <- plotutil_facet_relabel(stats::setNames(unname(facet.labs), unname(facet.labs)),
                                           plotutil_job_text(job, "facet.label"), job.label, "batz.plot.heatmap_aru.time")
    pd$facet <- factor(facet.labs[ak(pd$.name)], levels = unname(facet.labs))

    pd$date.parsed <- parse.flex.date(pd$date.monitoringnight)
    dw <- plotutil_date_window(get.setting(job, "date.start"), get.setting(job, "date.end"), pd$date.parsed, job.label)
    date.start <- dw$start; date.end <- dw$end
    if (!is.null(dw$days)) pd <- pd[as.numeric(pd$date.parsed) %in% as.numeric(dw$days), , drop = FALSE]
    pd <- pd[!is.na(pd$date.parsed) & pd$date.parsed >= date.start & pd$date.parsed <= date.end, , drop = FALSE]

    if (nrow(pd) == 0) {
      cat(sprintf("NOTE: fig.list row for '%s' (plot.set = '%s', %s to %s) matched 0 rows of data - no plot generated.\n",
                   job.label, plot.set.val, date.start, date.end))
      next
    }

    if (!has.sun) {                               # Midnight line only
      tz <- "UTC"
      y.ref.noon <- as.POSIXct(paste(y.ref.date, "12:00:00"), tz = tz)
      sdb <- expand.grid(date.parsed = c(date.start - 0.5, date.end + 0.5), facet = unname(facet.labs), stringsAsFactors = FALSE)
      sdb$facet <- factor(sdb$facet, levels = unname(facet.labs))
      sdb$midnight.time <- y.ref.noon + rep(12 * 3600, nrow(sdb))
    } else {
    sdb <- suntimes
    sdb$date.parsed <- parse.flex.date(sdb$date)
    fk <- ifelse(ak(sdb$aru.name) %in% facet.keys, ak(sdb$aru.name), ak(pd$.name)[match(ak(sdb$aru.name), ak(pd$aru.name))])   # the panel of each ARU
    sdb <- sdb[!is.na(fk), , drop = FALSE]
    sdb$facet <- factor(facet.labs[fk[!is.na(fk)]], levels = unname(facet.labs))
    sdb <- sdb[!duplicated(data.frame(sdb$facet, sdb$date.parsed)), , drop = FALSE]
    sdb <- sdb[!is.na(sdb$date.parsed) & sdb$date.parsed >= date.start & sdb$date.parsed <= date.end, , drop = FALSE]

    if (nrow(sdb) == 0) {
      cat(sprintf("NOTE: fig.list row for '%s' matched 0 rows of suntimes for plot.set = '%s' between %s and %s - Dawn/Dusk/Midnight reference lines will be empty.\n",
                   job.label, plot.set.val, date.start, date.end))
    }

    tz <- if (nrow(sdb) > 0 && "time.zone" %in% names(sdb) && nzchar(trimws(sdb$time.zone[1]))) sdb$time.zone[1] else "UTC"
    y.ref.noon <- as.POSIXct(paste(y.ref.date, "12:00:00"), tz = tz)
    }

    pd$tile.time <- y.ref.noon + pd$mins2.noon.mon * 60

    # bin.minutes auto-detected from this plot's own data - see @details.
    # BUGFIX (2026-09-23, caught by an obviously-wrong first render: "bin
    # width 0.02 minute(s)"): the gap must be computed WITHIN one night at
    # a time, then pooled - computing it across every night's mins2.noon.mon
    # values sorted TOGETHER (the original approach) mixes unrelated nights'
    # time-of-night values, which differ from each other by mere seconds of
    # real-world timestamp jitter (e.g. one night's 15:00-mark row logged at
    # 12:15:26, another's at 12:15:31) - once sorted across ~20+ nights,
    # those near-duplicate jittered values dominate the gap list entirely,
    # so the "most common gap" was a few hundredths of a minute of jitter,
    # not the real ~15-minute interval width.
    diffs <- unlist(lapply(split(pd$mins2.noon.mon, pd$date.monitoringnight), function(x) {
      x <- sort(unique(x))
      d <- round(diff(x), 1)
      d[d > 0]
    }))
    bin.minutes <- if (length(diffs) > 0) {
      as.numeric(names(sort(table(diffs), decreasing = TRUE))[1])
    } else {
      NA_real_
    }
    if (is.na(bin.minutes) || bin.minutes <= 0) bin.minutes <- 15

    # Round twenty-six, 2026-09-25 (per Josh's package-wide suntimes header
    # rename): $suns/$sunr.mon are now $sunset/$sunrise.monitoringnight -
    # see @details, "suntimes's $suns/$sunr-family columns renamed".
    if (has.sun) {
    dusk.real <- parse.flex.datetime(sdb$sunset, tz)
    # Dawn ending THIS monitoring night is $sunrise.monitoringnight (sunrise
    # the FOLLOWING day), not $sunrise (sunrise ON $date, ending the
    # PREVIOUS night) - same reasoning as
    # batz.plot.barfloat_detect.1st.last()'s own BUGFIX for this.
    dawn.real <- parse.flex.datetime(sdb$sunrise.monitoringnight, tz)
    local.noon <- as.POSIXct(paste(format(sdb$date.parsed), rep("12:00:00", nrow(sdb))), tz = tz)
    sdb$dusk.time     <- y.ref.noon + as.numeric(difftime(dusk.real, local.noon, units = "secs"))
    sdb$dawn.time     <- y.ref.noon + as.numeric(difftime(dawn.real, local.noon, units = "secs"))
    sdb$midnight.time <- y.ref.noon + rep(12 * 3600, nrow(sdb))
    }

    # Extend the Dawn/Dusk/Midnight lines flat out to the true panel edges
    # (date.start - 0.5 / date.end + 0.5, the same half-day pad
    # scale_x_date()'s limits use below), per Josh (2026-09-24: "make the
    # midnight line and the dawn and dusk be drawn to the full the edges of
    # the plot"). Without this, each line only spans from the first to the
    # last real suntimes date present, which stops half a day short of each
    # edge once the x-axis padding is added - visible as a small gap at
    # both ends. Flat-extended (not extrapolated) from the nearest real
    # row's own value, so this only changes how far the line reaches, not
    # its slope/shape.
    if (has.sun && nrow(sdb) > 0) {                 # per panel (ARU)
      sdb <- do.call(rbind, lapply(split(sdb, sdb$facet, drop = TRUE), function(x) {
        x <- x[order(x$date.parsed), , drop = FALSE]
        left.pad  <- x[1, , drop = FALSE]
        right.pad <- x[nrow(x), , drop = FALSE]
        left.pad$date.parsed  <- date.start - 0.5
        right.pad$date.parsed <- date.end + 0.5
        rbind(left.pad, x, right.pad)
      }))
      rownames(sdb) <- NULL
    }

    ## Y axis: time.start / time.end (blank: from $aru.schedule, rounded to time.interval), time.interval
    yw <- sm4heat_y_window(job, get.setting, pd, if (has.sun) sdb else NULL, y.ref.noon, bin.minutes, job.label)
    y.start <- y.ref.noon + yw$start * 60
    y.end   <- y.ref.noon + yw$end * 60

    plots[[job.key]] <- list(
      job.label = job.label, job = job, pd = pd, sdb = sdb,
      bin.minutes = bin.minutes, tz = tz,
      y.start = y.start, y.end = y.end, y.interval = yw$interval, y.ref.noon = y.ref.noon,
      date.start = date.start, date.end = date.end,
      plot.set.val = plot.set.val, n.facet = length(facet.labs)
    )

    cat(sprintf("Prepared plot data for '%s': %d tile(s), bin width %g minute(s), %s.\n",
                 job.label, nrow(pd), bin.minutes,
                 if (has.sun) sprintf("%d suntimes row(s)", nrow(sdb)) else "no suntimes (no Dawn / Dusk lines)"))
  }

  if (length(plots) == 0) {
    cat("No plots were generated - see NOTE messages above.\n")
    return(invisible(list(plots = list(), ggplots = list())))
  }

  ggplots <- list()
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    for (job.key in names(plots)) {
      cur.job <- plots[[job.key]]$job
      p <- plots[[job.key]]
      job.label <- p$job.label

      ## breaks every time.interval minutes, on clock times that are multiples of it (e.g. 60: every full hour)
      iv <- p$y.interval * 60
      ys <- as.numeric(p$y.start); ye <- as.numeric(p$y.end)
      off <- as.numeric(p$y.ref.noon) - 43200                                          # midnight before the axis noon
      b1 <- off + ceiling((ys - off) / iv - 1e-9) * iv
      y.breaks <- as.POSIXct(seq(b1, ye + 1e-6, by = iv), origin = "1970-01-01", tz = p$tz)
      y.break.labels <- get.default("yaxe.break.labels")
      y.break.labels <- if (is.na(y.break.labels) || !nzchar(trimws(y.break.labels))) character(0) else
        trimws(strsplit(y.break.labels, ";", fixed = TRUE)[[1]])
      if (!length(y.break.labels)) {
        y.break.labels <- format(y.breaks, get.default("yaxe.labelformat"))
      } else if (length(y.break.labels) != length(y.breaks)) {
        cat(sprintf("NOTE: '%s' - $yaxe.break.labels has %d label(s) but time.start / time.end / time.interval give %d break(s) - falling back to $yaxe.labelformat-formatted times instead of the custom labels.\n",
                     job.label, length(y.break.labels), length(y.breaks)))
        y.break.labels <- format(y.breaks, get.default("yaxe.labelformat"))
      }

      fmt.raw <- get.setting(p$job, "date.format")
      if (is.null(fmt.raw) || length(fmt.raw) != 1 || is.na(fmt.raw) || !nzchar(trimws(fmt.raw))) {
        cat(sprintf("NOTE: '%s' - $date.format is blank - \"%%b-%%d\" used.\n", job.label))
        fmt.raw <- "%b-%d"
      }
      xaxe.date.labels.fmt <- gsub("/n", "\n", fmt.raw, fixed = TRUE)
      ## $date.interval with dates: those are the labels and $xaxe.interval is ignored
      date.int <- plotutil_date_interval(get.setting(p$job, "date.interval"), p$date.start, p$date.end, job.label)
      ## $xaxe.interval: a number = that many evenly spaced labels; "N day(s)" / "N week(s)" = a label every N days / weeks
      xi <- if (!is.null(date.int)) "" else tolower(trimws(as.character(get.setting(p$job, "xaxe.interval")))); if (!length(xi) || is.na(xi)) xi <- ""
      m <- regmatches(xi, regexec("^([0-9]+)\\s*(day|days|week|weeks)$", xi))[[1]]
      if (!is.null(date.int)) {
        xaxe.breaks <- date.int
      } else if (length(m)) {
        xaxe.breaks <- seq(p$date.start, p$date.end, by = paste(m[2], sub("s$", "", m[3])))
      } else {
        xaxe.n.labels <- suppressWarnings(as.numeric(xi))
        if (is.na(xaxe.n.labels) || xaxe.n.labels < 1) {
          cat(sprintf("NOTE: '%s' - $xaxe.interval = '%s' is not a number of labels or \"N day\" / \"N week\" - defaulting to 2 (just date.start/date.end).\n",
                       job.label, xi))
          xaxe.n.labels <- 2
        }
        xaxe.breaks <- seq(p$date.start, p$date.end, length.out = round(xaxe.n.labels))
      }

      panel.border.lw <- as.numeric(get.default("panel.border.linewidth"))
      # Same 2x geom-line-vs-panel-border rendering quirk documented in
      # batz.plot.barfloat_detect.1st.last()'s own @details ("BUGFIX...midnight
      # line looks thicker than the box line"") - halved here identically.
      midnight.render.lw <- plotutil_style(get.default, "midnight.linewidth", panel.border.lw / 2)

      fill.max <- suppressWarnings(as.numeric(get.default("fill.max")))
      if (is.na(fill.max) || fill.max <= 0) fill.max <- 15
      fill.colors <- strsplit(get.default("fill.colors"), ";", fixed = TRUE)[[1]]
      fill.colors <- trimws(fill.colors[nzchar(trimws(fill.colors))])
      if (length(fill.colors) < 2) {
        fill.colors <- c("#440154", "#443A83", "#31688E", "#21908C", "#35B779", "#8FD744", "#FDE725")
      }
      fill.breaks <- pretty(c(0, fill.max), n = 3)
      fill.breaks <- fill.breaks[fill.breaks >= 0 & fill.breaks <= fill.max]

      tile.color <- get.default("tile.color")
      tile.lw <- suppressWarnings(as.numeric(get.default("tile.linewidth")))
      if (is.na(tile.lw)) tile.lw <- 0

      # Colorbar orientation follows $legend.position, per Josh (2026-09-24):
      # "the Color band in the legend goes from bottom to top orientation
      # which matches if legend is on the side of the plot. For instances
      # when the legend is placed at the bottom of the plot I want it to
      # run left to right." A vertical (bottom-to-top) bar reads naturally
      # beside a side legend; a horizontal (left-to-right) bar reads
      # naturally in a legend row docked under the plot. barheight/barwidth
      # are swapped together so the "long" dimension always matches
      # whichever way the bar is actually drawn.
      legend.pos <- tolower(trimws(as.character(get.setting(p$job, "legend.position"))))
      if (length(legend.pos) != 1 || is.na(legend.pos) || !legend.pos %in% c("bottom", "top", "left", "right")) {
        cat(sprintf("NOTE: '%s' - legend.position '%s' is not bottom, top, left or right - \"bottom\" used.\n", job.label, paste(legend.pos, collapse = ";")))
        legend.pos <- "bottom"
      }
      scalebar <- tolower(trimws(as.character(get.setting(p$job, "legend.scalebar"))))
      if (length(scalebar) != 1 || is.na(scalebar) || !nzchar(scalebar)) scalebar <- "below"
      if (!scalebar %in% c("below", "right")) {
        cat(sprintf("NOTE: '%s' - legend.scalebar '%s' is not below or right - \"below\" used.\n", job.label, scalebar))
        scalebar <- "below"
      }
      colorbar.title.pos <- if (scalebar == "right") "left" else "top"   # right: words, then the bar; below: words over the bar
      font.family <- plotutil_heat_font(get.setting(p$job, "font.family"), job.label)
      ## legend.scalebar.direction: horizontal / vertical / auto (left to right at the top or bottom, else bottom to top)
      sb.dir <- tolower(trimws(as.character(get.default("legend.scalebar.direction"))))
      if (length(sb.dir) != 1 || is.na(sb.dir) || !nzchar(sb.dir) || sb.dir == "na") sb.dir <- "auto"
      if (!sb.dir %in% c("auto", "horizontal", "vertical")) {
        cat(sprintf("NOTE: '%s' - legend.scalebar.direction '%s' is not horizontal, vertical or auto - auto used.\n", job.label, sb.dir))
        sb.dir <- "auto"
      }
      colorbar.horizontal <- if (sb.dir == "auto") legend.pos %in% c("bottom", "top") else sb.dir == "horizontal"
      ## legend.box: vertical (the legends in one column) / horizontal (side by side) / auto (vertical at left or right)
      lg.box <- tolower(trimws(as.character(get.default("legend.box"))))
      if (length(lg.box) != 1 || is.na(lg.box) || !nzchar(lg.box) || lg.box == "na") lg.box <- "auto"
      if (!lg.box %in% c("auto", "horizontal", "vertical")) {
        cat(sprintf("NOTE: '%s' - legend.box '%s' is not vertical, horizontal or auto - auto used.\n", job.label, lg.box))
        lg.box <- "auto"
      }
      if (lg.box == "auto") lg.box <- if (legend.pos %in% c("left", "right")) "vertical" else "horizontal"
      colorbar.direction <- if (colorbar.horizontal) "horizontal" else "vertical"
      colorbar.barheight <- if (colorbar.horizontal) grid::unit(0.4, "cm") else grid::unit(3.2, "cm")
      colorbar.barwidth  <- if (colorbar.horizontal) grid::unit(3.2, "cm") else grid::unit(0.4, "cm")

      zero <- plotutil_plot_zero(get.setting(p$job, "plot.zero"))     # FALSE: intervals with 0 minutes are not drawn
      g <- ggplot2::ggplot(if (zero) p$pd else p$pd[p$pd$mins.oper != 0, , drop = FALSE], ggplot2::aes(x = date.parsed, y = tile.time)) +
        ggplot2::geom_tile(ggplot2::aes(fill = mins.oper), width = 1,
                             height = p$bin.minutes * 60,
                             color = tile.color, linewidth = tile.lw) +
        (if (has.sun) ggplot2::geom_line(data = p$sdb, ggplot2::aes(x = date.parsed, y = dusk.time, color = "Dusk"),
                             linetype = get.default("dusk.linetype"), linewidth = plotutil_style(get.default, "dusk.linewidth", 0.5), inherit.aes = FALSE)) +
        ggplot2::geom_line(data = p$sdb, ggplot2::aes(x = date.parsed, y = midnight.time, color = "Midnight"),
                             linetype = get.default("midnight.linetype"), linewidth = midnight.render.lw,
                             inherit.aes = FALSE) +
        (if (has.sun) ggplot2::geom_line(data = p$sdb, ggplot2::aes(x = date.parsed, y = dawn.time, color = "Dawn"),
                             linetype = get.default("dawn.linetype"), linewidth = plotutil_style(get.default, "dawn.linewidth", 0.5), inherit.aes = FALSE)) +
        ggplot2::scale_color_manual(name = plotutil_title(get.default("reference.line.legend.title")),
                                      breaks = if (has.sun) c("Dawn", "Dusk", "Midnight") else "Midnight",
                                      values = c("Dawn" = get.default("dawn.color"),
                                                 "Dusk" = get.default("dusk.color"),
                                                 "Midnight" = get.default("midnight.color"))) +
        ggplot2::scale_fill_gradientn(colors = fill.colors, name = plotutil_title(get.default("fill.legend.title")),
                                        limits = c(0, fill.max), breaks = fill.breaks,
                                        guide = ggplot2::guide_colorbar(direction = colorbar.direction,
                                          barheight = colorbar.barheight, barwidth = colorbar.barwidth,
                                          title.position = colorbar.title.pos, title.vjust = if (scalebar == "right") 0.5 else NULL)) +
        ggplot2::scale_y_datetime(breaks = y.breaks, labels = y.break.labels,
                                    expand = c(0, 0),
                                    name = paste0("\n", get.setting(p$job, "yaxe.title"))) +
        ggplot2::coord_cartesian(ylim = c(p$y.start, p$y.end), expand = FALSE) +   # tiles and lines clipped at the Y limits
        ggplot2::scale_x_date(limits = c(p$date.start - 0.5, p$date.end + 0.5),
                                breaks = xaxe.breaks, date_labels = xaxe.date.labels.fmt,
                                expand = c(0, 0), oob = scales::oob_squish,
                                name = paste0("\n", get.setting(p$job, "xaxe.title"))) +
        (if (p$n.facet > 1) ggplot2::facet_wrap(~ facet, ncol = min(2, p$n.facet), drop = FALSE)) +
        ggplot2::labs(title = job.label) +
        ggplot2::theme_bw() +
        ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
                        panel.grid.minor = ggplot2::element_blank(),
                        panel.border = ggplot2::element_rect(linewidth = panel.border.lw, colour = "grey20", fill = NA),
                        text = ggplot2::element_text(family = font.family),
                        legend.position = legend.pos,
                        legend.box = lg.box, legend.box.just = "left",
                        plot.title = ggplot2::element_text(hjust = as.numeric(get.default("plot.title.hjust")), face = plotutil_face(get.default("plot.title.face")),
                                                             size = as.numeric(get.default("plot.title.size"))),
                        axis.title = ggplot2::element_text(size = as.numeric(get.default("axis.title.size")), face = plotutil_face(get.default("axis.title.face"))),
                        axis.text = ggplot2::element_text(size = as.numeric(get.default("axis.text.size"))),
                        legend.text = ggplot2::element_text(size = as.numeric(get.default("legend.text.size"))),
                        legend.title = ggplot2::element_text(size = as.numeric(get.default("legend.title.size")), face = plotutil_face(get.default("legend.title.face"))),
                        strip.text = ggplot2::element_text(size = plotutil_num(get.default("strip.text.size"), 10)),
                        panel.spacing.x = grid::unit(as.numeric(get.default("panel.spacing.x")), "pt"))

      g <- g + plotutil_text_theme(get.default)   # text sizes / faces (call, fig.list, plotopts)
      g <- plotutil_check_overlap(g)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
      ggplots[[job.key]] <- g

      # File naming (round twenty-one), per Josh (2026-09-24): "the plots
      # come out too fast resulting in overwriting of plots" - see
      # @details, "File naming (round twenty-one)". <daterange> is this
      # job's own resolved $date.start/$date.end (Date objects, already
      # parsed above), formatted YYYYMMDDtoYYYYMMDD.
      daterange.token <- sprintf("%sto%s", format(p$date.start, "%Y%m%d"), format(p$date.end, "%Y%m%d"))
      fname <- sprintf("%s_%s_%s_%s.png", project.name, job.label, daterange.token, format(Sys.time(), "%Y%m%d%H%M%S"))
      fname <- file.path(dir.save, fname)

      dims <- plotutil_plot_dimensions(p$job, plot.inputs, job.label, "batz.plot.heatmap_aru.time", units = get.default("ggsave.units"))   # $plot.dimensions (returned in inches)
      sv$out(g, fname, function(.f) plotutil_ggsave(.f, plot = g,
                        width = if (!is.null(dims)) dims[1] else as.numeric(get.default("plot.width")) + as.numeric(get.default("ggsave.width.pad")),
                        height = if (!is.null(dims)) dims[2] else as.numeric(get.default("plot.height")) * ceiling(p$n.facet / 2) + as.numeric(get.default("ggsave.height.pad")),
                        units = if (!is.null(dims)) "in" else get.default("ggsave.units"),
                        dpi = as.numeric(get.default("ggsave.dpi"))))
    }
  } else {
    cat("ggplot2 is not installed - returning prepared data only, no plot object/PNG produced.\n")
  }

  invisible(list(plots = plots, ggplots = ggplots))
  })
}


#' Y-axis window of batz.plot.heatmap_aru.time (internal)
#'
#' time.start / time.end ("HH:MM") as given; a blank time.start is 1 hour
#' before the earliest Dusk rounded down to the full hour; otherwise a blank
#' one comes from the $aru.schedule of the plotted rows (earliest time.on, latest time.off of
#' their schedules in the aru.scheduals table, sunset / sunrise from the
#' plotted suntimes), rounded down (start) or up (end) to a clock time that
#' is a multiple of time.interval. time.interval: minutes ("60", "30",
#' "2 hour", "30 min"); blank 60. Returns minutes from the axis noon
#' ($start, $end, 0 to 1440) and $interval (minutes).
#' @keywords internal
#' @noRd
sm4heat_y_window <- function(job, get.setting, pd, sdb, y.ref.noon, bin.minutes, job.label) {
  FN <- "batz.plot.heatmap_aru.time"
  val <- function(nm) { v <- get.setting(job, nm); v <- if (is.null(v) || !length(v)) "" else trimws(as.character(v[1]))
    if (is.na(v) || toupper(v) == "NA") "" else v }
  ## time.interval, minutes
  iv.txt <- val("time.interval"); iv <- 60
  if (nzchar(iv.txt)) {
    m <- regmatches(tolower(iv.txt), regexec("^([0-9.]+)\\s*(min|mins|minute|minutes|hour|hours|hr|hrs|h)?$", tolower(iv.txt)))[[1]]
    if (length(m) && !is.na(suppressWarnings(as.numeric(m[2]))) && as.numeric(m[2]) > 0)
      iv <- as.numeric(m[2]) * if (nzchar(m[3]) && grepl("^h", m[3])) 60 else 1
    else cat(sprintf("NOTE: '%s' - time.interval '%s' is not a number of minutes (e.g. 60) - 60 used.\n", job.label, iv.txt))
  }
  ## "HH:MM" -> minutes from the axis noon
  clock <- function(x, nm) {
    m <- regmatches(x, regexec("^([0-9]{1,2}):([0-9]{2})(:[0-9]{2})?$", x))[[1]]
    if (!length(m) || as.numeric(m[2]) > 24 || as.numeric(m[3]) > 59) {
      cat(sprintf("NOTE: '%s' - %s '%s' is not a time (HH:MM) - taken from $aru.schedule instead.\n", job.label, nm, x))
      return(NA_real_)
    }
    ((as.numeric(m[2]) * 60 + as.numeric(m[3])) - 720) %% 1440
  }
  st <- if (nzchar(val("time.start"))) clock(val("time.start"), "time.start") else NA_real_
  ## blank time.start: 1 hour before the earliest Dusk, rounded down to the full hour
  if (is.na(st) && !is.null(sdb) && nrow(sdb) && "dusk.time" %in% names(sdb)) {
    dk <- as.numeric(difftime(sdb$dusk.time, y.ref.noon, units = "mins"))
    dk <- dk[!is.na(dk)]
    if (length(dk)) st <- max(0, floor((min(dk) - 60 + 720) / 60 + 1e-9) * 60 - 720)
  }
  en <- if (nzchar(val("time.end"))) clock(val("time.end"), "time.end") else NA_real_
  if (!is.na(en) && en == 0) en <- 1440                         # "12:00" as the end = the next noon
  ## blank: from $aru.schedule
  if (is.na(st) || is.na(en)) {
    w <- sm4heat_schedule_window(pd, sdb, y.ref.noon, bin.minutes, job.label)
    if (is.na(st)) st <- max(0, floor((w[1] + 720) / iv + 1e-9) * iv - 720)
    if (is.na(en)) en <- min(1440, ceiling((w[2] + 720) / iv - 1e-9) * iv - 720)
  }
  if (en <= st) {
    cat(sprintf("NOTE: '%s' - time.end is not after time.start on the noon-to-noon axis - the full Noon to Noon window is used.\n", job.label))
    st <- 0; en <- 1440
  }
  list(start = st, end = en, interval = iv)
}


#' Earliest start and latest end of the plotted rows' $aru.schedule (internal)
#'
#' Minutes from the axis noon, c(start, end). Schedules from the aru.scheduals
#' table of Batz_reference_db, or "observed HH:MM-HH:MM" / "observed
#' continuous" (batz.generate.pltfr_sm4). A sun-based time uses the
#' earliest (start) or latest (end) sunset / sunrise in the plotted suntimes;
#' without suntimes, an unknown schedule or no $aru.schedule column, the
#' plotted tiles' own range is used (NOTE).
#' @keywords internal
#' @noRd
sm4heat_schedule_window <- function(pd, sdb, y.ref.noon, bin.minutes, job.label) {
  tiles <- c(min(pd$mins2.noon.mon, na.rm = TRUE), max(pd$mins2.noon.mon, na.rm = TRUE) + bin.minutes)
  if (!"aru.schedule" %in% names(pd)) {
    cat(sprintf("NOTE: '%s' - time.start / time.end blank and data has no $aru.schedule - the range of the plotted intervals is used (re-run batz.generate.pltfr_sm4() to add it).\n", job.label))
    return(tiles)
  }
  nm <- trimws(unlist(strsplit(as.character(pd$aru.schedule), ";", fixed = TRUE)))
  nm <- unique(nm[!is.na(nm) & nzchar(nm)])
  if (!length(nm)) {
    cat(sprintf("NOTE: '%s' - time.start / time.end blank and $aru.schedule is blank - the range of the plotted intervals is used.\n", job.label))
    return(tiles)
  }
  sc <- tryCatch(plotframe.sm4.all.schedules(NULL, NULL, "batz.plot.heatmap_aru.time"), error = function(e) NULL)
  sun <- list()
  if (!is.null(sdb) && nrow(sdb) && all(c("dusk.time", "dawn.time") %in% names(sdb))) {
    sun$sunset  <- as.numeric(difftime(sdb$dusk.time, y.ref.noon, units = "mins"))
    sun$sunrise <- as.numeric(difftime(sdb$dawn.time, y.ref.noon, units = "mins"))
    sun <- lapply(sun, function(v) v[!is.na(v)])
  }
  at <- function(x, end) {                                        # minutes from noon, or NA (unknown)
    x <- gsub("\\s+", "", tolower(x))
    if (x %in% c("deployment", "recovery")) return(if (end) 1440 else 0)
    m <- regmatches(x, regexec("^(sunset|sunrise)([+-][0-9]+)?$", x))[[1]]
    if (length(m)) {
      v <- sun[[m[2]]]
      if (!length(v)) return(NA_real_)
      return((if (end) max(v) else min(v)) + if (nzchar(m[3])) as.numeric(m[3]) else 0)
    }
    m <- regmatches(x, regexec("^([0-9]{1,2}):([0-9]{2})$", x))[[1]]
    if (length(m)) { v <- ((as.numeric(m[2]) * 60 + as.numeric(m[3])) - 720) %% 1440; return(if (end && v == 0) 1440 else v) }
    NA_real_
  }
  ons <- numeric(0); offs <- numeric(0); unknown <- character(0); nosun <- FALSE
  for (n in nm) {
    if (grepl("^observed continuous$", n, ignore.case = TRUE)) { ons <- c(ons, 0); offs <- c(offs, 1440); next }
    m <- regmatches(n, regexec("^observed\\s+([0-9]{1,2}:[0-9]{2})-([0-9]{1,2}:[0-9]{2})$", n, ignore.case = TRUE))[[1]]
    rows <- if (length(m)) data.frame(time.on = m[2], time.off = m[3], stringsAsFactors = FALSE) else
      if (!is.null(sc)) sc[tolower(sc$aru.schedule) == tolower(n), , drop = FALSE] else NULL
    if (is.null(rows) || !nrow(rows)) { unknown <- c(unknown, n); next }
    for (r in seq_len(nrow(rows))) {
      if (grepl("set\\.up|take\\.down", tolower(paste(rows$time.on[r], rows$time.off[r])))) {   # switched on / off by hand: the plotted range
        ons <- c(ons, tiles[1]); offs <- c(offs, tiles[2]); next
      }
      a <- at(rows$time.on[r], FALSE); b <- at(rows$time.off[r], TRUE)
      if (is.na(a) || is.na(b)) { if (grepl("sun", tolower(paste(rows$time.on[r], rows$time.off[r])))) nosun <- TRUE else unknown <- c(unknown, n); next }
      if (b <= a) { a <- 0; b <- 1440 }                           # crosses noon: the whole window
      ons <- c(ons, a); offs <- c(offs, b)
    }
  }
  if (length(unknown)) cat(sprintf("NOTE: '%s' - aru.schedule %s not in the aru.scheduals table of Batz_reference_db - the range of the plotted intervals is used for it.\n",
                                   job.label, paste0("'", unique(unknown), "'", collapse = ", ")))
  if (nosun) cat(sprintf("NOTE: '%s' - a sunset / sunrise schedule needs suntimes for the plotted ARUs and dates - the range of the plotted intervals is used for it.\n", job.label))
  if (length(unknown) || nosun) { ons <- c(ons, tiles[1]); offs <- c(offs, tiles[2]) }
  c(max(0, min(ons)), min(1440, max(offs)))
}


#' Font family for batz.plot.heatmap_aru.time (internal)
#'
#' Blank or missing: "Arial". On Windows the font is
#' registered with windowsFonts() so the png device can use it. A font that
#' systemfonts cannot find gives a NOTE and "" (R's default sans font).
#' @keywords internal
#' @noRd
plotutil_heat_font <- function(v, job.label) {
  v <- if (is.null(v) || !length(v) || is.na(v[1])) "" else trimws(as.character(v[1]))
  if (!nzchar(v) || toupper(v) == "NA") v <- "Arial"
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    m <- tryCatch(systemfonts::match_font(v)$path, error = function(e) "")
    fam <- tryCatch(systemfonts::system_fonts()$family, error = function(e) character(0))
    if (length(fam) && !tolower(v) %in% tolower(fam)) {
      cat(sprintf("NOTE: '%s' - font.family '%s' is not installed on this computer - the closest match (%s) is used.\n",
                  job.label, v, if (nzchar(m)) basename(m) else "default sans"))
    }
  }
  if (.Platform$OS.type == "windows") {                     # the windows() screen / png devices
    wf <- grDevices::windowsFonts()
    if (is.null(wf[[v]])) { a <- list(grDevices::windowsFont(v)); names(a) <- v; do.call(grDevices::windowsFonts, a) }
  }
  v
}
