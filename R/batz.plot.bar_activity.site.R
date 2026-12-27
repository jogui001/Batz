#' Plot the nightly number of observations per species
#'
#' Draws the standard report plot of nightly observation counts. For each
#' species facet (plus an optional "All detections" facet and an optional
#' 40kHzMyo overlay) it shows one bar per night with that night's
#' \code{$observation.count}. Several groups (e.g. ARUs) can be pooled into
#' one bar or drawn side by side. One PNG is saved per \code{fig.list} row
#' whose \code{$plot.type} is \code{"bar_activity.site"} (or one per facet
#' when \code{$facet.plot = FALSE}).
#'
#' @param data (required) Data frame of per-species, per-night counts, normally the
#'   output of \code{\link{batz.generate.pltfr_bat.calls}}: \code{$species},
#'   \code{$date}, \code{$passes.total}, plus the grouping column named by
#'   the row's \code{$plot.group} (default \code{$aru.label}). Other data
#'   frames need \code{$spp.id}, \code{$date}, \code{$observation.count} and
#'   the \code{$plot.group} column (default \code{$group}); \code{batz.generate.pltfr_bat.calls()} output is read as it is: \code{$species} is used as \code{$spp.id}, \code{$aru.label} as \code{$group} and \code{$passes.total} as \code{$observation.count}
#'   when those are not there. Old headers \code{$observations.count} and \code{$obs} are still accepted (used as
#'   \code{$observation.count}, with a WARNING). Raw \code{$spp.id} values
#'   \code{40kMyo} or \code{40kHzMyo} (any case or punctuation) are treated
#'   as 40kHzMyo.
#'   \strong{Raw detections:} a \code{data} with no
#'   \code{$observation.count} (or old \code{$observations.count} / \code{$obs}) column is read as one row
#'   per detection (e.g. a vetting sheet, one row per call file). The
#'   species column is named by \code{spp.id} and the monitoring night by
#'   \code{groupby.date}; blank species become \code{"NOID"}. Rows are
#'   counted per night, species and group (\code{$group}, else
#'   \code{$aru.name}, else one group \code{"all"}), and an
#'   \code{"All Detections"} row per night and group holds the total (NOTE).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param aru.list (optional, default = \code{NULL}) Optional, default \code{NULL}. The ARU list: a data frame
#'   (or the path to a \code{.csv}, e.g. an \verb{*arulist.csv}) with
#'   \code{$aru.name} and \code{$aru.label}, and optionally
#'   \code{$date.start} / \code{$date.end} (headers matched ignoring case
#'   and "." / "_" / space; a blank \code{$aru.label} is the
#'   \code{$aru.name}). An ARU moved during the season has one row per
#'   location, each with its own dates and label. Used for fig.list rows
#'   with \code{$plot.set_label}; without it the data's own
#'   \code{$aru.label} column is used, and a row with
#'   \code{$plot.set_label} and neither is skipped (NOTE).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param suntimes (optional, default = \code{suntimes} if that object is in your R session, else \code{NULL}) Optional, default \code{NULL}. Data frame of sunrise and sunset times, e.g. the output of
#'   \code{\link{batz.generate_suntimes.arulist}}. Its headers are checked
#'   (\code{$aru.name}, \code{$date}, \code{$date.monitoringnight},
#'   \code{$sunregion}, \code{$time.zone}, \code{$sunregion.type},
#'   \code{$schedule1}, \code{$schedule2}, \code{$sunset},
#'   \code{$sunset.unix}, \code{$sunrise}, \code{$sunrise.unix},
#'   \code{$sunrise.monitoringnight}, \code{$sunrise.monitoringnight.unix};
#'   old \code{schedual1} / \code{schedual2} are still accepted), but the
#'   values are not used in the plot.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param fig.list (optional, default = \code{fig.list} if that object is in your R session, else \code{NULL}) Data frame, one row per plot. Default \code{NULL}: one
#'   plot of "All detections" for every night in \code{data}, all groups
#'   pooled into one bar per night (NOTE). See "fig.list columns" in
#'   Details. Column names must be unique. A header that
#'   \code{read.csv()} turned into \code{X40khzmyo} is read as
#'   \code{40khzmyo}.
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
#'   parameter, e.g. \verb{pltop.bar_activity.site.csv} from
#'   \code{\link{batz.generate_plotopts}}. Required columns:
#'   \code{$category}, \code{$parameter}, \code{$default.value}. The custom
#'   style column (named by \code{aes.style}) and \code{$notes} are optional.
#'   See "plotopts" in Details.
#'   Default \code{NULL}: the built-in settings are used (NOTE): the
#'   \code{pltop.bar_activity.site} tab of Batz_reference_db, carried by the
#'   package. A data frame given here is used instead.
#'   (The old argument name \code{aes.default} is still read, with a WARNING.)
#'   Optional rows \code{plot.title.face}, \code{axis.title.face} and
#'   \code{legend.title.face} (\code{"plain"}, \code{"bold"}, \code{"italic"},
#'   \code{"bold.italic"}) set the title fonts; a missing row gives bold.
#'   \code{plot.zero} (the fig.list column \code{$plot.zero}, the plotopts row or typed into the call), default
#'   \code{FALSE}: values of 0 (bars, tiles, cells) are not drawn; \code{TRUE}
#'   draws them. A 0 bar keeps its place (grouped / side-by-side bars do
#'   not move); it is only made invisible.
#'   Optional row \code{strip.text.size}: size of the facet panel titles
#'   (a missing row gives 10).
#'   \code{aes.plotopts} can also be the path to a settings .csv file, or to a
#'   pooled .xlsx workbook (e.g. from \code{\link{batz.generate_plotopts}} or
#'   Batz_reference_db): its tab \verb{pltop.bar_activity.site} is read.
#'   Text sizes and faces (rows \code{plot.title.size}, \code{plot.title.face},
#'   \code{axis.title.size}, \code{axis.title.face}, \code{axis.title.x.size},
#'   \code{axis.title.y.size}, \code{axis.text.size}, \code{axis.text.x.size},
#'   \code{axis.text.y.size}, \code{legend.title.size}, \code{legend.title.face},
#'   \code{legend.text.size}, \code{strip.text.size} (panel titles),
#'   \code{strip.text.face}): a blank row keeps the function's own value; the
#'   \code{.x} / \code{.y} rows override the general one for that axis.
#'   Every setting is read from the function call first, then a fig.list
#'   column of the same name, then plotopts (\code{aes.style} column, then
#'   \code{$default.value}).
#' @param sm.logs (optional, default = \code{NULL}) Detector logs, to tell a night an ARU ran
#'   without a bat from a night it did not run: the output of
#'   \code{\link{batz.merge_sm.logfiles}}, or a folder of
#'   \verb{*_Summary*.txt} files. See "Monitoring nights" in Details.
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{"new.project"}) Character, default \code{"new.project"}. Put at the
#'   start of every saved file name. A blank value leaves it out.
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
#'   saved into. \code{NULL}: no file is saved and nothing is printed; the
#'   plots are only returned (used by
#'   \code{\link{batz.plot.barline_meancalls.weather}}).
#'   A legend at the top or bottom that is wider than the saved image is
#'   wrapped over two or more lines, and the saved height grows by the
#'   extra legend height so the panels keep their size.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Name of the
#'   \code{aes.plotopts} column checked first for each parameter. When that
#'   column does not exist, or its cell is blank, \code{$default.value} is
#'   used. With the default, an old \code{$overide.value} column is still
#'   read when there is no \code{$override.value} column.
#' @param groupby.date (optional, default = \code{"date"}) Character, default \code{"date"}. Column of
#'   \code{data} holding the monitoring night (e.g. \code{"monnight"}).
#'   For raw detections, when it is not in \code{data},
#'   \code{$date.monitoringnight}, \code{$monnight},
#'   \code{$monitoringnight}, \code{$date-12} or \code{$date} is used
#'   (NOTE). Dates are read as m/d/Y, Y-m-d, m/d/y or YYYYMMDD.
#' @param spp.id (optional, default = \code{"spp.id"}) Character, default \code{"spp.id"}. Column of \code{data}
#'   holding the species (e.g. \code{"kpauto"} or \code{"manid"} for a
#'   vetting sheet). Headers are matched ignoring case and "." / "_".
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
#' @param trim.noid (optional, default = \code{FALSE}) Logical, default \code{FALSE}. Raw detections only:
#'   \code{TRUE} removes \code{"NoID"} rows (and blank species) before
#'   counting (NOTE with the number removed).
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
#' @return Invisibly, a list with \code{$plots} and \code{$ggplots}, keyed by
#'   the row number among the kept \code{fig.list} rows (\code{"1"},
#'   \code{"2"}, ...). Plots split by \code{$facet.plot = FALSE} are keyed
#'   \code{"1.1"}, \code{"1.2"}, and so on. Both are empty lists when no plot
#'   is made. Each \code{$plots} entry holds:
#'   \describe{
#'     \item{\code{$job.label}, \code{$job}}{Plot title (\code{$plot.name},
#'       or \code{"row N"}) and the \code{fig.list} row.}
#'     \item{\code{$pd}}{Plotted rows: the \code{data} columns plus
#'       \code{$spp.common}, \code{$date.parsed}, \code{$facet.panel.value}
#'       (factor of facet titles), \code{$bar.type} (\code{"All detections"}
#'       or \code{"40kHzMyo"}), \code{$group.val} and \code{$obs.plot} (bar
#'       height on the transformed axis). With \code{$plot.pool} \code{"sum"} or \code{"mean"}, only
#'       \code{$spp.common}, \code{$facet.panel.value}, \code{$bar.type},
#'       \code{$date.parsed}, \code{$observation.count},
#'       \code{$group.val} (\code{"sum"} or \code{"mean"}) and \code{$obs.plot}.}
#'     \item{\code{$panel.labels}, \code{$facpan}, \code{$spp.plot}}{Facet
#'       titles, facet list and the species list used to filter.}
#'     \item{\code{$date.start}, \code{$date.end}}{X-axis date window.}
#'     \item{\code{$khz.flag}}{TRUE when 40kHzMyo is on for this plot.}
#'     \item{\code{$break.pos}, \code{$break.labels},
#'       \code{$y.upper.plot}}{Y break positions (transformed), their labels
#'       and the transformed axis top.}
#'     \item{\code{$group.col}, \code{$plot.sets.vals}}{Grouping column and
#'       the selected \code{$plot.set} values.}
#'     \item{\code{$pool}, \code{$legend.flag}}{Resolved \code{$plot.pool}
#'       and \code{$legend}.}
#'     \item{\code{$nights}, \code{$log.breaks}}{Monitoring nights by date
#'       (\code{"mean"}), and the breaks found in \code{sm.logs}.}
#'     \item{\code{$facet.plot}, \code{$facet.raw}, \code{$facet.ids}}{Facet
#'       mode, facet names and their short IDs used in the file name.}
#'     \item{\code{$resolved.legend.position}}{Resolved plotopts
#'       \code{legend.position}.}
#'   }
#'   \code{$ggplots} holds the ggplot objects (empty when ggplot2 is not
#'   installed).
#'
#'   Files written: one PNG per plot in \code{dir.save}. Faceted:
#'   \verb{<project.name>_<plot.name>_F_<facet.first>to<facet.last>_<plot.set>_<YYYYMMDD>to<YYYYMMDD>_<TIMESTAMP>.png}.
#'   One per facet:
#'   \verb{<project.name>_<plot.name>_<facet>_<plot.set>_<YYYYMMDD>to<YYYYMMDD>_<TIMESTAMP>.png}.
#'   The \code{<plot.set>} part is the selected values joined with "+", with
#'   \code{-stacked}, \code{-sum} or \code{-mean} added for that
#'   \code{$plot.pool}. A blank \code{$plot.set} gives \code{all}.
#'   Facet IDs are four-letter codes (\code{code4}), \code{AllDet} and
#'   \code{40kMyo} (a 40kHzMyo drawn inside the "All detections" facet is not
#'   counted). Spaces become "-" and characters Windows does not allow are
#'   removed. Names over 100 characters are shortened step by step (drop the
#'   year from a same-year end date, then cut each word of the facet IDs,
#'   \code{<plot.set>} and \code{$plot.name} to 6 characters).
#'
#' @details
#' \strong{fig.list columns.} Required and optional headers are matched
#' ignoring case and "." / "_" / space differences.
#' \describe{
#'   \item{\code{$plot.type}}{Only \code{"bar_activity.site"} (the function name without \code{batz.plot.}; the full name and the old value \code{"call.observations"} are also read, NOTE) rows are
#'     plotted; other values are skipped with a NOTE. Rows with a blank
#'     \code{$plot.type} are dropped.}
#'   \item{\code{$plot.name}}{Plot title and second part of the file name (after \code{project.name}).
#'     Blank gives \code{"row N"}.}
#'   \item{\code{$facet.header}}{What the facets are. Only \code{"sppid"}
#'     (species facets) is supported; other values are skipped with a NOTE.}
#'   \item{\code{$facet.plot}}{TRUE (or anything but FALSE) = one faceted
#'     plot. FALSE = one plot per facet; facets with no data are skipped with
#'     a NOTE.}
#'   \item{\code{$facet.set}}{Facets and their order: a preset (\code{"NE"},
#'     also \code{"New England"}) or a list separated by ";" (or ",") of
#'     species in any format \code{\link{batz.batusa_recode.names}} reads,
#'     \code{"AllDet"} / \code{"All detections"}, \code{"40khzmyo"} and preset
#'     names, mixed freely (e.g. \code{"AllDet;epfu;labo;lano"} or
#'     \code{"AllDet;NE"}). Blank = \code{"NE"} (NOTE). Unrecognized entries
#'     are kept as written (NOTE). Duplicates are dropped. Every facet is
#'     shown, even with no data.}
#'   \item{\code{$myso}}{TRUE adds Indiana bat (MYSO). If little brown bat
#'     (MYLU) records are in the plotted data (plot set and date range), all
#'     MYLU and MYSO records are pooled as LUSO and LUSO replaces MYLU/MYSO in
#'     the facets (in the place of the first of them, or added last), with a
#'     NOTE. Otherwise Indiana bat is plotted and gets its own facet (added
#'     last if not listed in \code{$facet.set}).}
#'   \item{\code{$all.detections}}{TRUE adds an "All detections" facet first,
#'     if \code{$facet.set} does not already list it.}
#'   \item{\code{$40khzmyo}}{TRUE (or \code{"40khzmyo"} in
#'     \code{$facet.set}) plots 40kHzMyo bars. They are drawn on top of the
#'     bars in the "All detections" facet when it exists, otherwise in their
#'     own last facet. The 40kHzMyo legend key is shown whenever this is on.}
#'   \item{\code{$facet.label_format}}{Format of species facet titles:
#'     \code{"common_name"} (used when blank), \code{"scientific_name"},
#'     \code{"label_name"} (e.g. "Big brown (EPFU)"), \code{"label2_name"}
#'     (e.g. "Big brown bat (EPFU)"), \code{"label3_name"} (e.g. "Arizona
#'     bat (MYOC)"), \code{"code4"}, \code{"code6"},
#'     \code{"both"}, or \code{"common"},
#'     \code{"latin"}, \code{"scientific"}. Other values stop with an error
#'     naming the row. Non-species facets keep their own name. An older
#'     fig.list whose \code{$facet.label} holds these formats (and has no
#'     \code{$facet.label_format}) is read as \code{$facet.label_format}
#'     (WARNING).}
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
#'   \item{\code{$date.format}}{X-axis date label format (strftime style,
#'     e.g. \code{"\%b-\%d/n\%Y"}). A literal "/n" becomes a line break.
#'     Blank: the plotopts row \code{xaxe.labelformat}, else \code{"\%b-\%d"}.}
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
#'     \code{$xaxe.interval} is used. With date windows, only listed dates that are plotted days are
#'     labelled.}
#'   \item{\code{$xaxe.interval}}{
#'     Dates labelled on the X axis: a number = that many, evenly spaced;
#'     \code{"2 day"} or \code{"1 week"} = one every 2 days or every week. Not
#'     used when \code{$date.interval} holds dates.}
#'   \item{Optional: \code{$yaxe.trans}}{Y-axis transform: \code{"none"},
#'     \code{"log"} (log(x + 1)) or \code{"log10"} (log10(x + 1)). Other
#'     values give \code{"none"} (NOTE).}
#'   \item{Optional: \code{$loglabels}}{TRUE labels Y breaks with the
#'     transformed values (2 decimals) instead of counts.}
#'   \item{Optional: \code{$y.scale}}{How Y breaks are chosen:
#'     \code{"regular"}, \code{"rounded"} or \code{"custom"}. Other values
#'     give \code{"regular"} (NOTE).}
#'   \item{Optional: \code{$y.custom}}{Break values separated by ";", used
#'     when \code{$y.scale = "custom"}. No usable numbers gives
#'     \code{"regular"} (NOTE).}
#'   \item{Optional: \code{$ymax}}{Top count on the Y axis. Blank or not a
#'     positive number uses the largest count in the plot (NOTE).}
#'   \item{Optional: \code{$legend}}{TRUE colors side-by-side bars by their
#'     \code{$plot.set} value and shows a legend for them.}
#'   \item{Optional: \code{$plot.set_label}}{Bars by \code{$aru.name},
#'     coloured and labelled by \code{$aru.label}, with a legend (one colour
#'     per label; ARUs with the same label share it). Each night's label is
#'     the \code{aru.list} row of that \code{$aru.name} whose
#'     \code{$date.start} - \code{$date.end} holds the night (a row without
#'     dates: any night), else the data's own \code{$aru.label}, else the
#'     \code{$aru.name} (NOTE) - so an ARU moved during the season (one
#'     \code{$aru.name}, several locations) is coloured by location.
#'     \code{"TRUE"}: every label in the plot's data range, in the order of
#'     \code{aru.list}. A ";" list of labels (e.g. \code{"North; South"},
#'     case and double quotes ignored): only bars with those labels are
#'     plotted, in that legend order; a label of an ARU in the plot's data range (after
#'     \code{$plot.set} and the dates) that is not listed is not plotted, and
#'     "WARNING: <label> was not in the fig list but was in the data range so
#'     was not plotted, if wanted add to figlist" is printed. Blank (or
#'     \code{FALSE}): not used. With \code{$plot.pool} \code{"stacked"} the colours of the
#'     stack are the labels; with \code{"sum"} or \code{"mean"} (one colour) the
#'     labels only pick the ARUs. The bars are by the data's
#'     \code{$aru.name} column (else the \code{$plot.group} column), and
#'     \code{$plot.set} still picks the values first.}
#'   \item{Optional: \code{$plot.set_color}}{Colours for the
#'     \code{$plot.set_label} labels, separated by ";" (double quotes
#'     ignored, e.g. \code{"grey"; "blue"; "green"}): one per label in the
#'     order of \code{$plot.set_label} (with \code{"TRUE"}: the order of
#'     the labels in the plot, as in \code{aru.list}), or \code{label=colour} pairs (e.g.
#'     \code{"North=blue;South=#d95f02"}). Any R colour name or hex code.
#'     Labels without a colour, and values that are not colours (NOTE), take
#'     the next colour of plotopts \code{legend.groupval.colors}.}
#'   \item{Optional: \code{$plot.set_label.header}}{The heading of
#'     \code{aru.list} (else of \code{data}) that holds the
#'     \code{$plot.set_label} labels, e.g. \code{"aru.site"} to colour the
#'     bars by site. Blank = \code{"aru.label"}. A heading in neither: NOTE,
#'     \code{"aru.label"} is used.}
#'   \item{Optional: \code{$plot.set_border}}{Labels whose bars get a border,
#'     separated by ";" (double quotes and case ignored), e.g.
#'     \code{"Net A; Net D"}; the other bars have none. The border takes
#'     plotopts \code{bar.border.color} (black) and
#'     \code{bar.border.linewidth}, or a colour of its own as
#'     \code{label=colour} (e.g. \code{"Net A=black;Net D=red"}). Bars stay
#'     side by side by \code{$aru.name}, so with two ARUs on a night one can
#'     have a border and the other none while both take the colour of their
#'     site. A legend lists the labels with and without a border (title:
#'     plotopts \code{legend.border.title}). Labels not in the plot are left
#'     out (NOTE). Not used with \code{$plot.pool} \code{"sum"} or \code{"mean"} (NOTE). Blank (or
#'     \code{FALSE}): no borders.}
#'   \item{Optional: \code{$plot.set_border.header}}{The heading of
#'     \code{aru.list} (else of \code{data}) that holds the
#'     \code{$plot.set_border} labels. Blank = \code{"aru.label"}.}
#'   \item{Optional: \code{$xaxe.title}, \code{$yaxe.title}}{Axis titles.}
#'   \item{Optional: \code{$break.start}, \code{$break.end}}{Nights a
#'     detector failed (m/d/Y, Y-m-d or m/d/y; several windows as ";" lists,
#'     paired in order). The nights from \code{$break.start} to
#'     \code{$break.end} are shaded behind the bars in every panel with the
#'     plotopts colour \code{break.fill} (default \code{grey85}). Not shaded
#'     on a plot with date windows (NOTE). Blank: nothing shaded.}
#' }
#' Each optional column, when blank or missing, falls back to the plotopts
#' parameter of the same name. Cells holding \code{"NA"} or the template's
#' \code{"optional_<example>"} (from \code{\link{batz.generate_figlist}})
#' are blank. Old fig.list files still load: \code{$facet}
#' is used as \code{$facet.header}, \code{$Alldect} /
#' \code{$all.dectections} as \code{$all.detections}, and a missing
#' \code{$facet.plot} is added as TRUE, each with a WARNING. Old
#' \code{$facet.panel}, \code{$facpan} and \code{$plot.order} columns are
#' ignored (NOTE). Exact duplicate rows (every column the same) are removed
#' before plotting (NOTE).
#'
#' \strong{Monitoring nights} (\code{$plot.pool = "mean"}). One monitoring night
#' is one ARU on one night. The count comes from \code{data}'s own column when
#' it has one (\code{$aru.monitoringnights_count} of
#' \code{\link{batz.generate.pltfr_bat.calls}}, or
#' \code{$monitoring.night_count}); \code{sm.logs} adds the nights an ARU ran but
#' has no row in \code{data}. With neither, an ARU counts on the nights it has a
#' record (NOTE). For data by week, month or year give \code{sm.logs} to
#' \code{\link{batz.generate.pltfr_bat.calls}} instead.
#' With \code{sm.logs} and a blank \code{$break.start}, the nights on which none
#' of the plot's ARUs has a log record are shaded as breaks.
#'
#' \strong{plotopts (aes.plotopts).} Each setting is read from the first row
#' whose \code{$parameter} matches the name (ignoring case and spaces).
#' The value is the \code{aes.style} column when that cell is not blank,
#' otherwise \code{$default.value}. For the fig.list settings above, a
#' non-blank fig.list value wins over both. A setting (not one of the required
#' rows below) with no row in
#' \code{aes.plotopts} takes the built-in value (\code{pltop.bar_activity.site});
#' so does a blank layout or save setting that needs a value
#' (\code{facpan.numcol}, the text sizes, \code{plot.title.hjust},
#' \code{panel.spacing.x}, \code{panel.border.linewidth}, \code{bar.width},
#' \code{ggsave.dpi}, \code{ggsave.units}, \code{ggsave.width.pad},
#' \code{ggsave.height.pad}). These \code{$parameter} rows must
#' exist (case and spaces ignored), or the function stops listing the missing ones:
#' \code{facpan.numcol}, \code{plot.title.size}, \code{plot.title.hjust},
#' \code{axis.title.size}, \code{axis.text.size}, \code{legend.text.size},
#' \code{legend.title.size}, \code{panel.spacing.x},
#' \code{panel.border.linewidth}, \code{legend.position},
#' \code{xaxe.interval}, \code{xaxe.title}, \code{xaxe.date.buffer.days}
#' (padding in days on each side of the date window; 0.5 if not a number),
#' \code{yaxe.title}, \code{yaxe.trans}, \code{loglabels}, \code{y.scale},
#' \code{ymax}, \code{bar.width}, \code{bar.alldetections.fill},
#' \code{bar.40khzmyo.fill}, \code{bar.fill.legend.title}, \code{legend},
#' \code{legend.groupval.title}, \code{legend.groupval.colors} (";"-separated
#' colors for side-by-side bars; colors repeat when there are more values
#' than colors, and a built-in 8-color palette is used when blank),
#' \code{ggsave.dpi}, \code{ggsave.units}, \code{ggsave.width.pad},
#' \code{ggsave.height.pad}, \code{plot.width}, \code{plot.height}. An
#' \code{output.filename.pattern} row is ignored.
#'
#' \strong{Input checks.}
#' \itemize{
#'   \item Special characters are stripped or checked (\code{strip.special},
#'     \code{strip.special.plotopts}).
#'   \item Required headers of all four inputs are matched and renamed to the
#'     expected spelling. Missing headers, missing plotopts rows and
#'     duplicate column names are collected and reported in one error.
#'   \item Plot-frame rows from pools shorter than one day are combined to
#'     one row per species/group/date, summing \code{$observation.count}
#'     (NOTE).
#' }
#'
#' \strong{Preparing each plot.}
#' \itemize{
#'   \item \code{data} is given \code{$spp.common} (common names) and
#'     filtered to the \code{$plot.set} values, the facet species (plus
#'     Indiana bat or LUSO for \code{$myso}, plus 40kHzMyo) and the date
#'     window. A row with no data left is skipped (NOTE).
#'   \item With \code{$plot.pool} \code{"sum"} or \code{"mean"}, counts are summed by species, facet, bar
#'     type and date.
#'   \item Y axis: for \code{"regular"} and \code{"rounded"}, 5 breaks are
#'     placed evenly along the (transformed) axis from 0 to \code{$ymax} and
#'     turned back into counts (\code{"rounded"} rounds them to whole
#'     numbers; labels are rounded to 1 decimal with thousands commas). For
#'     \code{"custom"}, the \code{$y.custom} values are used. The axis top is
#'     never below the largest bar or break.
#' }
#'
#' \strong{Drawing.}
#' \itemize{
#'   \item Bars are side by side with \code{$plot.pool} \code{"dodge"} and more
#'     than one name. All bars are equally wide: a night is split into one place
#'     per name out at the same time (the \code{$date.start} - \code{$date.end} of
#'     \code{aru.list}, else the name's first to last night) plus
#'     \code{bar.spacer} of a bar. Names never out at the same time share a
#'     place, so ARUs moved from site to site keep full-width bars
#'     (\code{bar.width}, also used for one bar per night). A \code{"stacked"}
#'     plot is always on a regular Y axis (NOTE when \code{$yaxe.trans} is a
#'     log).
#'   \item The "All detections" bars are drawn first and the 40kHzMyo bars on
#'     top, so the overlay is never hidden. With side-by-side bars each
#'     40kHzMyo bar sits on its own site's (\code{$group.val}) bar.
#'   \item Colors: with side-by-side bars and \code{$legend} TRUE, each group
#'     value gets its own color from \code{legend.groupval.colors} (legend
#'     title \code{legend.groupval.title}) and 40kHzMyo keeps
#'     \code{bar.40khzmyo.fill}. Where the 40kHzMyo key goes is set by the
#'     plotopts row (or fig.list column) \code{legend.40khzmyo}:
#'     \code{"before"} (default, also when blank or missing) = first, then
#'     the detectors (group values), on one row; \code{"after"} = after the
#'     detectors on one row; \code{"below"} = on its own row under the
#'     detectors. When the detectors do not fit across the saved width they
#'     wrap over more rows. Otherwise bars use
#'     \code{bar.alldetections.fill} and \code{bar.40khzmyo.fill} (legend
#'     title \code{bar.fill.legend.title}, showing only the 40kHzMyo key).
#'   \item The X axis runs from \code{$date.start} to \code{$date.end} plus
#'     \code{xaxe.date.buffer.days} on each side (with date windows: only the
#'     days in the windows, one slot each). Facets are laid out in
#'     \code{facpan.numcol} columns.
#'   \item The PNG size is \code{plot.width} + \code{ggsave.width.pad} by
#'     \code{plot.height} + \code{ggsave.height.pad}, in \code{ggsave.units},
#'     at \code{ggsave.dpi}. A \code{Saved:} line is printed per file.
#'   \item If ggplot2 is not installed, only the prepared data is returned.
#' }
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
#'     values of 0 (bars, tiles, cells) are not drawn (bars keep their
#'     place); TRUE draws them. Can
#'     also be set in plotopts or typed into the call (plot.zero = TRUE).}
#'   \item{\code{$plot.zero_all.detections}}{Optional: plot.zero for the All detections bars only
#'     (FALSE = 0 not drawn). Wins over $plot.zero at the same level (call,
#'     fig.list, plotopts); blank uses $plot.zero.}
#'   \item{\code{$plot.zero_40khzmyo}}{Optional: plot.zero for the 40kHzMyo bars only
#'     (FALSE = 0 not drawn). Wins over $plot.zero at the same level (call,
#'     fig.list, plotopts); blank uses $plot.zero.}
#' }
#'
#' @seealso \code{\link{batz.generate.pltfr_bat.calls}},
#'   \code{\link{batz.generate_plotopts}},
#'   \code{\link{batz.plot.barfloat_detect.1st.last}}
#'
#' @examples
#' \dontrun{
#' result <- batz.plot.bar_activity.site(
#'   data = plfr.bats,
#'   fig.list = fig.list,
#'   suntimes = aru.suntimes,
#'   aes.plotopts = plotopts.callobs,
#'   dir.save = "C:/path/to/output/folder"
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
#' centre, 1 = right / top). Elements: \code{plot.title}, \code{axis.title.x}, \code{axis.title.y}, \code{axis.text.x}, \code{axis.text.y}, \code{legend.title}, \code{legend.text}, \code{strip.text} (\code{strip.text} = facet panel titles).
#' \code{axis.title.size}, \code{axis.title.face} and \code{axis.text.size}
#' set both axes; an element's own row wins. \code{font.family}: one font
#' for all text (sans, serif, mono or an installed font). Blank keeps the
#' plot's own value.
#'
#' Lines, points, bars and tiles (blank = the value shown in the plotopts
#' tab): \code{bar.outline.color}, \code{bar.outline.linewidth} (every bar),
#' \code{bar.border.color}, \code{bar.border.linewidth} (\code{$plot.set_border} bars).
#' Colours: a name or #hex, "NA" = none; linewidth in mm; shape 0-25 or a
#' name (circle, square, triangle ...); linetype solid, dashed, dotted,
#' dotdash, longdash or twodash.
#'
#' @export
batz.plot.bar_activity.site <- function(data,
                                        aru.list = NULL,
                                        suntimes = batz.util_session.default("suntimes", NULL),
                                        fig.list = batz.util_session.default("fig.list", NULL),
                                        aes.plotopts = batz.util_session.default("pltop", NULL),
                                        sm.logs = NULL,
                                        project.name = batz.util_session.default("project.name", "new.project"),
                                        save.auto = TRUE,
                                        dir.save = getwd(),
                                        aes.style = "override.value",
                                        groupby.date = "date",
                                        spp.id = "spp.id",
                                        strip.special = TRUE,
                                        strip.special.plotopts = FALSE,
                                        trim.noid = FALSE,
                                        ...,
                                        beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  sv <- util_saver(save.auto, "batz.plot.bar_activity.site", plot = TRUE)   # TRUE save / FALSE / "print" / "generate <n>"

  ## settings typed into the call: used before fig.list and plotopts
  plot.inputs <- plotutil_plot_inputs(plotutil_dots(...), "batz.plot.bar_activity.site")
  FN <- "batz.plot.bar_activity.site"

  ## ---- raw detections (one row per call file, e.g. a vetting sheet) -------
  ## (2026-11-13: batz.plotactivity_daily.count() merged into this function)
  if (!is.data.frame(data)) stop(FN, ": `data` must be a data frame.", call. = FALSE)
  data <- util_headers.std(data)   # headings with "." or "_"
  groupby.date <- util_headers.name(groupby.date)
  spp.id <- util_headers.name(spp.id)
  data <- util_pltfr.calls_in(data, FN)                         # batz.generate.pltfr_bat.calls() frame: $species / $aru.label / $passes.total
  data <- plotutil_observations_raw(data, spp.id, groupby.date, trim.noid, FN)

  ## ---- no fig.list: one plot of every night, "All detections" ------------
  if (is.null(fig.list)) {
    dd <- plotutil_parse_date(data$date)
    fig.list <- data.frame(plot = TRUE, plot.type = "bar_activity.site", plot.name = "observations",
                           facet.header = "sppid", facet.plot = TRUE, facet.set = "AllDet", myso = FALSE,
                           all.detections = TRUE, `40khzmyo` = FALSE, facet.label_format = "common_name",
                           plot.set = "", plot.pool = "sum", date.format = "",
                           date.start = format(min(dd, na.rm = TRUE)), date.end = format(max(dd, na.rm = TRUE)),
                           xaxe.interval = "", check.names = FALSE, stringsAsFactors = FALSE)
    cat(sprintf("NOTE: %s - no fig.list given: one plot of \"All detections\" for every night (%s to %s), all groups pooled.\n",
                FN, fig.list$date.start, fig.list$date.end))
  }

  ## strip.special (2026-09-30, per Josh - see @details): remove non-ASCII
  ## special characters from every data-frame input before anything else
  ## (header standardization/checks included). special.strip() returns
  ## non-data-frames unchanged and only modifies these local copies.
  objname.fig.list <- paste(deparse(substitute(fig.list)), collapse = "")
  objname.aes.plotopts <- paste(deparse(substitute(aes.plotopts)), collapse = "")
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.plot.bar_activity.site")
  if (!missing(data)) data <- util_headers.std(data)   # headings with "." or "_"
  if (util_is.layered(aru.list)) aru.list <- util_df.layer(aru.list, "aru.list", "batz.plot.bar_activity.site")
  aru.list <- util_headers.std(aru.list)   # headings with "." or "_"
  if (util_is.layered(fig.list)) fig.list <- util_df.layer(fig.list, "fig.list", "batz.plot.bar_activity.site", need = c("plot", "plot.type", "plot.set"))
  fig.list <- util_headers.std(fig.list)   # headings with "." or "_"
  if (util_is.layered(suntimes)) suntimes <- util_df.layer(suntimes, "suntimes", "batz.plot.bar_activity.site")
  suntimes <- util_headers.std(suntimes)   # headings with "." or "_"
  fig.list <- plotutil_figlist_na(fig.list)       # "NA" = heading not used by this plot type
  fig.list <- plotutil_figlist_plot(fig.list, "batz.plot.bar_activity.site")   # only rows with $plot = TRUE or 1
  if (is.data.frame(fig.list) && nrow(fig.list) == 0) return(invisible(list(plots = list(), ggplots = list())))
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_aes_legacy(plotutil_dots(...), "batz.plot.bar_activity.site")   # old argument name aes.default / plotopts
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, "batz.plot.bar_activity.site")   # data frame, settings .csv path or pooled .xlsx path
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_default_plotopts("batz.plot.bar_activity.site")   # built-in settings
  data <- special.strip(data, strip.special)$df
  log.nights <- util_sm.log_nights(sm.logs, FN)                  # nights each ARU ran (NULL without sm.logs)
  aru.raw <- aru.list                                            # all columns: $plot.set_label.header / $plot.set_border.header
  aru.list <- plotutil_aru_labels(aru.list, strip.special, "batz.plot.bar_activity.site")   # NULL, or $aru.name / $aru.label
  ## fig.list is a settings table, not data - stripped only when
  ## strip.special.plotopts = TRUE (2026-10-02, per Josh); otherwise checked
  ## for characters that can't be read, with a readable error.
  if (isTRUE(strip.special.plotopts)) {
    fig.list <- special.strip(fig.list, TRUE)$df
  } else {
    special.check.plotopts(fig.list, "fig.list", objname.fig.list, "batz.plot.bar_activity.site")
  }
  if (!is.null(suntimes)) suntimes <- special.strip(suntimes, strip.special)$df
  ## aes.plotopts is a settings table, not data - stripped only when
  ## strip.special.plotopts = TRUE (2026-10-02, per Josh); otherwise checked
  ## for characters that can't be read, with a readable error.
  if (isTRUE(strip.special.plotopts)) {
    aes.plotopts <- special.strip(aes.plotopts, TRUE)$df
  } else {
    special.check.plotopts(aes.plotopts, "aes.plotopts", objname.aes.plotopts, "batz.plot.bar_activity.site")
  }

  # See @details above for why this value was chosen and how to change it.
  PLOT.TYPE <- "bar_activity.site"

  ## $aru.groupby is NOT in this list anymore - which column of `data` to
  ## filter/group by is now named per fig.list row via $plot.group (see
  ## Details/Follow-up 2026-08-28) rather than being a fixed, hardcoded
  ## column data must always have. Follow-up, 2026-09-23 (per Josh):
  ## $plot.group is no longer REQUIRED here at all - it's now resolved
  ## per-row below, defaulting to "group" when blank/absent - see Details.
  ## $plot.sets was also renamed to $plot.set this same round, standardizing
  ## on the singular spelling batz.plot.barfloat_detect.1st.last() already used.
  ##
  ## Header standardization (per Josh, 2026-09-14 project preference):
  ## standardize.headers() itself is still NOT applied directly to any of
  ## the five *.REQUIRED*/DATA.REQUIRED constants below, or renamed onto
  ## `data`/`fig.list`/`suntimes`/`aes.plotopts` wholesale - these names
  ## remain this function's own interface contract with those upstream
  ## functions'/files' already-established output schemas, not raw loaded
  ## headers. See @details "Header standardization" above. As of the
  ## 2026-09-21 follow-up below, though, canonicalize.headers() IS used
  ## (further down, where the header check happens) so that a column
  ## arriving in a different casing/separator style than these constants
  ## still matches correctly - see @details "Follow-up, 2026-09-21" above.
  DATA.REQUIRED <- c("spp.id", "date", "observation.count")
  # Renamed 2026-09-25 (round twenty-six, per Josh's package-wide suntimes
  # header rename - see @details, "Follow-up, 2026-09-25...round
  # twenty-six"): matches batz.generate_suntimes.arulist()'s own renamed
  # output columns. $date.mon -> $date.monitoringnight is a separate,
  # pre-existing bug fixed in this same audit pass (round twenty-five,
  # never caught up here at the time) - see the same @details entry.
  SUNTIMES.REQUIRED <- c("aru.name", "date", "date.monitoringnight", "sunregion", "time.zone",
                          "sunregion.type", "schedule1", "schedule2", "sunset",
                          "sunset.unix", "sunrise", "sunrise.unix", "sunrise.monitoringnight",
                          "sunrise.monitoringnight.unix")
  # "plot.group" removed from this required list 2026-09-23 (per Josh, see
  # @details "Follow-up, 2026-09-23") - it's now optional, resolved per-row
  # below. "plot.sets" renamed to "plot.set" the same round. $Alldect ->
  # $all.dectections renamed 2026-09-27 (per Josh's reference-workbook
  # "Change.to" column) - see @details, "Column identifiers renamed,
  # 2026-09-27".
  ## 2026-10-09, per Josh: $facet -> $facet.header, new $facet.plot,
  ## $facet.panel dropped (old files still load - see plotutil_figlist_legacy())
  FIG.LIST.REQUIRED <- c("plot.type", "plot.name", "facet.header", "facet.plot", "facet.set", "myso",
                          "all.detections", "40khzmyo", "facet.label_format",
                          "plot.set", "date.format",
                          "date.start", "date.end", "xaxe.interval")
  # Follow-up, 2026-09-23, per Josh (bug report: an explicit $yaxe.trans =
  # "log10" set in fig.list was silently ignored, rendering as if it were
  # "none") - every OPTIONAL per-row job setting get.setting()/the $plot.group
  # resolver read via an exact `%in% names(job)` check, same as
  # FIG.LIST.REQUIRED's own columns, and needs the same canonicalize.headers()
  # tolerance - see "Follow-up, 2026-09-23 (fig.list optional-column
  # whitespace/casing bug)" in Details.
  ## $plot.order/$facpan removed 2026-10-09 - $facet.set now sets the
  ## facets and their order
  FIG.LIST.OPTIONAL <- c("plot.pool", "date.interval", "facet.label", "plot.group", "yaxe.trans", "loglabels", "y.scale",
                          "y.custom", "ymax", "legend", "plot.dimensions", "plot.zero",
                          "plot.zero_all.detections", "plot.zero_40khzmyo", "break.start", "break.end",
                          "plot.set_label", "plot.set_color", "plot.set_label.header",
                          "plot.set_border", "plot.set_border.header")
  AES.DEFAULT.REQUIRED <- c("category", "parameter", "default.value")

  ## "output.filename.pattern" deliberately removed from this required list
  ## per Josh's nineteenth follow-up (2026-09-16) - the saved file name is
  ## now built as described in @details, "File naming (round twenty-one)";
  ## $output.filename.pattern is no longer read at all. An
  ## $output.filename.pattern row left in an existing aes.plotopts sheet is
  ## harmless (simply ignored).
  AES.DEFAULT.REQUIRED.PARAMETERS <- c(
    "facpan.numcol", "plot.title.size", "plot.title.hjust", "axis.title.size",
    "axis.text.size", "legend.text.size", "legend.title.size", "panel.spacing.x",
    "panel.border.linewidth", "legend.position",
    "xaxe.interval", "xaxe.title", "xaxe.date.buffer.days", "yaxe.title",
    "yaxe.trans", "loglabels", "y.scale", "ymax", "bar.width",
    "bar.alldetections.fill", "bar.40khzmyo.fill", "bar.fill.legend.title",
    "legend", "legend.groupval.title", "legend.groupval.colors",
    "ggsave.dpi", "ggsave.units", "ggsave.width.pad", "ggsave.height.pad",
    "plot.width", "plot.height"
  )

  # canonicalize.headers()/standardize.headers() - see
  # claude/batz.util_standardize.headers.R and @details "Follow-up,
  # 2026-09-21" above: standardizes both a data frame's own headers and a
  # required-header list purely to MATCH columns, then renames every
  # matched column, IN A LOCAL COPY ONLY, to the required list's own
  # spelling - never mutates the caller's own data/suntimes/fig.list/
  # aes.plotopts object, and never changes anything this function returns.
  missing.msg <- function(canon, label) {
    if (length(canon$missing) > 0) {
      return(sprintf("%s is missing these headers: %s", label, paste(canon$missing, collapse = ", ")))
    }
    NULL
  }

  check.parameters <- function(df, required, label) {
    if (!("parameter" %in% names(df))) return(NULL)  # already reported by missing.msg above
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

  ## old count headers ($obs, $observations.count) -> $observation.count
  ## (WARNING), in this function's own local copy - util_count.header()
  data <- util_pltfr.calls_in(data, "batz.plot.bar_activity.site")
  ## fig.list format 2026-10-09: old headers ($facet, $Alldect, no
  ## $facet.plot) still accepted - see plotutil_figlist_legacy()
  fig.list <- plotutil_figlist_legacy(fig.list, "batz.plot.bar_activity.site")
  data.canon        <- canonicalize.headers(data, DATA.REQUIRED)
  suntimes.canon    <- if (is.null(suntimes)) list(df = NULL, missing = character(0)) else canonicalize.headers(suntimes, SUNTIMES.REQUIRED)
  fig.list.canon    <- canonicalize.headers(fig.list, FIG.LIST.REQUIRED)
  # Follow-up, 2026-09-23: a second canonicalize pass over fig.list.canon$df,
  # for the OPTIONAL per-row settings columns (see FIG.LIST.OPTIONAL above).
  # Deliberately separate from the required-header pass immediately above -
  # canonicalize.headers()'s own $missing would otherwise report an absent
  # OPTIONAL column as if it were a missing REQUIRED one (a hard stop), when
  # an absent/blank optional column is supposed to just fall through to
  # aes.plotopts via get.setting()/the $plot.group resolver. Only $df is kept
  # from this second pass; fig.list.canon$missing (used below to decide
  # whether to stop) still reflects FIG.LIST.REQUIRED only, unaffected.
  fig.list.canon$df <- canonicalize.headers(fig.list.canon$df, FIG.LIST.OPTIONAL)$df
  aes.plotopts.canon <- canonicalize.headers(aes.plotopts, AES.DEFAULT.REQUIRED)

  problems <- c(
    missing.msg(data.canon, "data"),
    missing.msg(suntimes.canon, "suntimes"),
    missing.msg(fig.list.canon, "fig.list"),
    missing.msg(aes.plotopts.canon, "aes.plotopts"),
    check.parameters(aes.plotopts.canon$df, plotutil_required_left(AES.DEFAULT.REQUIRED.PARAMETERS, plot.inputs), "aes.plotopts"),
    check.duplicates(data, "data"),
    if (!is.null(suntimes)) check.duplicates(suntimes, "suntimes"),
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

  ## 2026-10-02, per Josh: data from batz.generate.pltfr_bat.calls() with a
  ## pool.interval under one day has several rows per species/group/date -
  ## combined here to one row per date (see plotutil_collapse_pools()).
  data <- plotutil_collapse_pools(data, "batz.plot.bar_activity.site")

  unquote <- function(x) {
    x <- trimws(as.character(x))
    gsub('^"(.*)"$', "\\1", x)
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
  ## $date.start / $date.end: one date each (a window), or lists of the same
  ## length ("2026-06-26; 2026-06-28" / "2026-06-26; 2026-06-28"): each pair is
  ## a window and only the days in the windows are plotted (gaps left out)
  resolve.dates <- function(job, job.label)
    plotutil_date_window(get.setting(job, "date.start"), get.setting(job, "date.end"), plotutil_parse_date(data$date), job.label)

  ## Settings resolution (round nineteen, per Josh's 2026-09-16 follow-up):
  ## $aes.style names a FIXED column to check first (default "override.value"
  ## - a blank column the user fills in directly on their own copy of the
  ## CSV), falling back to $default.value when that column doesn't exist or
  ## is blank for this row. Replaces the old project.name-matches-a-
  ## column-name mechanism entirely - project.name no longer participates in
  ## settings resolution, only in the saved file name (see the main loop
  ## below).
  cur.job <- NULL                                  # fig.list row being plotted (set in the loops below)
  MUST.HAVE.VALUE <- c("facpan.numcol", "plot.title.size", "plot.title.hjust", "axis.title.size", "axis.text.size",   # never blank
                       "legend.text.size", "legend.title.size", "panel.spacing.x", "panel.border.linewidth", "bar.width",
                       "ggsave.dpi", "ggsave.units", "ggsave.width.pad", "ggsave.height.pad")
  po.builtin.site <- tryCatch(batz.db("plotopts.batz.plot.bar_activity.site"), error = function(e) NULL)   # last fallback of get.default()
  get.default <- function(param) {
    if (!is.null(v.in <- plotutil_input_get(plot.inputs, param))) return(v.in)   # function call first
    if (!is.null(cur.job) && param %in% names(cur.job)) {                         # then the fig.list row
      v <- cur.job[[param]]
      if (length(v) == 1 && !is.na(v) && nzchar(trimws(as.character(v))) && toupper(trimws(as.character(v))) != "NA") return(as.character(v))
    }
    row.idx <- which(plotutil_param_key(aes.plotopts$parameter) == plotutil_param_key(param))
    val <- if (length(row.idx)) as.character(aes.plotopts$default.value[row.idx[1]]) else NA_character_
    if (length(row.idx) && !is.na(aes.col <- plotutil_aes_style_col(aes.plotopts, aes.style))) {
      override <- aes.plotopts[[aes.col]][row.idx[1]]
      if (!is.na(override) && nzchar(trimws(as.character(override)))) {
        val <- as.character(override)
      }
    }
    ## no row in aes.plotopts (e.g. an older pltop), or a blank value for a setting that must have one: the built-in value
    if (!length(row.idx) || ((is.na(val) || !nzchar(trimws(val)) || toupper(trimws(val)) == "NA") &&
                             plotutil_param_key(param) %in% plotutil_param_key(MUST.HAVE.VALUE))) {
      b <- plotutil_po_value(po.builtin.site, aes.style, param)
      if (!is.null(b) && !is.na(b) && nzchar(trimws(b))) val <- b
    }
    val
  }
  plotutil_plot_inputs_check(plot.inputs, c(AES.DEFAULT.REQUIRED.PARAMETERS, aes.plotopts$parameter, names(fig.list), "plot.dimensions", "plot.dimentions"), "batz.plot.bar_activity.site")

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

  ## facet presets (e.g. "NE") now live in plotutil_facet_presets
  ## (batz.util_plot.helpers.R) - 2026-10-09

  # See @details above ("A real data/reference-table mismatch...") for why
  # this exists: Josh's real data uses "40kMyo", batz.batusa_recode.names()'s
  # own reference table uses "40KHzMyo" - the two don't match after that
  # function's own normalization, so this function checks the RAW $spp.id
  # itself, independent of recode().
  norm.simple <- function(x) gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))
  KHZ.ALIASES <- c("40khzmyo", "40kmyo")

  jobs <- fig.list[!is.na(fig.list$plot.type) & nzchar(trimws(fig.list$plot.type)), , drop = FALSE]
  if (nrow(jobs) == 0) {
    stop("fig.list has no plot rows (every row's $plot.type is blank) - nothing to plot.")
  }

  # Exact full-row fig.list duplicates are collapsed to their first
  # occurrence before any plotting happens - same fix as
  # batz.plot.barfloat_detect.1st.last() (see that function's own @details for
  # the real bug that led to it); included here from the start.
  n.jobs.before.dedup <- nrow(jobs)
  jobs <- jobs[!duplicated(jobs), , drop = FALSE]
  n.fig.list.duplicates.removed <- n.jobs.before.dedup - nrow(jobs)
  if (n.fig.list.duplicates.removed > 0) {
    cat(sprintf("NOTE: removed %d exact duplicate row(s) from fig.list before plotting (%d distinct row(s) remain).\n",
                 n.fig.list.duplicates.removed, nrow(jobs)))
  }

  ## $plot.pool: checked (ERROR and row left out when it can't be drawn); "separate" = one row per name
  jobs <- plotutil_pool_rows(jobs, PLOT.TYPE, function(job, job.label) {
    gc <- plotutil_group_col(job, data, c("group", "aru.label", "aru.name"), job.label); if (is.na(gc)) return(character(0))
    n <- plotutil_set_names(job$plot.set, c(as.character(data[[gc]]), if ("aru.name" %in% names(data)) as.character(data$aru.name)), job.label)
    if (length(n)) n else sort(unique(as.character(data[[gc]])))
  })

  plots <- list()

  for (j in seq_len(nrow(jobs))) {
    job <- jobs[j, ]
    cur.job <- job
    job.label <- if (nzchar(trimws(job$plot.name))) job$plot.name else sprintf("row %d", j)
    job.label <- plotutil_pool_title(job.label, job)
    job.key <- as.character(j)

    if (!plotutil_plot_type_ok(job$plot.type, "batz.plot.bar_activity.site")) {
      cat(sprintf("NOTE: fig.list row for '%s' has plot.type = '%s' - skipped (this function only handles plot.type = '%s').\n",
                   job.label, job$plot.type, PLOT.TYPE))
      next
    }

    facet.kind <- tolower(trimws(job$facet.header))
    if (!identical(facet.kind, "sppid")) {
      cat(sprintf("NOTE: fig.list row for '%s' has facet.header = '%s' - skipped ($facet.header = \"sppid\" is the only value implemented so far).\n",
                   job.label, job$facet.header))
      next
    }
    facet.plot.flag <- !identical(toupper(trimws(as.character(job$facet.plot))), "FALSE")

    ## 2026-10-09, per Josh: $facet.set = a preset (e.g. "NE") or an
    ## ordered list ("AllDet;epfu;labo"); the order written is the facet
    ## order. $all.detections = TRUE adds "All detections" as the FIRST
    ## facet if $facet.set doesn't list it; a 40kHzMyo facet of its own
    ## goes last if not listed.
    facpan <- plotutil_resolve_facet_set(job$facet.set, job.label, "batz.plot.bar_activity.site")
    alldect.flag <- isTRUE(as.logical(job$all.detections)) || "All detections" %in% facpan
    khz.flag <- isTRUE(as.logical(job[["40khzmyo"]])) || "40khzmyo" %in% facpan
    if (alldect.flag && !("All detections" %in% facpan)) facpan <- c("All detections", facpan)
    if (alldect.flag) facpan <- setdiff(facpan, "40khzmyo")   # drawn inside the All detections facet
    if (khz.flag && !alldect.flag && !("40khzmyo" %in% facpan)) facpan <- c(facpan, "40khzmyo")

    spp.plot <- facpan
    myso.flag <- isTRUE(as.logical(job$myso))
    if (myso.flag) spp.plot <- c(spp.plot, "Indiana bat")
    if (khz.flag) spp.plot <- c(spp.plot, "40khzmyo")
    spp.plot <- unique(trimws(spp.plot))
    facpan <- unique(trimws(facpan))

    ## 40kHzMyo stays "40khzmyo" (the NABAT frequency class table would turn it into "Unidentifiable Myotis Species")
    spp.plot <- plotutil_recode_keep40k(spp.plot)
    facpan <- plotutil_recode_keep40k(facpan)

    pd <- data
    pd$spp.common <- plotutil_recode_keep40k(pd$spp.id)

    ## $plot.group: the column holding the $plot.set names; blank = $group ($aru.label of batz.generate.pltfr_bat.calls())
    group.col <- plotutil_group_col(job, pd, c("group", "aru.label", "aru.name"), job.label)
    if (is.na(group.col)) next

    known <- unique(unlist(lapply(intersect(c(group.col, "aru.name"), names(pd)), function(k) as.character(pd[[k]]))))
    plot.sets.vals <- plotutil_set_names(job$plot.set, known, job.label)
    pd$.name <- as.character(pd[[group.col]])                      # the $plot.set name of every row
    if (length(plot.sets.vals) > 0) {
      g.val <- tolower(trimws(as.character(pd[[group.col]])))
      keep <- g.val %in% tolower(plot.sets.vals)
      ## a $plot.set value that is not in $plot.group but is an $aru.name (batz.generate.pltfr_bat.calls
      ## output groups by $aru.label): the rows recorded by that ARU alone
      ## (also when the value is a $group too, e.g. an unmatched record that kept its $aru.name as label)
      by.aru <- tolower(plot.sets.vals)
      if (length(by.aru) && "aru.name" %in% names(pd)) {
        a.val <- tolower(trimws(as.character(pd$aru.name)))
        hit <- a.val %in% by.aru & !keep
        if (any(hit)) {
          cat(sprintf("NOTE: fig.list row for '%s' - $plot.set %s %s an $aru.name - the rows recorded by that ARU alone are used ($%s: %s).\n",
                      job.label, paste(sprintf("'%s'", plot.sets.vals[tolower(plot.sets.vals) %in% a.val[hit]]), collapse = ", "),
                      if (sum(tolower(plot.sets.vals) %in% a.val[hit]) > 1) "are" else "is", group.col,
                      paste(unique(as.character(pd[[group.col]][hit])), collapse = ", ")))
          pd$.name[hit] <- plot.sets.vals[match(a.val[hit], by.aru)]
          keep <- keep | hit
        }
      }
      plotutil_set_missing(plot.sets.vals, pd$.name[keep], job.label)
      pd <- pd[keep, , drop = FALSE]
    }
    rd <- resolve.dates(job, job.label)
    pd.all <- pd; pd.all$date.parsed <- parse.flex.date(pd.all$date)   # every species: the nights behind "mean", the ARUs behind sm.logs breaks
    if (myso.flag) {
      dd <- parse.flex.date(pd$date)
      in.range <- !is.na(dd) & dd >= rd$start & dd <= rd$end & (is.null(rd$days) | dd %in% rd$days)
      lu <- plotutil_myso_luso(pd$spp.common, spp.plot, facpan, in.range, "batz.plot.bar_activity.site", job.label)
      pd$spp.common <- lu$spp.common
      spp.plot <- lu$spp.plot
      facpan <- lu$facpan
    }
    pd <- pd[tolower(trimws(pd$spp.common)) %in% tolower(spp.plot), , drop = FALSE]

    date.start <- rd$start; date.end <- rd$end; date.days <- rd$days
    pd$date.parsed <- parse.flex.date(pd$date)
    pd <- pd[!is.na(pd$date.parsed) & pd$date.parsed >= date.start & pd$date.parsed <= date.end, , drop = FALSE]
    if (!is.null(date.days)) pd <- pd[pd$date.parsed %in% date.days, , drop = FALSE]

    if (nrow(pd) == 0) {
      cat(sprintf("NOTE: fig.list row for '%s' (plot.group = '%s', plot.set = '%s', %s to %s) matched 0 rows of data - no plot generated. Check that $%s/$date in data actually overlap this row's $plot.set/$date.start/$date.end.\n",
                   job.label, group.col, paste(plot.sets.vals, collapse = ", "), date.start, date.end, group.col))
      next
    }

    ## $plot.set_label (2026-11-30, per Josh): bars by $aru.name, coloured and
    ## labelled by the ARU's $aru.label (from aru.list), with a legend
    ## $plot.set_border: the border label of every bar, read before the colour labels replace $aru.label
    bh <- plotutil_label_header(pd, job, "plot.set_border.header", aru.raw, aru.list, strip.special, job.label, FN)
    pd$border.label <- plotutil_label_of(pd[[if ("aru.name" %in% names(pd)) "aru.name" else group.col]], pd$date.parsed, bh$data.label, bh$aru.list)
    lh <- plotutil_label_header(pd, job, "plot.set_label.header", aru.raw, aru.list, strip.special, job.label, FN)
    if (lh$header != "aru.label") pd$aru.label <- lh$data.label
    lab <- plotutil_label_set(pd, job, lh$aru.list, group.col, job.label, FN,
                              get.default("legend.groupval.colors"))
    if (isTRUE(lab$skip)) next
    pd.lab0 <- pd
    if (isTRUE(lab$on)) {
      pd <- lab$pd; group.col <- lab$group.col
      if (nrow(pd) == 0) {
        cat(sprintf("NOTE: fig.list row for '%s' - no data left for the $plot.set_label values - no plot generated.\n", job.label))
        next
      }
    }

    khz.own.panel <- khz.flag && !alldect.flag
    pd$facet.panel.value <- ifelse(tolower(pd$spp.common) == "40khzmyo" & !khz.own.panel, "All detections", pd$spp.common)
    pd$bar.type <- ifelse(tolower(pd$spp.common) == "40khzmyo", "40kHzMyo", "All detections")
    pd$group.val <- if (isTRUE(lab$on)) as.character(pd[[group.col]]) else pd$.name

    ## $plot.pool: "dodge" / "stacked" keep every name's own rows; "sum" / "mean" add them into one bar per date and
    ## panel ("mean": divided by the monitoring nights behind that date)
    pool.mode <- job$.pool
    pool.flag <- pool.mode %in% c("sum", "mean")
    border <- plotutil_border_set(job, pd$border.label, job.label, plotutil_style(get.default, "bar.border.color", "black"))
    if (pool.flag && !is.null(border)) {
      cat(sprintf("NOTE: '%s' - $plot.set_border is not used with $plot.pool = \"%s\".\n", job.label, pool.mode)); border <- NULL
    }
    nights <- NULL
    if (pool.mode == "mean") {
      na.rows <- pd.all
      if (isTRUE(lab$on)) {                                        # only the ARUs of the labels plotted
        kk <- function(d) paste(tolower(trimws(if ("aru.name" %in% names(d)) d$aru.name else d$.name)), d$date.parsed)
        off <- setdiff(kk(pd.lab0), kk(pd)); na.rows <- na.rows[!kk(na.rows) %in% off, , drop = FALSE]
      }
      nights <- plotutil_monitor_nights(na.rows, ".name", log.nights, job.label)
    }
    if (pool.flag) {
      if (isTRUE(lab$on)) cat(sprintf("NOTE: '%s' - $plot.pool = \"%s\" draws one colour: $plot.set_label only picks the ARUs.\n", job.label, pool.mode))
      lab$on <- FALSE
      pd <- stats::aggregate(observation.count ~ spp.common + facet.panel.value + bar.type + date.parsed, data = pd, FUN = sum)
      pd$observation.count <- plotutil_pool_sum(pd$observation.count, pd$date.parsed, nights)
      pd$group.val <- pool.mode
    } else {                                                       # one row per name, date and panel
      kc <- intersect(c("spp.common", "facet.panel.value", "bar.type", "date.parsed", "group.val", "aru.label", "border.label"), names(pd))
      kv <- do.call(paste, c(lapply(pd[kc], as.character), sep = "\r"))
      if (anyDuplicated(kv)) {
        tot <- tapply(as.numeric(pd$observation.count), kv, sum, na.rm = TRUE)
        pd <- pd[!duplicated(kv), , drop = FALSE]; pd$observation.count <- as.numeric(tot[unique(kv)])
      }
    }
    group.levels <- plotutil_set_order(pd$group.val, plot.sets.vals)

    # --- $legend (2026-08-29 follow-up, round 2 - see Details): whether to
    # color each dodged bar by which $plot.set value it is. Optional
    # per-row, falls back to aes.plotopts's own "legend" parameter (default
    # TRUE) - same get.setting()/get.default() pattern as $yaxe.trans/
    # $y.scale/etc.
    legend.flag <- isTRUE(as.logical(get.setting(job, "legend")))

    # $facet = "sppid": $facet.label sets the species name format of the
    # panel titles (2026-10-02, per Josh) - "common_name" (default when
    # blank), "scientific_name", "code4", "code6", "both", or the older
    # "common"/"latin"/"scientific". See plotutil_facet_labels() in
    # batz.util_plot.helpers.R.
    panel.levels.raw <- facpan
    panel.labels <- plotutil_facet_labels(panel.levels.raw, get.setting(job, "facet.label_format"),
                                      job.label, "batz.plot.bar_activity.site", alt = plotutil_job_text(job, "facet.label"))
    ## facet order = $facet.set order (2026-10-09; replaces $plot.order)
    ordered.levels <- panel.levels.raw
    pd$facet.panel.value <- factor(pd$facet.panel.value, levels = ordered.levels, labels = panel.labels[ordered.levels])

    # --- Y-axis resolution: see @details above for the full explanation ---
    yaxe.trans <- tolower(trimws(get.setting(job, "yaxe.trans")))
    if (!yaxe.trans %in% c("none", "log", "log10")) {
      cat(sprintf("NOTE: '%s' - $yaxe.trans = '%s' is not one of none/log/log10 - defaulting to 'none'.\n",
                   job.label, get.setting(job, "yaxe.trans")))
      yaxe.trans <- "none"
    }
    if (pool.mode == "stacked" && yaxe.trans != "none") {
      cat(sprintf("NOTE: '%s' - $plot.pool = \"stacked\" is drawn on a regular Y axis ($yaxe.trans = '%s' not used): on a log axis the heights of a stack can't be added up.\n",
                  job.label, yaxe.trans))
      yaxe.trans <- "none"
    }
    ## top of every bar: a stack is its names added up
    bar.tops <- if (pool.mode == "stacked")
      as.numeric(tapply(pd$observation.count, paste(pd$facet.panel.value, pd$bar.type, pd$date.parsed, sep = "\r"), sum, na.rm = TRUE)) else pd$observation.count
    loglabels <- isTRUE(as.logical(get.setting(job, "loglabels")))

    y.scale.mode <- tolower(trimws(get.setting(job, "y.scale")))
    if (!y.scale.mode %in% c("regular", "rounded", "custom")) {
      cat(sprintf("NOTE: '%s' - $y.scale = '%s' is not one of regular/rounded/custom - defaulting to 'regular'.\n",
                   job.label, get.setting(job, "y.scale")))
      y.scale.mode <- "regular"
    }

    ymax.raw <- suppressWarnings(as.numeric(get.setting(job, "ymax")))
    if (is.na(ymax.raw) || ymax.raw <= 0) {
      ymax.raw <- max(bar.tops, na.rm = TRUE)
      cat(sprintf("NOTE: '%s' - $ymax not given (or not a usable positive number) - defaulting to the max observed count in this plot's data (%s).\n",
                   job.label, ymax.raw))
    }

    trans.fn <- switch(yaxe.trans,
      none  = function(x) x,
      log   = function(x) log1p(x),
      log10 = function(x) log10(x + 1)
    )
    # inverse of trans.fn - needed below to place "regular"/"rounded" breaks
    # evenly along the (possibly transformed) AXIS rather than evenly along
    # the raw count range. See @details ("BUGFIX...evenly spaced") for why.
    inv.trans.fn <- switch(yaxe.trans,
      none  = function(x) x,
      log   = function(x) expm1(x),
      log10 = function(x) 10^x - 1
    )

    if (y.scale.mode == "custom") {
      y.custom.raw <- suppressWarnings(as.numeric(strsplit(get.setting(job, "y.custom"), ";", fixed = TRUE)[[1]]))
      y.custom.raw <- sort(unique(y.custom.raw[!is.na(y.custom.raw)]))
      if (length(y.custom.raw) == 0) {
        cat(sprintf("NOTE: '%s' - $y.scale = 'custom' but $y.custom has no usable numbers - falling back to 'regular'.\n", job.label))
        y.scale.mode <- "regular"
      }
    }
    if (y.scale.mode != "custom") {
      # Breaks are placed at 0/25/50/75/100% evenly-spaced POSITIONS along
      # the axis (i.e. evenly spaced in TRANSFORMED space), then converted
      # back to raw counts for the label. When $yaxe.trans = "none" this is
      # identical to the old "evenly spaced in raw count units" behavior
      # (trans.fn/inv.trans.fn are both the identity function, so nothing
      # changes for that case) - it only matters, and only differs, when
      # $yaxe.trans is "log"/"log10".
      frac <- c(0, 0.25, 0.5, 0.75, 1)
      trans.lo <- trans.fn(0)
      trans.hi <- trans.fn(ymax.raw)
      raw.breaks <- inv.trans.fn(trans.lo + frac * (trans.hi - trans.lo))
      if (y.scale.mode == "rounded") raw.breaks <- round(raw.breaks)
    } else {
      raw.breaks <- y.custom.raw
    }
    raw.breaks <- sort(unique(raw.breaks))
    # never let $ymax/$y.custom clip a real bar or a user-declared break
    y.upper <- max(c(ymax.raw, raw.breaks, bar.tops), na.rm = TRUE)

    pd$obs.plot <- trans.fn(pd$observation.count)
    ## plot.zero = FALSE: 0 bars are kept (bar positions unchanged) but drawn fully transparent
    ## one setting per data set: plot.zero_all.detections, plot.zero_40khzmyo (else plot.zero)
    z.all <- plotutil_zero_set("all.detections", plot.inputs, job, get.default)
    z.khz <- plotutil_zero_set("40khzmyo", plot.inputs, job, get.default)
    pd$.alpha <- ifelse(pd$observation.count == 0 & !ifelse(pd$bar.type == "40kHzMyo", z.khz, z.all), 0, 1)
    break.pos <- trans.fn(raw.breaks)
    # break.pos (axis position) is always computed from the exact, unrounded raw.breaks so the
    # BUGFIX 2026-08-28 even-spacing above stays exact. label.breaks is a display-only copy: under
    # "regular" with a log/log10 transform, inverse-transforming an evenly-spaced fraction produces
    # near-irrational values (e.g. 2.898549...), which format()'s default 7-significant-digit rule
    # then prints in full (e.g. "2.898549") - clearly not an intended axis label. Rounding to 1
    # decimal place for display only (not for "custom", where the user's own exact numbers are used
    # verbatim, and redundant but harmless for "rounded", which is already whole numbers) fixes this
    # without touching the break positions themselves.
    label.breaks <- if (y.scale.mode == "custom") raw.breaks else round(raw.breaks, 1)
    break.labels <- if (loglabels) {
      format(round(break.pos, 2))
    } else {
      format(label.breaks, big.mark = ",", trim = TRUE, scientific = FALSE)
    }

    plots[[job.key]] <- list(
      job.label = job.label, job = job, pd = pd, panel.labels = panel.labels,
      facpan = facpan, spp.plot = spp.plot, date.start = date.start, date.end = date.end, date.days = date.days,
      khz.flag = khz.flag, break.pos = break.pos, break.labels = break.labels,
      y.upper.plot = trans.fn(y.upper), group.col = group.col,
      plot.sets.vals = plot.sets.vals, pool = pool.mode, group.levels = group.levels, nights = nights,
      log.breaks = plotutil_log_breaks(log.nights, if ("aru.name" %in% names(pd.all)) pd.all$aru.name else pd.all$.name, date.start, date.end),
      legend.flag = legend.flag,
      label.flag = isTRUE(lab$on), label.levels = lab$levels, label.colors = lab$colors, border = border,
      facet.plot = facet.plot.flag, facet.raw = ordered.levels,
      facet.ids = plotutil_facet_id(ordered.levels, facet.kind),
      resolved.legend.position = get.default("legend.position")  # exposed for testing the aes.style resolver (round nineteen)
    )
    cat(sprintf("Prepared plot data for '%s': %d observation row(s) across %d panel(s).\n",
                 job.label, nrow(pd), length(panel.levels.raw)))
  }

  ## $facet.plot = FALSE (2026-10-09): one plot per facet instead of one
  ## faceted plot
  plots.expanded <- list()
  for (job.key in names(plots)) {
    cur.job <- plots[[job.key]]$job
    p <- plots[[job.key]]
    if (isTRUE(p$facet.plot)) {
      plots.expanded[[job.key]] <- p
    } else {
      parts <- plotutil_split_facets(p, p$facet.raw, "sppid", "batz.plot.bar_activity.site")
      for (k in seq_along(parts)) plots.expanded[[paste0(job.key, ".", k)]] <- parts[[k]]
    }
  }
  plots <- plots.expanded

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

      xaxe.date.labels.fmt <- get.setting(p$job, "date.format")
      if (is.na(xaxe.date.labels.fmt) || !nzchar(trimws(xaxe.date.labels.fmt))) {   # blank: plotopts xaxe.labelformat, else Jun-26
        xaxe.date.labels.fmt <- get.default("xaxe.labelformat")
        if (is.na(xaxe.date.labels.fmt) || !nzchar(trimws(xaxe.date.labels.fmt))) xaxe.date.labels.fmt <- "%b-%d"
      }
      xaxe.date.labels.fmt <- gsub("\\n", "\n", gsub("/n", "\n", xaxe.date.labels.fmt, fixed = TRUE), fixed = TRUE)
      ## $date.interval with dates: those are the labels and $xaxe.interval is ignored
      date.int <- plotutil_date_interval(get.setting(p$job, "date.interval"), p$date.start, p$date.end, job.label)
      xaxe.n.labels <- NA_real_
      if (!is.null(date.int)) {
        xaxe.breaks <- date.int
      } else {
        xaxe.breaks <- plotutil_xaxe_breaks(get.setting(p$job, "xaxe.interval"), p$date.start, p$date.end, job.label)
        xaxe.n.labels <- length(xaxe.breaks)
      }
      ## date windows: the X axis holds only the listed days, side by side
      p$pd$x.val <- if (is.null(p$date.days)) p$pd$date.parsed else
        factor(format(p$pd$date.parsed, "%Y-%m-%d"), levels = format(p$date.days, "%Y-%m-%d"))
      xaxe.buffer <- suppressWarnings(as.numeric(get.default("xaxe.date.buffer.days")))
      if (is.na(xaxe.buffer)) xaxe.buffer <- 0.5

      fill.legend.limits <- if (isTRUE(p$khz.flag)) c("All detections", "40kHzMyo") else "All detections"
      fill.legend.breaks <- if (isTRUE(p$khz.flag)) "40kHzMyo" else character(0)

      # Drawn as TWO separate geom_col() layers (all-detections first/bottom,
      # 40kHzMyo second/on top) - see @details for the real overlay bug this
      # fixed.
      #
      # $plot.pool (2026-12-26, per Josh): "dodge" = every name its own bar; the
      # bars of a night touch and bar.spacer (0.25 of a bar) separates the
      # nights; a name out that night with no bar keeps its place
      # (plotutil_dodge_slots()). "stacked" = the names on top of each other.
      # "sum" / "mean" / "separate" (or one name) = one bar per night.
      bar.width.val <- as.numeric(get.default("bar.width"))
      stack.flag <- identical(p$pool, "stacked")
      sl <- if (identical(p$pool, "dodge")) plotutil_dodge_slots(p$pd$group.val, p$pd$date.parsed, p$group.levels, aru.list) else list(k = 1L)
      dodge.flag <- !stack.flag && identical(p$pool, "dodge") && length(unique(p$pd$group.val)) > 1
      if (sl$k > 1) {
        spacer <- suppressWarnings(as.numeric(plotutil_style(get.default, "bar.spacer", 0.25)))
        if (is.na(spacer) || spacer < 0) spacer <- 0.25
        bar.width.val <- 1 / (sl$k + spacer)
        x0 <- if (is.null(p$date.days)) p$pd$date.parsed else match(as.numeric(p$pd$date.parsed), as.numeric(p$date.days))
        p$pd$x.val <- x0 + (sl$slot - (sl$k + 1) / 2) * bar.width.val
      }
      p$pd$group.val <- factor(p$pd$group.val, levels = p$group.levels)
      bar.position <- if (stack.flag) "stack" else "identity"
      p$bar.places <- sl$k

      # $legend / per-bar coloring (2026-08-29 follow-up, round 2 - see
      # Details): when dodging or stacking (>1 selected $plot.set value)
      # AND $legend is on, every bar is FILLED with its own $plot.set
      # value's own color. The "40kHzMyo" bar keeps its own fixed color
      # regardless of which value it belongs to - both live in ONE combined
      # fill scale/legend, since fill can only be mapped to one variable at
      # a time.
      show.groupval.color <- (isTRUE(p$legend.flag) && dodge.flag) || stack.flag || isTRUE(p$label.flag)   # $plot.set_label: always a legend

      bar.out.col <- plotutil_style(get.default, "bar.outline.color", NA)        # bar outlines (blank: none)
      bar.out.lw  <- plotutil_style(get.default, "bar.outline.linewidth", 0.5)
      if (show.groupval.color) {
        groupval.levels <- p$group.levels[p$group.levels %in% as.character(p$pd$group.val)]
        groupval.palette <- strsplit(get.default("legend.groupval.colors"), ";", fixed = TRUE)[[1]]
        groupval.palette <- trimws(groupval.palette[nzchar(trimws(groupval.palette))])
        if (length(groupval.palette) == 0) {
          # fallback palette (ColorBrewer "Dark2"-style) if aes.plotopts's
          # own $legend.groupval.colors is blank/unusable - never fatal.
          groupval.palette <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a",
                                 "#66a61e", "#e6ab02", "#a6761d", "#666666")
        }
        # cycles back to the first color if there are more selected values
        # than colors configured - see Details for why this was chosen over
        # erroring or auto-generating extra colors.
        groupval.colors <- groupval.palette[((seq_along(groupval.levels) - 1) %% length(groupval.palette)) + 1]
        names(groupval.colors) <- groupval.levels

        pd.fill <- p$pd
        pd.fill$fill.val <- ifelse(pd.fill$bar.type == "40kHzMyo", "40kHzMyo", as.character(pd.fill$group.val))
        if (isTRUE(p$label.flag)) {                       # colour and legend by $aru.label
          groupval.levels <- p$label.levels[p$label.levels %in% pd.fill$aru.label]
          groupval.colors <- p$label.colors[groupval.levels]
          pd.fill$fill.val <- ifelse(pd.fill$bar.type == "40kHzMyo", "40kHzMyo", pd.fill$aru.label)
          if (stack.flag) pd.fill$group.val <- factor(paste(pd.fill$aru.label, pd.fill$group.val, sep = "\r"),
            levels = unique(paste(pd.fill$aru.label, pd.fill$group.val, sep = "\r")[order(match(pd.fill$aru.label, groupval.levels), as.integer(pd.fill$group.val))]))
        }
        khz.fill <- get.default("bar.40khzmyo.fill")

        ## The detectors are the fill legend; the 40kHzMyo bars get their own
        ## legend (a colour key with no outline, drawn with the 40kHzMyo fill).
        ## legend.40khzmyo (2026-11-19, per Josh): "before" (default) = the
        ## 40kHzMyo key first, then the detectors, on one row; "after" = after
        ## them on one row; "below" = on its own row under the detectors.
        khz.at <- tolower(trimws(as.character(get.default("legend.40khzmyo"))))
        if (is.na(khz.at) || !nzchar(khz.at)) khz.at <- "before"
        if (!khz.at %in% c("before", "after", "below")) {
          cat(sprintf('NOTE: %s - legend.40khzmyo "%s" is not "before", "after" or "below" - "before" used.\n', job.label, khz.at))
          khz.at <- "before"
        }
        g <- ggplot2::ggplot(pd.fill, ggplot2::aes(x = x.val)) +
          ggplot2::geom_col(data = pd.fill[pd.fill$bar.type == "All detections", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = fill.val, group = group.val, alpha = .alpha),
                             width = bar.width.val, position = bar.position, colour = bar.out.col, linewidth = bar.out.lw) +
          ggplot2::geom_col(data = pd.fill[pd.fill$bar.type == "40kHzMyo", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, group = group.val, alpha = .alpha, colour = "40kHzMyo"),
                             fill = khz.fill, linewidth = 0, width = bar.width.val, position = bar.position,
                             show.legend = c(colour = isTRUE(p$khz.flag), fill = FALSE)) +
          ggplot2::scale_fill_manual(name = plotutil_title(get.default("legend.groupval.title")),
                                      breaks = groupval.levels, limits = groupval.levels, values = groupval.colors,
                                      guide = ggplot2::guide_legend(order = if (khz.at == "before") 2 else 1, nrow = 1, byrow = TRUE)) +
          ggplot2::scale_colour_manual(name = NULL, breaks = "40kHzMyo", limits = "40kHzMyo", values = c(`40kHzMyo` = NA),
                                        guide = ggplot2::guide_legend(order = if (khz.at == "before") 1 else 2, nrow = 1,
                                          override.aes = list(fill = khz.fill, colour = NA, alpha = 1)))
      } else {
        g <- ggplot2::ggplot(p$pd, ggplot2::aes(x = x.val)) +
          ggplot2::geom_col(data = p$pd[p$pd$bar.type == "All detections", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = bar.type, group = group.val, alpha = .alpha),
                             width = bar.width.val, position = bar.position, colour = bar.out.col, linewidth = bar.out.lw) +
          ggplot2::geom_col(data = p$pd[p$pd$bar.type == "40kHzMyo", , drop = FALSE],
                             ggplot2::aes(y = obs.plot, fill = bar.type, group = group.val, alpha = .alpha),
                             width = bar.width.val, position = bar.position, colour = bar.out.col, linewidth = bar.out.lw) +
          ggplot2::scale_fill_manual(name = plotutil_title(get.default("bar.fill.legend.title")),
            breaks = fill.legend.breaks, limits = fill.legend.limits,
            values = c(`All detections` = get.default("bar.alldetections.fill"),
                       `40kHzMyo` = get.default("bar.40khzmyo.fill")))
      }

      ## $plot.set_border: one more layer on top - the same bars, no fill, a
      ## border on the listed labels (one layer per border colour)
      if (!is.null(p$border)) {
        kb <- function(x) tolower(trimws(as.character(x)))
        bd <- p$pd[p$pd$bar.type == "All detections", , drop = FALSE]
        bi <- match(kb(bd$border.label), kb(p$border$label))
        bcol <- unique(p$border$color)
        key.of <- vapply(bcol, function(cc) paste(p$border$label[p$border$color == cc], collapse = ", "), "")
        rest <- sort(unique(bd$border.label[is.na(bi) & !is.na(bd$border.label)]))
        keys <- c(unname(key.of), if (length(rest)) paste0("none: ", paste(rest, collapse = ", ")))
        bd$border.key <- ifelse(is.na(bi), keys[length(keys)], key.of[match(p$border$color[bi], bcol)])
        lt <- stats::setNames(c(rep("solid", length(bcol)), if (length(rest)) "blank"), keys)
        for (cc in bcol) {
          b1 <- bd; b1$border.line <- ifelse(!is.na(bi) & p$border$color[bi] == cc & b1$.alpha > 0, b1$border.key, ".none")
          g <- g + ggplot2::geom_col(data = b1, ggplot2::aes(y = obs.plot, group = group.val, linetype = border.line), fill = NA, colour = cc,
                                     linewidth = plotutil_style(get.default, "bar.border.linewidth", 0.6), width = bar.width.val, position = bar.position,
                                     show.legend = c(linetype = TRUE, fill = FALSE, colour = FALSE, alpha = FALSE))
        }
        g <- g + ggplot2::scale_linetype_manual(name = plotutil_title(plotutil_style(get.default, "legend.border.title", "Border")), breaks = keys, limits = c(keys, ".none"), values = c(lt, .none = "blank"),
          guide = ggplot2::guide_legend(order = 3, nrow = 1, override.aes = list(fill = "grey85", alpha = 1, colour = c(bcol, if (length(rest)) NA))))
      }

      g <- g + ggplot2::scale_alpha_identity() +                         # 0 bars transparent (plot.zero = FALSE)
        ggplot2::scale_y_continuous(limits = c(0, p$y.upper.plot), breaks = p$break.pos, labels = p$break.labels,
          name = paste0("\n", get.setting(p$job, "yaxe.title"))) +
        (if (is.null(p$date.days))
          ggplot2::scale_x_date(limits = c(p$date.start - xaxe.buffer, p$date.end + xaxe.buffer),
            breaks = xaxe.breaks, date_labels = xaxe.date.labels.fmt,
            name = paste0("\n", get.setting(p$job, "xaxe.title")))
        else {
          lv <- format(p$date.days, "%Y-%m-%d")
          br <- if (!is.null(date.int)) intersect(format(date.int, "%Y-%m-%d"), lv) else
            if (length(lv) <= round(xaxe.n.labels) || round(xaxe.n.labels) < 2) lv else
            lv[unique(round(seq(1, length(lv), length.out = round(xaxe.n.labels))))]
          if (sl$k > 1) ggplot2::scale_x_continuous(limits = c(0.4, length(lv) + 0.6), breaks = match(br, lv), expand = ggplot2::expansion(0),
            labels = format(p$date.days, xaxe.date.labels.fmt)[match(br, lv)], name = paste0("\n", get.setting(p$job, "xaxe.title"))) else
          ggplot2::scale_x_discrete(limits = lv, breaks = br, drop = FALSE,
            labels = stats::setNames(format(p$date.days, xaxe.date.labels.fmt), lv),
            name = paste0("\n", get.setting(p$job, "xaxe.title")))
        }) +
        ggplot2::facet_wrap(~facet.panel.value, ncol = as.numeric(get.default("facpan.numcol")), drop = FALSE) +
        ggplot2::labs(title = job.label) +
        ggplot2::theme_bw() +
        ggplot2::theme(
          panel.grid.major = ggplot2::element_blank(),
          panel.grid.minor = ggplot2::element_blank(),
          strip.background = ggplot2::element_blank(),
          panel.border = ggplot2::element_rect(linewidth = as.numeric(get.default("panel.border.linewidth")), colour = "grey20", fill = NA),
          legend.position = get.default("legend.position"),
          legend.box = if (show.groupval.color) (if (khz.at == "below") "vertical" else "horizontal") else NULL,   # legend.40khzmyo
          legend.box.just = if (show.groupval.color) (if (khz.at == "below") "left" else "center") else NULL,
          legend.spacing.y = if (show.groupval.color) grid::unit(0, "pt") else NULL,
          legend.margin = if (show.groupval.color) ggplot2::margin(1, 5.5, 1, 5.5) else NULL,
          plot.title = ggplot2::element_text(hjust = as.numeric(get.default("plot.title.hjust")), face = plotutil_face(get.default("plot.title.face")), size = as.numeric(get.default("plot.title.size"))),
          axis.title = ggplot2::element_text(size = as.numeric(get.default("axis.title.size")), face = plotutil_face(get.default("axis.title.face"))),
          axis.text = ggplot2::element_text(size = as.numeric(get.default("axis.text.size"))),
          legend.text = ggplot2::element_text(size = as.numeric(get.default("legend.text.size"))),
          legend.title = ggplot2::element_text(size = as.numeric(get.default("legend.title.size")), face = plotutil_face(get.default("legend.title.face"))),
          strip.text = ggplot2::element_text(size = plotutil_num(get.default("strip.text.size"), 10)),
          panel.spacing.x = grid::unit(as.numeric(get.default("panel.spacing.x")), "pt")
        )

      g <- g + plotutil_text_theme(get.default)   # text sizes / faces (call, fig.list, plotopts)

      ## $break.start / $break.end (2026-11-19, per Josh): nights a detector
      ## failed, shaded behind the bars in every panel (break.fill, default
      ## grey85). Several windows: ";" lists, paired in order.
      brk.split <- function(v) { x <- trimws(gsub('"', "", unlist(strsplit(as.character(v), "[;,]")))); x[!is.na(x) & nzchar(x) & toupper(x) != "NA"] }
      b0 <- parse.flex.date(brk.split(get.setting(p$job, "break.start")))
      b1 <- parse.flex.date(brk.split(get.setting(p$job, "break.end")))
      if (!length(b0) && !length(b1) && !is.null(p$log.breaks) && is.null(p$date.days)) {   # blank: the nights without a log record
        b0 <- p$log.breaks$start; b1 <- p$log.breaks$end
      }
      if (length(b0) || length(b1)) {
        if (length(b0) != length(b1) || any(is.na(c(b0, b1))) || any(b1 < b0)) {
          cat(sprintf("NOTE: '%s' - $break.start / $break.end must be dates in pairs (end on or after start) - not shaded.\n", job.label))
        } else if (!is.null(p$date.days)) {
          cat(sprintf("NOTE: '%s' - $break.start / $break.end are not shaded on a plot with date windows.\n", job.label))
        } else {
          lim <- c(p$date.start - xaxe.buffer, p$date.end + xaxe.buffer)
          bw <- data.frame(xmin = pmax(b0 - 0.5, lim[1]), xmax = pmin(b1 + 0.5, lim[2]))
          bw <- bw[bw$xmax > bw$xmin, , drop = FALSE]
          if (nrow(bw)) {
            bf <- get.default("break.fill"); if (is.na(bf) || !nzchar(trimws(bf))) bf <- "grey85"
            g <- g + ggplot2::geom_rect(data = bw, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
                                        fill = bf, colour = NA, inherit.aes = FALSE)
            g$layers <- c(g$layers[length(g$layers)], g$layers[-length(g$layers)])   # behind the bars
          }
        }
      }
      g <- plotutil_check_overlap(g)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
      ggplots[[job.key]] <- g

      ## File naming (round twenty-one), per Josh (2026-09-24): "the plots
      ## come out too fast resulting in overwriting of plots" - see
      ## @details, "File naming (round twenty-one)". <daterange> is this
      ## job's own resolved $date.start/$date.end (Date objects, already
      ## parsed above), formatted YYYYMMDDtoYYYYMMDD. This REPLACES the old
      ## aru.token ($plot.set value(s) joined with "+", "-pooled" suffix)
      ## as the filename's own plot-identifying token, per Josh's literal
      ## naming spec - see @details for this scope decision, flagged for
      ## Josh (the $plot.set/pooled distinction is no longer recoverable
      ## from the file name alone).
      ## File naming 2026-10-09, per Josh - see plotutil_figlist_filename():
      ## <plot.name>_F_<facet.first>to<facet.last>_<plot.set>_<dates>_<TIMESTAMP>.png
      ## (faceted) or <plot.name>_<facet>_<plot.set>_<dates>_<TIMESTAMP>.png
      fname <- plotutil_figlist_filename(p$job$plot.name, p$facet.ids, p$facet.plot,
                                     if (p$pool %in% c("stacked", "sum", "mean")) paste0(paste(if (length(p$plot.sets.vals)) p$plot.sets.vals else "all", collapse = "+"), "-", p$pool) else p$plot.sets.vals,
                                     p$date.start, p$date.end, fn.name = "batz.plot.bar_activity.site", project.name = project.name)
      fname <- file.path(dir.save, fname)

      dims <- plotutil_plot_dimensions(p$job, plot.inputs, job.label, "batz.plot.bar_activity.site", units = get.default("ggsave.units"))   # $plot.dimensions (returned in inches)
      p$file <- fname; p$dims <- dims; p$pd$group.val <- as.character(p$pd$group.val); plots[[job.key]] <- p
      if (!is.null(dir.save)) sv$out(g, fname, function(.f) plotutil_ggsave(.f, plot = g,
        width = if (!is.null(dims)) dims[1] else as.numeric(get.default("plot.width")) + as.numeric(get.default("ggsave.width.pad")),
        height = if (!is.null(dims)) dims[2] else as.numeric(get.default("plot.height")) + as.numeric(get.default("ggsave.height.pad")),
        units = if (!is.null(dims)) "in" else get.default("ggsave.units"), dpi = as.numeric(get.default("ggsave.dpi")),
        space = plotutil_space_settings(function(k) tryCatch(get.default(k), error = function(e) NULL))))
    }
  } else {
    cat("ggplot2 is not installed - returning prepared data only, no plot object/PNG produced.\n")
  }

  invisible(list(plots = plots, ggplots = ggplots))
  })
}
