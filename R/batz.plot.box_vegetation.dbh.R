#' Box plot of tree and snag DBH at each site
#'
#' Draws the diameter at breast height (DBH) of the trees and snags measured
#' in the \code{quad} tab of the Survey123 site-visit workbook made by
#' \code{\link{batz.prep_survey123.aru.list}}: one box per site
#' (\code{$aru.name}) and type, snags and trees side by side, sites on the X
#' axis, DBH on the Y axis. Trees: \code{$vegetation.tree_tree1.dbh.overall}
#' ... \code{tree3.dbh.overall}; snags: \code{$vegetation.snag_snag1.dbh.overall}
#' ... \code{snag3.dbh.overall}. One PNG is saved.
#'
#' @param data (required) The quad tab: a data frame, the list returned by
#'   \code{\link{batz.prep_survey123.aru.list}} (its \code{$quad} is used),
#'   or the path to the merged workbook (\code{.xlsx}; sheet \code{quad}).
#'   Needs \code{$aru.name} and the DBH columns; \code{$project.name} when
#'   \code{project.name} is given.
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) Plot settings (the old argument name \code{plotopts}
#'   is still read, with a WARNING): \code{NULL} (default; built-in defaults),
#'   a data frame, or the path to a \code{.csv} or \code{.xlsx} file, laid
#'   out like \verb{pltop.box_vegetation.dbh.csv}: columns \code{$category},
#'   \code{$parameter}, \code{$default.value}, and optionally
#'   \code{$override.value} and \code{$notes}. A parameter left out uses the
#'   built-in default. See "Settings" in Details.
#'   Optional rows \code{plot.title.face}, \code{axis.title.face} and
#'   \code{legend.title.face} (\code{"plain"}, \code{"bold"}, \code{"italic"},
#'   \code{"bold.italic"}) set the title fonts; a missing row gives bold.
#'   \code{plot.zero} (the plotopts row or typed into the call), default
#'   \code{FALSE}: values of 0 (bars, tiles, cells) are not drawn; \code{TRUE}
#'   draws them.
#'   \code{aes.plotopts} can also be the path to a settings .csv file, or to a
#'   pooled .xlsx workbook (e.g. from \code{\link{batz.generate_plotopts}} or
#'   Batz_reference_db): its tab \verb{pltop.box_vegetation.dbh} is read.
#'   Text sizes and faces (rows \code{plot.title.size}, \code{plot.title.face},
#'   \code{axis.title.size}, \code{axis.title.face}, \code{axis.title.x.size},
#'   \code{axis.title.y.size}, \code{axis.text.size}, \code{axis.text.x.size},
#'   \code{axis.text.y.size}, \code{legend.title.size}, \code{legend.title.face},
#'   \code{legend.text.size}, \code{strip.text.size} (panel titles),
#'   \code{strip.text.face}): a blank row keeps the function's own value; the
#'   \code{.x} / \code{.y} rows override the general one for that axis.
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. Project to plot (rows
#'   whose \code{$project.name} matches, case ignored) and the first part of
#'   the file name. Blank = every row, and the file name has no project part.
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
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the PNG (and
#'   table) is saved in (created if needed). \code{NULL} = nothing saved.
#'   A legend at the top or bottom that is wider than the saved image is
#'   wrapped over two or more lines, and the saved height grows by the
#'   extra legend height so the panels keep their size.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Name of the
#'   \code{aes.plotopts} column read before \code{$default.value} (an old
#'   \code{$overide.value} column is still read).
#' @param legend.position (optional, default = \code{c("right", "bottom", "left", "top")}) \code{"right"} (default), \code{"bottom"},
#'   \code{"left"}, \code{"top"} (or \code{"none"}). Where the legend goes.
#' @param site.names (optional, default = \code{NULL}) Character vector, default \code{NULL} (all sites,
#'   sorted). Sites (\code{$aru.name}) to plot, in X-axis order. Also accepts
#'   one string separated by ";" or ",".
#' @param size (optional, default = \code{c("page", "half page", "powerpoint", "half powerpoint")}) \code{"page"} (default), \code{"half page"},
#'   \code{"powerpoint"}, \code{"half powerpoint"}, or \code{"<width>x<height>"}
#'   in inches (e.g. \code{"8x5"}). PNG size, width x height: page 6 x 7,
#'   half page 6 x 4, powerpoint 12 x 6, half powerpoint 6 x 6.
#' @param table (optional, default = \code{TRUE}) Logical, default \code{TRUE}. TRUE also saves the summary
#'   table (one row per site and type: \code{$site}, \code{$type},
#'   \code{$n}, \code{$min}, \code{$median}, \code{$mean}, \code{$max})
#'   as an Excel file next to the PNG (tabs
#'   \code{data} (the table), \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log} (everything the function printed, then its own log rows)).
#' @param type.colors (optional, default = \code{NULL}) Character, default \code{NULL}: \code{"Snag=grey75;Tree=white"}.
#'   Box fill of snags and trees: \code{type=color} pairs, or two colors in
#'   the order snag, tree.
#' @param units (optional, default = \code{c("in", "cm")}) \code{"in"} (default) or \code{"cm"}. Units plotted. Each
#'   record's \code{$measurement.units} (in or cm) is read and converted
#'   (1 in = 2.54 cm); a record with no unit is taken to be in \code{units}.
#' @param ... (optional) Any other setting listed in Details ("Settings"), typed into
#'   the call by name (e.g. \code{yaxe.max = 20}); used before
#'   \code{aes.plotopts}.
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
#' @return Invisibly, a list: \code{$plot} (the ggplot), \code{$dbh} (one
#'   row per tree or snag: \code{$site}, \code{$type}, \code{$column},
#'   \code{$dbh}), \code{$summary} (per site and type: \code{$n},
#'   \code{$min}, \code{$median}, \code{$mean}, \code{$max}), \code{$settings}
#'   (the value used for every setting and where it came from:
#'   \code{"input"}, \code{"plotopts"} or \code{"default"}), \code{$file}
#'   (the PNG, or \code{NA}) and \code{$file.table} (the Excel file, or \code{NA}).
#'
#' @details
#' \strong{Settings.} Every setting is taken, in this order, from:
#' \enumerate{
#'   \item the value typed into the function call in this R session
#'     (\code{site.names}, \code{type.colors}, \code{units},
#'     \code{legend.position}, \code{size}, \code{table}, or any other setting by name in \code{...});
#'   \item \code{aes.plotopts}: \code{$override.value} (\code{aes.style}) when
#'     filled, else \code{$default.value};
#'   \item the built-in default (\code{batz.plot.box_vegetation.dbh.defaults()}).
#' }
#' \code{aes.plotopts} can hold the five inputs above as \code{$parameter} rows
#' as well as these: \code{site.column}, \code{tree.columns},
#' \code{snag.columns}, \code{snag.include} (TRUE/FALSE), \code{tree.label},
#' \code{snag.label}, \code{units.column}, \code{xaxe.title},
#' \code{yaxe.title} (blank = "Diameter at Breast Height (inches)" or
#' "(cm)"), \code{yaxe.max} (blank = from the data), \code{legend.title},
#' \code{box.width}, \code{box.outline.color}, \code{box.linewidth},
#' \code{whisker.caps},
#' \code{outliers.show}, \code{points.show}, \code{point.size},
#' \code{plot.zero} (FALSE = a DBH of 0 is not drawn), \code{axis.title.size},
#' \code{axis.title.face}, \code{axis.text.size}, \code{legend.title.size},
#' \code{legend.title.face}, \code{legend.text.size},
#' \code{legend.key.size}, \code{ggsave.dpi}. Lists are separated by ";".
#'
#' \strong{DBH values.} One value per tree or snag: its \code{.overall}
#' column (the square root of the sum of the squared DBH of each trunk, made
#' by \code{\link{batz.prep_survey123.aru.list}}). When a workbook has no
#' \code{.overall} column, it is worked out the same way from the DBH column
#' (e.g. \code{"6;8;10"} gives 14.142). Values that are not numbers are left
#' out.
#'
#' \strong{Boxes.} Standard box plots (median line, box from the 25th to the
#' 75th percentile, whiskers to the furthest value within 1.5 times the box
#' height). A site with only trees or only snags keeps the same box width,
#' centred on the site. The Y axis starts at 0.
#'
#' \strong{File name.}
#' \verb{[<project.name>_]vegetation.dbh_<YYYYMMDDHHMMSS>.png}; the table
#' \verb{[<project.name>_]vegetation.dbh_table_<YYYYMMDDHHMMSS>.xlsx}.
#'
#' @seealso \code{\link{batz.prep_survey123.aru.list}},
#'   \code{\link{batz.plot.bar_vegetation.species}}
#'
#' @examples
#' \dontrun{
#' batz.plot.box_vegetation.dbh("mergedsurvey123.xlsx", project.name = "Bristol NH")
#' batz.plot.box_vegetation.dbh(m, project.name = "Falmouth", size = "powerpoint",
#'                          type.colors = "Snag=grey60;Tree=white", units = "cm")
#' }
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
#' tab): \code{point.color}, \code{point.shape}, \code{outlier.color}, \code{outlier.shape}, \code{outlier.size}.
#' Colours: a name or #hex, "NA" = none; linewidth in mm; shape 0-25 or a
#' name (circle, square, triangle ...); linetype solid, dashed, dotted,
#' dotdash, longdash or twodash.
#'
#' @export
batz.plot.box_vegetation.dbh <- function(data,
                                         aes.plotopts = batz.util_session.default("pltop", NULL),
                                         project.name = batz.util_session.default("project.name", ""),
                                         save.auto = TRUE,
                                         dir.save = getwd(),
                                         aes.style = "override.value",
                                         legend.position = c("right", "bottom", "left", "top"),
                                         site.names = NULL,
                                         size = c("page", "half page", "powerpoint", "half powerpoint"),
                                         table = TRUE,
                                         type.colors = NULL,
                                         units = c("in", "cm"),
                                         ...,
                                         beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  sv <- util_saver(save.auto, "batz.plot.box_vegetation.dbh", plot = TRUE)   # TRUE save / FALSE / "print" / "generate <n>"
  FN <- "batz.plot.box_vegetation.dbh"
  blank <- function(v) is.null(v) || length(v) == 0 || all(is.na(v)) || all(!nzchar(trimws(as.character(v))))
  split.list <- function(v) {
    if (blank(v)) return(character(0))
    x <- trimws(gsub('"', "", unlist(strsplit(as.character(v), "[;,]"))))
    x[nzchar(x)]
  }
  key <- function(v) tolower(trimws(as.character(v)))

  ## ---- settings: input > aes.plotopts > default ---------------------------------
  defs <- batz.plot.box_vegetation.dbh.defaults()
  po <- NULL
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_aes_legacy(plotutil_dots(...), FN)   # old argument name plotopts
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, "batz.plot.box_vegetation.dbh")   # data frame, settings .csv path or pooled .xlsx path
  if (!is.null(aes.plotopts)) {
    if (is.character(aes.plotopts)) {
      if (!file.exists(aes.plotopts[1])) stop(FN, ": aes.plotopts file not found: ", aes.plotopts[1], call. = FALSE)
      po <- if (grepl("\\.xlsx?$", aes.plotopts[1], ignore.case = TRUE))
        as.data.frame(readxl::read_excel(aes.plotopts[1], sheet = if (length(aes.plotopts) > 1) aes.plotopts[2] else 1, col_types = "text"))
      else utils::read.csv(aes.plotopts[1], check.names = FALSE, colClasses = "character")
    } else if (is.data.frame(aes.plotopts)) po <- aes.plotopts
    else stop(FN, ": aes.plotopts must be a data frame or the path to a .csv / .xlsx file.", call. = FALSE)
    names(po) <- tolower(trimws(names(po)))
    if (!all(c("parameter", "default.value") %in% names(po)))
      stop(FN, ": aes.plotopts needs the columns $parameter and $default.value.", call. = FALSE)
    unknown <- po$parameter[!is.na(po$parameter) & !plotutil_param_key(po$parameter) %in% plotutil_param_key(defs$parameter)]
    if (length(unknown)) cat(sprintf("NOTE: %s - aes.plotopts parameter(s) not used by this function: %s\n", FN, paste(unknown, collapse = ", ")))
  }
  style.col <- if (is.null(po)) NA_character_ else plotutil_aes_style_col(po, aes.style)
  inputs <- list()
  if (!missing(site.names)) inputs$site.names <- site.names
  if (!missing(type.colors)) inputs$type.colors <- type.colors
  if (!missing(units)) inputs$units <- units
  if (!missing(table)) inputs$table <- as.character(table)
  if (!missing(legend.position)) inputs$legend.position <- legend.position
  if (!missing(size)) inputs$size <- size
  dots <- plotutil_dots(...)
  if (length(dots) && !is.null(names(dots))) dots <- dots[!names(dots) %in% c("aes.default", "plotopts")]                                # any other aes.plotopts setting typed into the call
  if (length(dots)) {
    if (is.null(names(dots)) || any(!nzchar(names(dots)))) stop(FN, ': settings in the call must be named, e.g. yaxe.max = 20.', call. = FALSE)
    for (nm in names(dots)) {
      p <- defs$parameter[plotutil_param_key(defs$parameter) == plotutil_param_key(nm)][1]
      if (is.na(p)) cat(sprintf("NOTE: %s - setting in the call not used by this function: %s\n", FN, nm))
      else inputs[[p]] <- paste(as.character(dots[[nm]]), collapse = ";")
    }
  }
  source.of <- list()
  setting <- function(p) {
    if (!is.null(inputs[[p]]) && !blank(inputs[[p]])) { source.of[[p]] <<- "input"; return(inputs[[p]]) }
    if (!is.null(po)) {
      i <- which(plotutil_param_key(po$parameter) == plotutil_param_key(p))[1]
      if (!is.na(i)) {
        v <- if (!is.na(style.col)) po[[style.col]][i] else NA
        if (blank(v)) v <- po$default.value[i]
        if (!blank(v)) { source.of[[p]] <<- "plotopts"; return(as.character(v)) }
      }
    }
    source.of[[p]] <<- "default"
    v <- defs$default.value[defs$parameter == p]
    if (is.na(v)) "" else v
  }
  num <- function(p) {
    v <- suppressWarnings(as.numeric(setting(p)))
    if (length(v) != 1 || is.na(v)) stop(sprintf("%s: setting '%s' = '%s' is not a number.", FN, p, setting(p)), call. = FALSE)
    v
  }
  flag <- function(p) toupper(trimws(setting(p))) %in% c("TRUE", "T", "YES", "Y", "1")
  pick1 <- function(p, allowed) {
    v <- key(setting(p))[1]
    if (!v %in% allowed) stop(sprintf('%s: %s = "%s" - use %s.', FN, p, v, paste0('"', allowed, '"', collapse = ", ")), call. = FALSE)
    v
  }

  ## ---- data --------------------------------------------------------------------
  if (is.character(data) && length(data) == 1) {
    if (!file.exists(data)) stop(FN, ": file not found: ", data, call. = FALSE)
    sh <- readxl::excel_sheets(data)
    s <- sh[tolower(sh) == "quad"][1]
    if (is.na(s)) stop(FN, ": ", basename(data), " has no 'quad' sheet.", call. = FALSE)
    data <- as.data.frame(readxl::read_excel(data, sheet = s, col_types = "text"))
  } else if (!is.data.frame(data) && is.list(data)) {
    if (!"quad" %in% names(data)) stop(FN, ": data is a list without a $quad data frame.", call. = FALSE)
    data <- data$quad
  }
  if (!is.data.frame(data)) stop(FN, ": data must be a data frame, a list with $quad, or the merged workbook path.", call. = FALSE)
  names(data) <- tolower(trimws(names(data)))
  data <- util_headers.std(data)   # headings with "." or "_"

  if (!blank(project.name)) {
    if (!"project.name" %in% names(data)) stop(FN, ": data has no $project.name column.", call. = FALSE)
    keep <- key(data$project.name) == key(project.name)
    if (!any(keep)) stop(FN, ': no rows for project.name = "', project.name, '". Projects in data: ',
                         paste(sort(unique(data$project.name)), collapse = ", "), call. = FALSE)
    data <- data[keep, , drop = FALSE]
  } else if ("project.name" %in% names(data) && length(unique(stats::na.omit(data$project.name))) > 1) {
    cat(sprintf("NOTE: %s - project.name is blank: all %d projects are plotted together.\n", FN,
                length(unique(stats::na.omit(data$project.name)))))
  }

  site.col <- tolower(setting("site.column"))
  if (!site.col %in% names(data)) stop(FN, ": data has no $", site.col, " column (site.column).", call. = FALSE)
  data$.site <- trimws(as.character(data[[site.col]]))
  sites <- split.list(setting("site.names"))
  if (length(sites)) {
    miss <- sites[!key(sites) %in% key(data$.site)]
    if (length(miss)) cat(sprintf("NOTE: %s - site(s) not in data: %s\n", FN, paste(miss, collapse = ", ")))
    data <- data[key(data$.site) %in% key(sites), , drop = FALSE]
    data$.site <- sites[match(key(data$.site), key(sites))]
  } else {
    sites <- sort(unique(data$.site[!is.na(data$.site) & nzchar(data$.site)]))
  }
  if (nrow(data) == 0 || !length(sites)) stop(FN, ": no rows left to plot.", call. = FALSE)

  ## ---- DBH values ------------------------------------------------------------
  units <- pick1("units", c("in", "cm"))
  ucol <- tolower(setting("units.column"))
  rec.unit <- if (ucol %in% names(data)) key(data[[ucol]]) else rep(NA_character_, nrow(data))
  rec.unit[!rec.unit %in% c("in", "cm")] <- units
  factor.to <- ifelse(rec.unit == units, 1, if (units == "in") 1 / 2.54 else 2.54)
  overall <- function(x) vapply(as.character(x), function(v) {
    if (is.na(v) || !nzchar(trimws(v))) return(NA_real_)
    n <- suppressWarnings(as.numeric(trimws(strsplit(v, ";", fixed = TRUE)[[1]])))
    n <- n[!is.na(n)]
    if (length(n)) sqrt(sum(n^2)) else NA_real_
  }, numeric(1), USE.NAMES = FALSE)
  long <- function(cols, type) {
    cols <- tolower(split.list(cols))
    do.call(rbind, lapply(cols, function(cl) {
      ov <- paste0(cl, ".overall")
      v <- if (ov %in% names(data)) suppressWarnings(as.numeric(as.character(data[[ov]])))
           else if (cl %in% names(data)) overall(data[[cl]]) else NULL
      if (is.null(v)) { cat(sprintf("NOTE: %s - column not in data: %s\n", FN, cl)); return(NULL) }
      v <- v * factor.to
      ok <- !is.na(v)
      if (!any(ok)) return(NULL)
      data.frame(site = data$.site[ok], type = type, column = cl, dbh = round(v[ok], 3), stringsAsFactors = FALSE)
    }))
  }
  tree.lab <- setting("tree.label"); snag.lab <- setting("snag.label")
  dbh <- rbind(long(setting("tree.columns"), tree.lab),
               if (flag("snag.include")) long(setting("snag.columns"), snag.lab))
  if (is.null(dbh) || nrow(dbh) == 0) stop(FN, ": no DBH values found for these sites.", call. = FALSE)
  types <- c(snag.lab, tree.lab)[c(snag.lab, tree.lab) %in% dbh$type]
  dbh <- dbh[order(match(dbh$site, sites), match(dbh$type, types)), ]; rownames(dbh) <- NULL
  smry <- stats::aggregate(dbh["dbh"], by = dbh[c("site", "type")], FUN = function(v) c(n = length(v), min = min(v), median = stats::median(v), mean = mean(v), max = max(v)))
  smry <- cbind(smry[c("site", "type")], as.data.frame(smry$dbh))
  smry <- smry[order(match(smry$site, sites), match(smry$type, types)), ]; rownames(smry) <- NULL
  smry[c("min", "median", "mean", "max")] <- round(smry[c("min", "median", "mean", "max")], 3)

  ## ---- colors --------------------------------------------------------------------
  cols.in <- split.list(setting("type.colors"))
  if (length(cols.in) && all(grepl("=", cols.in))) {
    cmap <- stats::setNames(trimws(sub("^[^=]*=", "", cols.in)), key(sub("=.*$", "", cols.in)))
    fills <- unname(cmap[key(c(snag.lab, tree.lab))])
  } else fills <- cols.in[1:2]
  fills[is.na(fills) | !nzchar(fills)] <- c("grey75", "white")[is.na(fills) | !nzchar(fills)]
  names(fills) <- c(snag.lab, tree.lab)

  ## ---- plot ------------------------------------------------------------------------
  legend.position <- pick1("legend.position", c("right", "bottom", "left", "top", "none"))
  sz <- key(setting("size"))
  sizes <- list(page = c(6, 7), `half page` = c(6, 4), powerpoint = c(12, 6), `half powerpoint` = c(6, 6))
  wh <- if (sz %in% names(sizes)) sizes[[sz]] else suppressWarnings(as.numeric(strsplit(sz, "x", fixed = TRUE)[[1]]))
  if (length(wh) != 2 || any(is.na(wh)) || any(wh <= 0))
    stop(FN, ': size = "', sz, '" - use "page", "half page", "powerpoint", "half powerpoint" or "<width>x<height>" (inches).', call. = FALSE)

  pd <- dbh
  pd$site <- factor(pd$site, levels = sites)
  pd$type <- factor(pd$type, levels = types)
  ymax <- suppressWarnings(as.numeric(setting("yaxe.max")))
  if (is.na(ymax)) ymax <- max(pretty(c(0, max(pd$dbh)), n = 4))
  brks <- pretty(c(0, ymax), n = 4); brks <- brks[brks <= ymax]
  ytitle <- setting("yaxe.title")
  if (blank(ytitle)) ytitle <- paste0("Diameter at Breast Height (", if (units == "in") "inches" else "cm", ")")
  bw <- num("box.width")
  dodge <- ggplot2::position_dodge2(preserve = "single", padding = 0.1)

  if (!plotutil_plot_zero(setting("plot.zero"))) pd <- pd[pd$dbh != 0, , drop = FALSE]   # 0 not drawn
  g <- ggplot2::ggplot(pd, ggplot2::aes(x = site, y = dbh, fill = type))
  if (flag("whisker.caps"))                       # short line across the end of each whisker
    g <- g + ggplot2::stat_boxplot(geom = "errorbar", position = ggplot2::position_dodge2(preserve = "single", padding = 0.5),
                                   width = bw, colour = setting("box.outline.color"), linewidth = num("box.linewidth"))
  g <- g +
    ggplot2::geom_boxplot(position = dodge, width = bw, colour = setting("box.outline.color"),
                          linewidth = num("box.linewidth"),
                          outlier.shape = if (flag("outliers.show")) plotutil_style(setting, "outlier.shape", 19) else NA,
                          outlier.colour = plotutil_style(setting, "outlier.color", "black"), outlier.size = plotutil_style(setting, "outlier.size", 1.5))
  if (flag("points.show"))
    g <- g + ggplot2::geom_point(position = ggplot2::position_jitterdodge(jitter.width = 0.1, dodge.width = bw),
                                 size = num("point.size"), colour = plotutil_style(setting, "point.color", "black"),
                                 shape = plotutil_style(setting, "point.shape", 19), show.legend = FALSE)
  g <- g +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_y_continuous(breaks = brks, limits = c(0, ymax), expand = ggplot2::expansion(mult = c(0.05, 0.05))) +
    ggplot2::scale_fill_manual(values = fills, breaks = types,
                               name = if (blank(setting("legend.title"))) NULL else setting("legend.title")) +
    ggplot2::labs(x = setting("xaxe.title"), y = ytitle) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.title = ggplot2::element_text(size = num("axis.title.size"), face = plotutil_face(setting("axis.title.face"))),
                   axis.text = ggplot2::element_text(size = num("axis.text.size")),
                   legend.text = ggplot2::element_text(size = num("legend.text.size")),
                   legend.title = ggplot2::element_text(size = num("legend.title.size"), face = plotutil_face(setting("legend.title.face"))),
                   legend.key.size = ggplot2::unit(num("legend.key.size"), "lines"),
                   legend.position = legend.position)
  if (legend.position %in% c("top", "bottom")) g <- g + ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1))

  g <- g + plotutil_text_theme(setting)                      # text sizes / faces (call, plotopts)
  g <- plotutil_check_overlap(g)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
  file <- NA_character_
  if (!is.null(dir.save)) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    cl <- function(x) gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(x)))
    file <- file.path(dir.save, paste0(if (!blank(project.name)) paste0(cl(project.name), "_"), "vegetation.dbh_",
                                       format(Sys.time(), "%Y%m%d%H%M%S"), ".png"))
    k <- 1; base <- sub("\\.png$", "", file)
    while (sv$save && file.exists(file)) { k <- k + 1; file <- paste0(base, "_", k, ".png") }   # same second
    sv$out(g, file, function(.f) plotutil_ggsave(.f, g, width = wh[1], height = wh[2], units = "in", dpi = num("ggsave.dpi"), bg = "white"))
  }

  used <- c("site.names", "type.colors", "units", "legend.position", "size", "table", defs$parameter)
  used <- unique(used[used %in% names(source.of)])
  settings <- data.frame(parameter = used,
                         value = vapply(used, function(p) paste(setting(p), collapse = ";"), character(1)),
                         source = unlist(source.of[used]), row.names = NULL, stringsAsFactors = FALSE)
  file.table <- NA_character_
  if (flag("table") && !is.null(dir.save)) {
    file.table <- sub("\\.png$", ".xlsx", sub("vegetation\\.dbh_", "vegetation.dbh_table_", file))
    tb <- smry[c("site", "type", "n", "min", "median", "mean", "max")]
    file.table <- sv$xlsx(list(vegetation.dbh_table = tb), file.table)
  }
  invisible(list(plot = g, dbh = dbh, summary = smry, settings = settings, file = file, file.table = file.table))
  })
}


#' Built-in plot settings of batz.plot.box_vegetation.dbh()
#'
#' The settings used when neither the function call nor \code{aes.plotopts}
#' gives a value. They are kept in Batz_reference_db (tab \code{pltop.box_vegetation.dbh}) and
#' carried by the package (\code{\link{batz.util_refdb.sync}}). Write it out as a starting \code{aes.plotopts} file with
#' \code{write.csv(batz.plot.box_vegetation.dbh.defaults(),
#' "pltop.box_vegetation.dbh.csv", row.names = FALSE)}.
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
#' @return Data frame: \code{$category}, \code{$parameter},
#'   \code{$default.value}, \code{$override.value} (blank), \code{$notes}.
#' @export
batz.plot.box_vegetation.dbh.defaults <- function(beep.finished = "FALSE") util_beep_run(beep.finished, batz.db("plotopts.batz.plot.box_vegetation.dbh"))   # Batz_reference_db, tab pltop.box_vegetation.dbh
