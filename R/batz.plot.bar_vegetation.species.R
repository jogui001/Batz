#' Bar plot of tree and sapling species counted at each site
#'
#' Counts the tree species (\code{$vegetation.tree_tree1.species},
#' \code{$vegetation.tree_tree2.species}, \code{$vegetation.tree_tree3.species})
#' and sapling species (\code{$vegetation.sapling_species1},
#' \code{$vegetation.sapling_species2}, \code{$vegetation.sapling_species3})
#' in the \code{quad} tab of the Survey123 site-visit workbook made by
#' \code{\link{batz.prep_survey123.aru.list}}, and draws one panel for
#' saplings above one panel for trees: species on the X axis, number of each
#' species on the Y axis, one color per site (\code{$aru.name}), bars
#' stacked or side by side. Snags (\code{$vegetation.snag_snag1.dbh} ...
#' \code{snag3.dbh}) are counted as a "Snag" bar in the tree panel. One PNG
#' is saved.
#'
#' @param data (required) The quad tab: a data frame, the list returned by
#'   \code{\link{batz.prep_survey123.aru.list}} (its \code{$quad} is used),
#'   or the path to the merged workbook (\code{.xlsx}; sheet \code{quad}).
#'   Needs \code{$aru.name} and the species columns; \code{$project.name}
#'   when \code{project.name} is given.
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) Plot settings (the old argument name \code{plotopts}
#'   is still read, with a WARNING): \code{NULL} (default; built-in defaults),
#'   a data frame, or the path to a \code{.csv} or \code{.xlsx} file, laid
#'   out like \verb{pltop.bar_vegetation.species.csv}: columns
#'   \code{$category}, \code{$parameter}, \code{$default.value}, and
#'   optionally \code{$override.value} and \code{$notes}. A parameter left
#'   out uses the built-in default. See "Settings" in Details.
#'   Optional rows \code{plot.title.face}, \code{axis.title.face} and
#'   \code{legend.title.face} (\code{"plain"}, \code{"bold"}, \code{"italic"},
#'   \code{"bold.italic"}) set the title fonts; a missing row gives bold.
#'   \code{plot.zero} (the plotopts row or typed into the call), default
#'   \code{FALSE}: values of 0 (bars, tiles, cells) are not drawn; \code{TRUE}
#'   draws them. A 0 bar keeps its place (grouped / side-by-side bars do
#'   not move); it is only made invisible.
#'   \code{aes.plotopts} can also be the path to a settings .csv file, or to a
#'   pooled .xlsx workbook (e.g. from \code{\link{batz.generate_plotopts}} or
#'   Batz_reference_db): its tab \verb{pltop.bar_vegetation.species} is read.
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
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the PNG is
#'   saved in (created if needed). \code{NULL} = no PNG.
#'   A legend at the top or bottom that is wider than the saved image is
#'   wrapped over two or more lines, and the saved height grows by the
#'   extra legend height so the panels keep their size.
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Name of the
#'   \code{aes.plotopts} column read before \code{$default.value} (an old
#'   \code{$overide.value} column is still read).
#' @param bar (optional, default = \code{c("stacked", "grouped")}) \code{"stacked"} (default) or \code{"grouped"}. Stacked puts
#'   the sites' bars on top of each other; grouped puts them side by side,
#'   every site in the same place under every species. Where a site has
#'   none of that species its place stays empty; with \code{plot.zero = TRUE}
#'   (and \code{zero.show}) a short line in the site's color marks the 0.
#' @param DBH (optional, default = \code{TRUE}) Logical, default \code{TRUE}. TRUE prints the mean DBH
#'   (diameter at breast height) above each bar in the tree panel: of that
#'   species at all plotted sites (stacked bars) or at that site (grouped
#'   bars). See "DBH labels" in Details.
#' @param legend.position (optional, default = \code{c("right", "bottom", "left", "top")}) \code{"right"} (default), \code{"bottom"},
#'   \code{"left"}, \code{"top"} (or \code{"none"}). Where the legend goes.
#' @param site.colors (optional, default = \code{NULL}) Character vector, default \code{NULL}. Colors of the
#'   sites: one per site in \code{site.names} order (e.g.
#'   \code{c("black", "grey75")}) or \code{site=color} pairs (e.g.
#'   \code{"Falmouth1=black;Falmouth2=grey75"}). Default: shades of grey from
#'   black to light grey (two sites = black and grey75, as in the example).
#' @param site.names (optional, default = \code{NULL}) Character vector, default \code{NULL} (all sites,
#'   sorted). Sites (\code{$aru.name}) to plot, in legend order. Also
#'   accepts one string separated by ";" or ",".
#' @param size (optional, default = \code{c("page", "half page", "powerpoint", "half powerpoint")}) \code{"page"} (default), \code{"half page"},
#'   \code{"powerpoint"}, \code{"half powerpoint"}, or \code{"<width>x<height>"}
#'   in inches (e.g. \code{"8x5"}). PNG size, width x height: page 6 x 7,
#'   half page 6 x 4, powerpoint 12 x 6, half powerpoint 6 x 6.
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
#' @return Invisibly, a list: \code{$plot} (the ggplot), \code{$counts} (one
#'   row per panel, species and site: \code{$panel}, \code{$species},
#'   \code{$site}, \code{$count}), \code{$dbh.mean} (mean DBH per species,
#'   and per site for grouped bars; \code{NULL} when \code{DBH = FALSE}), \code{$settings} (the value used for
#'   every setting and where it came from: \code{"input"}, \code{"plotopts"}
#'   or \code{"default"}) and \code{$file} (the PNG, or \code{NA}).
#'
#' @details
#' \strong{Settings.} Every setting is taken, in this order, from:
#' \enumerate{
#'   \item the value typed into the function call in this R session
#'     (\code{site.names}, \code{site.colors}, \code{legend.position},
#'     \code{bar}, \code{size}, \code{DBH}, or any other setting by name in \code{...});
#'   \item \code{aes.plotopts}: \code{$override.value} (\code{aes.style}) when
#'     filled, else \code{$default.value};
#'   \item the built-in default (\code{batz.plot.bar_vegetation.species.defaults()}).
#' }
#' \code{aes.plotopts} can hold the five inputs above as \code{$parameter} rows
#' as well as these: \code{tree.columns}, \code{sapling.columns},
#' \code{snag.columns}, \code{snag.include} (TRUE/FALSE), \code{snag.label},
#' \code{site.column}, \code{species.titlecase} (TRUE/FALSE),
#' \code{dbh.units}, \code{units.column}, \code{dbh.digits},
#' \code{dbh.label.suffix}, \code{dbh.text.size}, \code{dbh.text.size.max},
#' \code{panel.order} ("sapling;tree"), \code{panel.title.sapling},
#' \code{panel.title.tree}, \code{xaxe.title}, \code{yaxe.title},
#' \code{legend.title}, \code{yaxe.max} (blank = from the data),
#' \code{xaxe.text.angle} ("auto" = 45 degrees when there are more than 8
#' species),
#' \code{bar.width}, \code{bar.outline.color}, \code{plot.zero},
#' \code{zero.show}, \code{zero.linewidth}, \code{strip.text.size},
#' \code{axis.title.size}, \code{axis.title.face}, \code{axis.text.size},
#' \code{legend.title.size}, \code{legend.title.face},
#' \code{legend.text.size}, \code{legend.key.size}, \code{ggsave.dpi}.
#' Lists are separated by ";".
#'
#' \strong{Zero values} (\code{plot.zero}, default \code{FALSE}). A site
#' with none of a species gets no visible bar: with \code{bar = "grouped"}
#' its place is kept (the other bars do not move) but left empty. With
#' \code{plot.zero = TRUE} the 0 is shown, as a short line in the site's
#' color when \code{zero.show} is TRUE. Set it in the call (e.g.
#' \code{plot.zero = TRUE}) or as a \code{plot.zero} row in
#' \code{aes.plotopts}.
#'
#' \strong{Counting.} Each filled species cell is one plant: a quadrant with
#' Maple as tree 1 and tree 3 adds 2 to Maple. Species names are trimmed
#' and, with \code{species.titlecase = TRUE}, written in title case so
#' "red spruce" and "Red Spruce" are counted together. With
#' \code{snag.include = TRUE} every filled snag DBH adds 1 to the
#' \code{snag.label} bar in the tree panel. Both panels show the same
#' species (alphabetical) and the same Y axis.
#'
#' \strong{DBH labels} (\code{DBH = TRUE}). Each tree's DBH is its
#' \code{$vegetation.tree_treeN.dbh.overall} (the DBH of all its trunks
#' combined, made by \code{\link{batz.prep_survey123.aru.list}}; worked out
#' from \code{$vegetation.tree_treeN.dbh} when there is no \code{.overall}
#' column), matched to the species in \code{$vegetation.tree_treeN.species};
#' snags use \code{$vegetation.snag_snagN.dbh.overall}. The mean is printed
#' above the bar with \code{dbh.digits} decimals, in \code{dbh.units}
#' (records in the other unit, from \code{$measurement.units}, are
#' converted). Bars with no DBH (all saplings, and trees with no DBH entered)
#' have no label. The Y axis gets a little extra room for the labels.
#' Label size: \code{dbh.text.size = "bar.width"} (default) sizes the labels
#' so the widest one is as wide as one bar (one site's bar when
#' \code{bar = "grouped"}), at the saved \code{size}, but no larger than
#' \code{dbh.text.size.max} (pt, default 10) and no smaller than 4 pt; a
#' number sets a fixed size in pt.
#' \code{$dbh.mean} in the result holds the values.
#'
#' \strong{File name.}
#' \verb{[<project.name>_]vegetation.species_<YYYYMMDDHHMMSS>.png}.
#'
#' @seealso \code{\link{batz.prep_survey123.aru.list}}
#'
#' @examples
#' \dontrun{
#' batz.plot.bar_vegetation.species("mergedsurvey123.xlsx", project.name = "Bristol NH")
#' batz.plot.bar_vegetation.species(m, project.name = "Falmouth",
#'                              site.names = c("Falmouth1", "Falmouth2"),
#'                              site.colors = c("black", "grey75"),
#'                              bar = "grouped", legend.position = "bottom",
#'                              size = "powerpoint")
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
#' @export
batz.plot.bar_vegetation.species <- function(data,
                                             aes.plotopts = batz.util_session.default("pltop", NULL),
                                             project.name = batz.util_session.default("project.name", ""),
                                             save.auto = TRUE,
                                             dir.save = getwd(),
                                             aes.style = "override.value",
                                             bar = c("stacked", "grouped"),
                                             DBH = TRUE,
                                             legend.position = c("right", "bottom", "left", "top"),
                                             site.colors = NULL,
                                             site.names = NULL,
                                             size = c("page", "half page", "powerpoint", "half powerpoint"),
                                             ...,
                                             beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  sv <- util_saver(save.auto, "batz.plot.bar_vegetation.species", plot = TRUE)   # TRUE save / FALSE / "print" / "generate <n>"
  FN <- "batz.plot.bar_vegetation.species"
  blank <- function(v) is.null(v) || length(v) == 0 || all(is.na(v)) || all(!nzchar(trimws(as.character(v))))
  split.list <- function(v) {
    if (blank(v)) return(character(0))
    x <- trimws(gsub('"', "", unlist(strsplit(as.character(v), "[;,]"))))
    x[nzchar(x)]
  }
  key <- function(v) tolower(trimws(as.character(v)))

  ## ---- settings: input > aes.plotopts > default ---------------------------------
  defs <- batz.plot.bar_vegetation.species.defaults()
  po <- NULL
  if (is.null(aes.plotopts)) aes.plotopts <- plotutil_aes_legacy(plotutil_dots(...), FN)   # old argument name plotopts
  aes.plotopts <- plotutil_read_plotopts(aes.plotopts, "batz.plot.bar_vegetation.species")   # data frame, settings .csv path or pooled .xlsx path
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
  if (!missing(site.colors)) inputs$site.colors <- site.colors
  if (!missing(legend.position)) inputs$legend.position <- legend.position
  if (!missing(bar)) inputs$bar <- bar
  if (!missing(DBH)) inputs$DBH <- as.character(DBH)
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

  ## ---- counts ------------------------------------------------------------------
  titlecase <- function(x) gsub("(^|\\s)(\\w)", "\\1\\U\\2", tolower(x), perl = TRUE)
  clean <- function(x) {
    x <- gsub("\\s+", " ", trimws(as.character(x)))
    x[is.na(x) | !nzchar(x)] <- NA
    if (flag("species.titlecase")) x <- titlecase(x)
    x
  }
  long <- function(cols, panel) {
    cols <- tolower(split.list(cols))
    have <- intersect(cols, names(data))
    if (length(setdiff(cols, have))) cat(sprintf("NOTE: %s - column(s) not in data: %s\n", FN, paste(setdiff(cols, have), collapse = ", ")))
    do.call(rbind, lapply(have, function(cl) {
      sp <- clean(data[[cl]]); ok <- !is.na(sp)
      if (!any(ok)) return(NULL)
      data.frame(panel = panel, species = sp[ok], site = data$.site[ok], stringsAsFactors = FALSE)
    }))
  }
  recs <- rbind(long(setting("tree.columns"), "tree"), long(setting("sapling.columns"), "sapling"))
  if (flag("snag.include")) {
    sc <- intersect(tolower(split.list(setting("snag.columns"))), names(data))
    for (cl in sc) {
      ok <- !is.na(data[[cl]]) & nzchar(trimws(as.character(data[[cl]])))
      if (any(ok)) recs <- rbind(recs, data.frame(panel = "tree", species = setting("snag.label"),
                                                  site = data$.site[ok], stringsAsFactors = FALSE))
    }
  }
  if (is.null(recs) || nrow(recs) == 0) stop(FN, ": no species found in the tree / sapling columns for these sites.", call. = FALSE)
  counts <- stats::aggregate(list(count = rep(1L, nrow(recs))), by = recs[c("panel", "species", "site")], FUN = sum)
  panels <- key(split.list(setting("panel.order")))
  panels <- c(panels[panels %in% c("sapling", "tree")], setdiff(c("sapling", "tree"), panels))
  titles <- c(sapling = setting("panel.title.sapling"), tree = setting("panel.title.tree"))
  spp <- sort(unique(counts$species))
  counts <- counts[order(match(counts$panel, panels), counts$species, match(counts$site, sites)), ]
  rownames(counts) <- NULL

  ## ---- mean DBH of each tree species (and snags) --------------------------------
  dbh.mean <- NULL
  if (flag("DBH")) {
    dbh.units <- key(setting("dbh.units"))
    ucol <- tolower(setting("units.column"))
    ru <- if (ucol %in% names(data)) key(data[[ucol]]) else rep(NA_character_, nrow(data))
    ru[!ru %in% c("in", "cm")] <- dbh.units
    fac <- ifelse(ru == dbh.units, 1, if (dbh.units == "in") 1 / 2.54 else 2.54)
    dbh.of <- function(cl) {                       # .overall column, else worked out from "a;b;c"
      ov <- paste0(cl, ".overall")
      v <- if (ov %in% names(data)) suppressWarnings(as.numeric(as.character(data[[ov]])))
           else if (cl %in% names(data)) vapply(as.character(data[[cl]]), function(x) {
             n <- suppressWarnings(as.numeric(trimws(strsplit(x, ";", fixed = TRUE)[[1]]))); n <- n[!is.na(n)]
             if (length(n)) sqrt(sum(n^2)) else NA_real_ }, numeric(1), USE.NAMES = FALSE)
           else rep(NA_real_, nrow(data))
      v * fac
    }
    dr <- list()
    for (cl in intersect(tolower(split.list(setting("tree.columns"))), names(data))) {
      sp <- clean(data[[cl]]); v <- dbh.of(sub("\\.species$", ".dbh", cl)); ok <- !is.na(sp) & !is.na(v)
      if (any(ok)) dr[[length(dr) + 1]] <- data.frame(species = sp[ok], site = data$.site[ok], dbh = v[ok], stringsAsFactors = FALSE)
    }
    if (flag("snag.include")) for (cl in intersect(tolower(split.list(setting("snag.columns"))), names(data))) {
      v <- dbh.of(cl); ok <- !is.na(v)
      if (any(ok)) dr[[length(dr) + 1]] <- data.frame(species = setting("snag.label"), site = data$.site[ok], dbh = v[ok], stringsAsFactors = FALSE)
    }
    if (length(dr)) {
      dr <- do.call(rbind, dr)
      by <- if (key(setting("bar")) == "grouped") dr[c("species", "site")] else dr["species"]
      dbh.mean <- stats::aggregate(dr["dbh"], by = by, FUN = mean)
      names(dbh.mean)[names(dbh.mean) == "dbh"] <- "dbh.mean"
      dbh.mean$dbh.mean <- round(dbh.mean$dbh.mean, num("dbh.digits"))
    } else cat(sprintf("NOTE: %s - DBH = TRUE but no tree / snag DBH values found - no DBH labels.\n", FN))
  }

  ## ---- colors ------------------------------------------------------------------
  cols.in <- split.list(setting("site.colors"))
  if (length(cols.in) && all(grepl("=", cols.in))) {
    cmap <- stats::setNames(trimws(sub("^[^=]*=", "", cols.in)), key(sub("=.*$", "", cols.in)))
    fills <- unname(cmap[key(sites)])
  } else fills <- cols.in[seq_along(sites)]
  no.col <- is.na(fills) | !nzchar(fills)
  if (any(no.col)) {
    if (length(cols.in)) cat(sprintf("NOTE: %s - no color given for: %s - grey used.\n", FN, paste(sites[no.col], collapse = ", ")))
    fills[no.col] <- grDevices::gray.colors(length(sites), start = 0, end = 0.75)[no.col]
  }
  names(fills) <- sites

  ## ---- plot --------------------------------------------------------------------
  legend.position <- pick1("legend.position", c("right", "bottom", "left", "top", "none"))
  bar <- pick1("bar", c("stacked", "grouped"))
  sz <- key(setting("size"))
  sizes <- list(page = c(6, 7), `half page` = c(6, 4), powerpoint = c(12, 6), `half powerpoint` = c(6, 6))
  wh <- if (sz %in% names(sizes)) sizes[[sz]] else suppressWarnings(as.numeric(strsplit(sz, "x", fixed = TRUE)[[1]]))
  if (length(wh) != 2 || any(is.na(wh)) || any(wh <= 0))
    stop(FN, ': size = "', sz, '" - use "page", "half page", "powerpoint", "half powerpoint" or "<width>x<height>" (inches).', call. = FALSE)

  pd <- counts
  if (bar == "grouped") {        # every site gets its place under every species; 0 where it was not found
    grid <- expand.grid(panel = panels, species = spp, site = sites, stringsAsFactors = FALSE)
    pd <- merge(grid, counts, all.x = TRUE)
    pd$count[is.na(pd$count)] <- 0L
  }
  pd$panel <- factor(titles[pd$panel], levels = titles[panels])
  pd$species <- factor(pd$species, levels = spp)
  pd$site <- factor(pd$site, levels = sites)
  tot <- stats::aggregate(pd["count"], by = pd[c("panel", "species")], FUN = sum)
  ymax.data <- if (bar == "stacked") max(tot$count) else max(pd$count)
  if (!is.null(dbh.mean)) ymax.data <- ymax.data * 1.12           # room for the DBH labels
  ymax <- suppressWarnings(as.numeric(setting("yaxe.max")))
  if (is.na(ymax)) ymax <- max(pretty(c(0, ymax.data), n = 3))
  brks <- pretty(c(0, ymax), n = 3); brks <- brks[brks <= ymax]
  bw <- num("bar.width")
  pos <- if (bar == "stacked") ggplot2::position_stack(reverse = TRUE) else ggplot2::position_dodge(width = bw)
  outline <- setting("bar.outline.color")

  ## plot.zero = FALSE: 0 bars are kept (bar positions unchanged) but drawn fully transparent, with no outline
  hide0 <- !plotutil_plot_zero(setting("plot.zero")) & pd$count == 0
  pd$.alpha <- ifelse(hide0, 0, 1)
  pd$.outline <- if (blank(outline) || key(outline) == "none") NA_character_ else ifelse(hide0, NA_character_, outline)
  g <- ggplot2::ggplot(pd, ggplot2::aes(x = species, y = count, fill = site)) +
    ggplot2::geom_col(ggplot2::aes(alpha = .alpha, colour = .outline), position = pos, width = bw) +
    ggplot2::scale_alpha_identity() + ggplot2::scale_colour_identity() +
    ggplot2::facet_wrap(~panel, ncol = 1, drop = FALSE) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_y_continuous(breaks = brks, limits = c(0, ymax), expand = ggplot2::expansion(mult = c(0.05, 0.05))) +
    ggplot2::scale_fill_manual(values = fills, breaks = sites, drop = FALSE,
                               name = if (blank(setting("legend.title"))) NULL else setting("legend.title")) +
    ggplot2::labs(x = setting("xaxe.title"), y = setting("yaxe.title")) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(size = num("strip.text.size")),
                   axis.title = ggplot2::element_text(size = num("axis.title.size"), face = plotutil_face(setting("axis.title.face"))),
                   axis.text = ggplot2::element_text(size = num("axis.text.size")),
                   legend.text = ggplot2::element_text(size = num("legend.text.size")),
                   legend.title = ggplot2::element_text(size = num("legend.title.size"), face = plotutil_face(setting("legend.title.face"))),
                   legend.key.size = ggplot2::unit(num("legend.key.size"), "lines"),
                   legend.position = legend.position)
  if (bar == "grouped" && flag("zero.show") && plotutil_plot_zero(setting("plot.zero")) && any(pd$count == 0)) {
    z <- pd[pd$count == 0, , drop = FALSE]
    n.s <- length(sites); i <- as.integer(z$site)
    z$x <- as.integer(z$species) + (i - (n.s + 1) / 2) * bw / n.s
    z$x0 <- z$x - bw / n.s / 2 * 0.9; z$x1 <- z$x + bw / n.s / 2 * 0.9
    z$.col <- unname(fills[as.character(z$site)])
    g <- g + ggplot2::geom_segment(data = z, ggplot2::aes(x = x0, xend = x1, y = 0, yend = 0, colour = .col),
                                   linewidth = num("zero.linewidth"), inherit.aes = FALSE, show.legend = FALSE)
  }
  if (!is.null(dbh.mean)) {                      # mean DBH printed above the tree-panel bars
    lab <- dbh.mean
    lab$panel <- factor(titles["tree"], levels = titles[panels])
    fmt <- function(v) paste0(formatC(v, format = "f", digits = num("dbh.digits")), setting("dbh.label.suffix"))
    if (bar == "stacked") {
      top <- tot[tot$panel == titles["tree"], c("species", "count")]
      lab$y <- top$count[match(lab$species, as.character(top$species))]
      lab$x <- match(lab$species, spp)
    } else {
      cc <- pd[pd$panel == titles["tree"], ]
      lab$y <- cc$count[match(paste(lab$species, lab$site), paste(cc$species, cc$site))]
      n.s <- length(sites)
      lab$x <- match(lab$species, spp) + (match(lab$site, sites) - (n.s + 1) / 2) * bw / n.s
    }
    lab <- lab[!is.na(lab$y) & !is.na(lab$x), , drop = FALSE]
    lab$label <- fmt(lab$dbh.mean)
    g <- g + ggplot2::geom_text(data = lab, ggplot2::aes(x = x, y = y, label = label), inherit.aes = FALSE,
                                vjust = -0.4, size = 3)
    lab.layer <- length(g$layers)
    lab.bw <- if (bar == "grouped") bw / length(sites) else bw          # one bar, in X-axis units
  }
  ang <- key(setting("xaxe.text.angle"))
  ang <- if (ang == "auto") (if (length(spp) > 8) 45 else 0) else suppressWarnings(as.numeric(ang))
  if (is.na(ang)) stop(FN, ': xaxe.text.angle must be "auto" or a number.', call. = FALSE)
  if (ang != 0) g <- g + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = ang, hjust = 1, vjust = 1))
  if (legend.position %in% c("top", "bottom")) g <- g + ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1))
  if (!is.null(dbh.mean) && nrow(lab) > 0) {     # DBH label size: "bar.width" = as wide as one bar; a number = that size (pt)
    ts <- key(setting("dbh.text.size"))
    if (ts %in% c("bar.width", "auto", "")) {
      g <- plotutil_label_fit(g, lab.layer, lab$label, length(spp), lab.bw, wh[1], wh[2],
                              max.pt = num("dbh.text.size.max"))
    } else {
      g$layers[[lab.layer]]$aes_params$size <- num("dbh.text.size") / ggplot2::.pt
    }
  }

  g <- g + plotutil_text_theme(setting)                      # text sizes / faces (call, plotopts)
  g <- plotutil_check_overlap(g)   # axis labels that would overlap are left out (guide_axis(check.overlap = TRUE))
  file <- NA_character_
  if (!is.null(dir.save)) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    cl <- function(x) gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(x)))
    file <- file.path(dir.save, paste0(if (!blank(project.name)) paste0(cl(project.name), "_"), "vegetation.species_",
                                       format(Sys.time(), "%Y%m%d%H%M%S"), ".png"))
    k <- 1; base <- sub("\\.png$", "", file)
    while (sv$save && file.exists(file)) { k <- k + 1; file <- paste0(base, "_", k, ".png") }   # same second
    sv$out(g, file, function(.f) plotutil_ggsave(.f, g, width = wh[1], height = wh[2], units = "in", dpi = num("ggsave.dpi"), bg = "white"))
  }

  used <- c("site.names", "site.colors", "legend.position", "bar", "size", "DBH", defs$parameter)
  used <- unique(used[used %in% names(source.of)])
  settings <- data.frame(parameter = used,
                         value = vapply(used, function(p) paste(setting(p), collapse = ";"), character(1)),
                         source = unlist(source.of[used]), row.names = NULL, stringsAsFactors = FALSE)
  invisible(list(plot = g, counts = counts, dbh.mean = dbh.mean, settings = settings, file = file))
  })
}


#' Built-in plot settings of batz.plot.bar_vegetation.species()
#'
#' The settings used when neither the function call nor \code{aes.plotopts}
#' gives a value. They are kept in Batz_reference_db (tab \code{pltop.bar_vegetation.species}) and
#' carried by the package (\code{\link{batz.util_refdb.sync}}). Write it out as a starting \code{aes.plotopts} file with
#' \code{write.csv(batz.plot.bar_vegetation.species.defaults(),
#' "pltop.bar_vegetation.species.csv", row.names = FALSE)}.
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
batz.plot.bar_vegetation.species.defaults <- function(beep.finished = "FALSE") util_beep_run(beep.finished, batz.db("plotopts.batz.plot.bar_vegetation.species"))   # Batz_reference_db, tab pltop.bar_vegetation.species
