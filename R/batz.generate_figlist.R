#' Excel template of every fig.list heading, with descriptions
#'
#' Writes one Excel workbook with the tabs \code{data} (the fig.list),
#' \code{descriptions}, \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}) and
#' \code{log} (everything the function printed, then its own log rows):
#' \describe{
#'   \item{\code{data} (the fig.list)}{Every fig.list heading used by the Batz plot
#'     functions, as columns in the same order for every plot type, with one
#'     starter row per plot function (\code{$plot = FALSE},
#'     \code{$plot.type} filled in). A
#'     heading that plot type does not use holds \code{"NA"}; a required
#'     heading holds an example entry, ready to edit; an optional heading
#'     holds \code{"optional_"} followed by an example (e.g.
#'     \code{"optional_2026-04-03"}). Fill in the rows you need and delete
#'     the others; each plot function only plots rows of its own
#'     \code{$plot.type}, and treats \code{"NA"} cells as blank.}
#'   \item{\code{descriptions}}{One row per heading: \code{$header},
#'     \code{$required.in} and \code{$optional.in} (the plot functions that
#'     need or can use it) and \code{$description}.}
#' }
#' The headings and descriptions are read from the installed Batz functions
#' and their help pages when the function runs, so the workbook always
#' matches the installed version.
#'
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. First part of the file
#'   name. Blank = no project part.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the workbook is
#'   saved in (created if needed). \code{NULL} = no file.
#' @param functions (optional, default = \code{""}) Character, default \code{""} (or \code{NULL}): every
#'   Batz plot function (\code{batz.plot.*}). Plot functions to include, one
#'   row each. \code{"batz."} or \code{"batz.plot."} may be left out (e.g.
#'   \code{"plot.bar_activity.site"} or \code{"bar_activity.site"}); case
#'   and spaces are ignored, and a name that is part of exactly one plot
#'   function name is read as that function (NOTE). Plot functions that take
#'   no fig.list get no row (NOTE).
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
#' @return Invisibly, a list: \code{$fig.list} (the template data frame),
#'   \code{$descriptions} (data frame: \code{$header}, \code{$required.in},
#'   \code{$optional.in}, \code{$description}) and \code{$file} (the
#'   workbook, or \code{NA}).
#'
#' @details
#' \strong{Headings.} For each function, the required and optional fig.list
#' headings are the ones the function checks for, plus \code{$plot}. They
#' are in the order of the \code{FIGLIST_all} tab of Batz_reference_db,
#' grouped by what they set: \code{$plot}, \code{$plot.type},
#' \code{$plot.name}; the data plotted (sites, groups, species, dates,
#' pooling); facets; data columns and time of night; X axis; Y axis;
#' secondary Y axis; legend and colour bins. Headings not in that tab come
#' last.
#'
#' \strong{$plot and example entries.} Every starter row has
#' \code{$plot = FALSE}: a model row for each plot type, with an example
#' entry in each heading that plot type uses (from the first row of that
#' plot type in the \code{FIGLIST_all} tab of Batz_reference_db): as it is
#' for a required heading, after \code{"optional_"} for an optional one
#' (\code{"optional_"} alone when there is no example), and
#' \code{"NA"} in the headings it does not use. The plot functions read
#' \code{"NA"} and \code{"optional..."} cells as blank, so an optional
#' heading left as it is uses its plotopts / default value; replace the
#' whole cell to set it. Copy it, set \code{$plot} to \code{TRUE} (or 1) and
#' fill it in; the plot functions only plot rows with \code{$plot} TRUE or
#' 1, so finished rows can be set to \code{FALSE} to redo just a few
#' plots. Besides these, a fig.list row can hold a column for
#' any plotopts setting of that function (e.g. \code{legend.position}),
#' which is used for that row before plotopts; those columns are not listed
#' here.
#'
#' \strong{Descriptions.} Taken from the "fig.list columns" part of each
#' function's help page (for a heading that is also a function argument,
#' such as \code{bin.colors}, from that argument's description). When the functions describe a heading differently,
#' each description is given, starting with the function name.
#'
#' \strong{File name.}
#' \verb{[<project.name>_]fig.list_template_<YYYYMMDDHHMMSS>.xlsx}.
#'
#' @seealso \code{\link{batz.generate_plotopts}}
#'
#' @examples
#' \dontrun{
#' f <- batz.generate_figlist(dir.save = "C:/data/figures")
#' f$descriptions
#' }
#' @export
batz.generate_figlist <- function(project.name = batz.util_session.default("project.name", ""),
                                  save.auto = TRUE,
                                  dir.save = getwd(),
                                  functions = "",
                                  beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  sv <- util_saver(save.auto, "batz.generate_figlist")   # TRUE save / FALSE / "print" / "generate <n>"
  FN <- "batz.generate_figlist"
  functions <- plotutil_match_functions(functions, plotutil_all_plots(), FN)   # "" = every plot function
  ns <- asNamespace("Batz")
  no.fl <- functions[!vapply(functions, function(f) "fig.list" %in% names(formals(get(f, envir = ns))), logical(1))]
  if (length(no.fl)) cat(sprintf("NOTE: %s - no fig.list argument, no row: %s\n", FN, paste(no.fl, collapse = ", ")))
  functions <- setdiff(functions, no.fl)
  if (!length(functions)) stop(FN, ": none of the functions take a fig.list.", call. = FALSE)
  ## settings that heatmap2 reads from fig.list besides its checked headings
  EXTRA.OPTIONAL <- list(batz.plot.heatmap_activity.species = c("date.format", "date.interval", "xaxe.interval", "xaxe.title", "yaxe.title", "facet.label",
                                                         "plot.dimensions", "plot.zero"))

  ## ---- headings each function checks for (read from the function itself) -------
  find.assign <- function(expr, name) {
    out <- NULL
    walk <- function(e) {
      if (!is.null(out) || !is.call(e)) return()
      if (identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(name))) {
        out <<- tryCatch(eval(e[[3]], baseenv()), error = function(err) NULL); return() }
      for (a in as.list(e)[-1]) if (!missing(a)) walk(a)
    }
    walk(expr); as.character(out)
  }
  heads <- lapply(functions, function(f) {
    b <- body(get(f, envir = ns))
    req <- find.assign(b, "FIG.LIST.REQUIRED")
    opt <- c(find.assign(b, "FIG.LIST.OPTIONAL"), if (f == "batz.plot.heatmap_activity.species") find.assign(b, "arg.names"),
             EXTRA.OPTIONAL[[f]])
    list(required = unique(req), optional = setdiff(unique(opt), req))
  })
  names(heads) <- functions

  ## ---- descriptions from the help pages ("fig.list columns" items) ------------
  rd.db <- tryCatch(tools::Rd_db("Batz"), error = function(e) list())
  rd.text <- function(x) paste(unlist(lapply(x, function(e) if (is.list(e)) rd.text(e) else as.character(e))), collapse = "")
  descs <- lapply(functions, function(f) {
    rd <- rd.db[[paste0(f, ".Rd")]]
    if (is.null(rd)) return(list())
    items <- list()
    walk <- function(x) {
      if (!is.list(x)) return()
      if (identical(attr(x, "Rd_tag"), "\\item") && length(x) == 2) {
        nm <- regmatches(rd.text(x[[1]]), gregexpr("\\$[A-Za-z0-9._]+", rd.text(x[[1]])))[[1]]
        d <- gsub("\\s+", " ", trimws(rd.text(x[[2]])))
        for (n in sub("^\\$", "", nm)) if (is.null(items[[n]])) items[[n]] <<- d
      }
      for (e in x) walk(e)
    }
    for (sec in rd) if (attr(sec, "Rd_tag") %in% c("\\details", "\\section")) walk(sec)
    ## a heading that is also a function argument (e.g. heatmap2's bin.colors): its argument text
    for (sec in rd) if (identical(attr(sec, "Rd_tag"), "\\arguments")) for (x in sec)
      if (identical(attr(x, "Rd_tag"), "\\item") && length(x) == 2) {
        n <- trimws(rd.text(x[[1]]))
        if (is.null(items[[n]])) items[[n]] <- gsub("\\s+", " ", trimws(rd.text(x[[2]])))
      }
    items
  })
  names(descs) <- functions

  ## ---- heading order and tables ----------------------------------------------
  all.h <- unique(c("plot", "plot.type", "plot.name", unlist(lapply(heads, function(h) c(h$required, h$optional)))))
  ## heading order: the FIGLIST_all tab of Batz_reference_db (grouped by what they set); others after
  ord <- tryCatch(names(batz.db("figlist.all")), error = function(e) NULL)
  if (length(ord)) all.h <- c(intersect(ord, all.h), setdiff(all.h, ord))
  ptype <- vapply(functions, function(f) {
    b <- body(get(f, envir = ns)); v <- find.assign(b, "PLOT.TYPE")
    if (length(v)) v[1] else sub("^batz\\.plot\\.", "", f)            # $plot.type = function name without batz.plot.
  }, character(1))
  fl <- as.data.frame(matrix("", nrow = length(functions), ncol = length(all.h), dimnames = list(NULL, all.h)),
                      stringsAsFactors = FALSE, check.names = FALSE)
  fl$plot.type <- unname(ptype)
  fl$plot <- "FALSE"                                   # model rows: copy one, set $plot = TRUE, fill it in
  ## example entries: the first row of that plot type in Batz_reference_db FIGLIST_all
  ## (2026-11-30, per Josh) required heading = the example; optional heading =
  ## "optional_<example>" (e.g. "optional_2026-04-03"); heading not used = "NA"
  ex <- tryCatch(batz.db("figlist.all"), error = function(e) NULL)
  ## examples for headings with none in FIGLIST_all yet
  EXAMPLE.FALLBACK <- c(plot.group = "aru.label", plot.pool = "dodge", plot.set_label = "TRUE", plot.set_color = "#1b9e77;#d95f02;#7570b3",
                        plot.set_label.header = "aru.site", plot.set_border = "Net A;Net D", plot.set_border.header = "aru.label")
  for (i in seq_along(functions)) {
    req <- heads[[functions[i]]]$required; opt <- heads[[functions[i]]]$optional
    used <- c(req, opt)
    fl[i, !names(fl) %in% c("plot", "plot.type", used)] <- "NA"
    e <- if (!is.null(ex) && "plot.type" %in% names(ex)) ex[trimws(ex$plot.type) == fl$plot.type[i], , drop = FALSE] else NULL
    for (h in setdiff(used, c("plot", "plot.type"))) {
      v <- if (!is.null(e) && nrow(e) && h %in% names(e)) trimws(as.character(e[[h]][1])) else NA_character_
      if (is.na(v) || !nzchar(v) || toupper(v) == "NA") v <- if (h %in% names(EXAMPLE.FALLBACK)) EXAMPLE.FALLBACK[[h]] else ""
      fl[i, h] <- if (h %in% opt) paste0("optional_", v) else v
    }
  }

  short <- function(f) sub("^batz\\.", "", f)
  desc <- do.call(rbind, lapply(all.h, function(h) {
    req <- functions[vapply(heads, function(x) h %in% x$required, logical(1))]
    opt <- functions[vapply(heads, function(x) h %in% x$optional, logical(1))]
    d <- unlist(lapply(c(req, opt), function(f) descs[[f]][[h]]))
    names(d) <- unlist(lapply(c(req, opt), function(f) if (!is.null(descs[[f]][[h]])) f))
    d.txt <- if (!length(d)) "" else if (length(unique(d)) == 1) unique(d)[1] else
      paste0(short(names(d)), ": ", d, collapse = "\n")
    if (h == "plot") { opt <- functions; d.txt <- paste("TRUE or 1 = plot this row; FALSE, any other entry or blank = skip it.",
                                                        "Lets a few rows of a long fig.list be redone, and keeps model rows (FALSE) for copying.",
                                                        "No $plot column = every row is plotted.") }
    data.frame(header = h, required.in = paste(req, collapse = "; "), optional.in = paste(opt, collapse = "; "),
               description = d.txt, stringsAsFactors = FALSE)
  }))
  rownames(desc) <- NULL

  ## ---- write ------------------------------------------------------------------
  file <- NA_character_
  if (!is.null(dir.save)) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    pj <- if (!is.null(project.name) && nzchar(trimws(project.name)))
      paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(project.name))), "_") else ""
    file <- file.path(dir.save, paste0(pj, "fig.list_template_", format(Sys.time(), "%Y%m%d%H%M%S"), ".xlsx"))
    wb <- openxlsx::createWorkbook()
    bold <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "bottom")
    wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
    openxlsx::addWorksheet(wb, "data")                         # the fig.list
    openxlsx::writeData(wb, "data", fl, headerStyle = bold)
    openxlsx::setColWidths(wb, "data", seq_along(all.h), widths = pmax(12, nchar(all.h) + 3))
    openxlsx::freezePane(wb, "data", firstRow = TRUE)
    openxlsx::addWorksheet(wb, "descriptions")
    openxlsx::writeData(wb, "descriptions", desc, headerStyle = bold)
    openxlsx::setColWidths(wb, "descriptions", 1:4, widths = c(20, 34, 34, 100))
    openxlsx::addStyle(wb, "descriptions", wrap, rows = 2:(nrow(desc) + 1), cols = 1:4, gridExpand = TRUE)
    openxlsx::freezePane(wb, "descriptions", firstRow = TRUE)
    tabs <- sv$std(list(data = fl, descriptions = desc))          # + function.inputs, log
    util_save_setting_tab(wb, tabs)
    file <- sv$out(tabs, file, function(.f) openxlsx::saveWorkbook(wb, .f, overwrite = TRUE))
  }
  cat(sprintf("%d fig.list heading(s) from %d plot function(s).\n", length(all.h), length(functions)))
  invisible(list(fig.list = fl, descriptions = desc, file = file))
  })
}
