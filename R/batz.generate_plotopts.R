#' Generate project settings ("plotopts") files for Batz plot functions
#'
#' Writes the built-in settings of each requested function to project
#' files: one CSV per function, named after the function's settings tab in
#' Batz_reference_db,
#' \verb{<project.name>_pltop.<function name without batz.plot.>.csv}
#' (e.g. \verb{acme_pltop.heatmap_aru.time.csv}), and/or one pooled Excel
#' workbook, \verb{<project.name>_pltop.pooled.xlsx}, with one
#' \verb{pltop.<function name without batz.plot.>} tab per function (these keep their names; there is no \code{data} tab),
#' then \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}) and
#' \code{log} (everything the function printed, then its own log rows). Besides
#' the plot functions, this covers \code{\link{batz.generate_appendix.aru}}
#' (\verb{pltop.generate_appendix.aru}: captions, text settings, footnotes,
#' \code{service.events}, \code{sm4.data}), which reads the pooled workbook
#' (with its \verb{pltop.bullseye_clutter.mic} and \verb{pltop.heatmap_aru.time}
#' tabs) through its \code{aes.plotopts} argument.
#' It also covers \code{\link{batz.generate_appendix.capture}}
#' (\verb{pltop.generate_appendix.capture}) and \code{\link{batz.generate_appendix.batphoto}}
#' (\verb{pltop.appendix.batphoto}).
#' The \code{$override.value} column is named after the project
#' (\code{project.name}). Edit that column of the copy to customise a
#' project's plots, then pass the file as the function's
#' \code{aes.plotopts} with \code{aes.style = <project.name>} (the column
#' read before \code{$default.value}). Every plot function takes
#' \code{aes.plotopts} as a data frame, the path to its CSV, or the path to
#' the pooled workbook (it reads its own \verb{pltop.*} tab).
#'
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{"new project"}) Character, default \code{"new project"}. Leading part
#'   of each output file name, and the name of the column that holds the
#'   project's own settings (written as \code{$override.value} in the
#'   built-in table). \code{""}: the column keeps the name
#'   \code{override.value} and the files are named
#'   \verb{pltop.<function name without batz.plot.>.csv} and
#'   \verb{pltop.pooled.xlsx}.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Directory the settings files are written to (created if
#'   missing). Default \code{getwd()}.
#' @param file.format (optional, default = \code{c("csv", "xlsx")}) Character, default \code{c("csv", "xlsx")}: which
#'   files to write. \code{"csv"}: one CSV per function. \code{"xlsx"}: one
#'   pooled workbook with a tab per function. Both: both.
#' @param functions (optional, default = \code{""}) Character, default \code{""} (or \code{NULL}): every
#'   Batz plot function (\code{batz.plot.*}) and every other function with
#'   built-in settings (\code{batz.generate_appendix.aru},
#'   \code{batz.generate_appendix.capture},
#'   \code{batz.generate_appendix.batphoto}). Functions to
#'   write settings for. \code{"batz."} or \code{"batz.plot."} may be left out
#'   (e.g. \code{"plot.bar_activity.site"} or \code{"bar_activity.site"});
#'   case and spaces are ignored, and a name that is part of exactly one plot
#'   function name is read as that function (NOTE).
#' @param strip.special.plotopts (optional, default = \code{FALSE}) Logical, default \code{FALSE}. \code{FALSE}
#'   keeps every character (e.g. an axis label with a degree sign).
#'   \code{TRUE} simplifies accented letters (e.g. e-acute to \code{"e"}) and
#'   removes other non-ASCII characters in the copy.
#' @param ... (optional) Not used. The old argument name \code{generate.files} is still
#'   read as \code{functions}; any other argument stops with an error.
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
#' \strong{Source.} The settings come from Batz_reference_db, the one master
#' copy of the Batz tables: its \code{pltop.*} tabs, listed in the
#' \code{database.names} tab as \code{plotopts.<function name>}. The package
#' carries a copy of them (\code{\link{batz.util_refdb.sync}}), so the file
#' written matches the installed version. They are the same settings each
#' plot function uses when no \code{aes.plotopts} is given (for
#' \code{batz.generate_appendix.aru} too).
#'
#' \strong{Copy.} Every column is written as text, as stored; no settings
#' are added, removed or computed. Only the \code{$override.value} header is
#' renamed to \code{project.name} (kept when \code{project.name = ""}). With \code{strip.special.plotopts = TRUE},
#' special characters are simplified or removed first. A name in
#' \code{functions} that matches no plot function, matches several, or
#' has no built-in settings stops the function with an error that lists
#' the recognised names.
#'
#' \strong{Pooled workbook.} One tab per function, in the order of
#' \code{functions}, named as the Batz_reference_db tab (at most 31
#' characters). Bold header row, frozen; column widths fitted. The cells are
#' the same text as in the CSVs.
#'
#' @return Invisibly, a character vector of the file names written (names
#'   only, not full paths): the CSVs in the order of \code{functions},
#'   then the pooled workbook. Each saved file name is printed.
#'
#' @examples
#' \dontrun{
#' # Settings files for every plot function, into a project sub-folder
#' batz.generate_plotopts(project.name = "acme.wetlands.2026", dir.save = "acme_project")
#' # then, e.g.:
#' # batz.plot.heatmap_aru.time(data = data, fig.list = fig.list,
#' #   aes.plotopts = read.csv("acme_project/acme.wetlands.2026_pltop.heatmap_aru.time.csv",
#' #                           check.names = FALSE),
#' #   aes.style = "acme.wetlands.2026")
#'
#' # Pooled workbook only, then any plot function reads its own tab
#' batz.generate_plotopts(project.name = "acme.wetlands.2026", file.format = "xlsx",
#'                        dir.save = "acme_project")
#' # batz.plot.heatmap_aru.time(data = data, fig.list = fig.list,
#' #   aes.plotopts = "acme_project/acme.wetlands.2026_pltop.pooled.xlsx",
#' #   aes.style = "acme.wetlands.2026")
#'
#' # One function only
#' batz.generate_plotopts(functions = "bullseye_clutter.mic",
#'                        project.name = "acme.wetlands.2026")
#'
#' # The ARU appendix settings: edit the acme.wetlands.2026 column, then pass the file
#' batz.generate_plotopts(functions = "generate_appendix.aru", project.name = "acme.wetlands.2026",
#'                        file.format = "csv", dir.save = "acme_project")
#' # batz.generate_appendix.aru(data, project.name = "acme.wetlands.2026",
#' #   pltop = "acme_project/acme.wetlands.2026_pltop.generate_appendix.aru.csv")
#' }
#'
#' @seealso \code{\link{batz.util_refdb.sync}}, \code{\link{batz.generate_figlist}}
#'
#' @export
batz.generate_plotopts <- function(project.name = batz.util_session.default("project.name", "new project"),
                                   save.auto = TRUE,
                                   dir.save = getwd(),
                                   file.format = c("csv", "xlsx"),
                                   functions = "",
                                   strip.special.plotopts = FALSE,
                                   ...,
                                   beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  sv <- util_saver(save.auto, "batz.generate_plotopts")   # TRUE save / FALSE / "print" / "generate <n>"
  FN <- "batz.generate_plotopts"
  dots <- list(...)
  if ("generate.files" %in% names(dots)) {                 # old name of functions
    cat("WARNING: ", FN, " - argument 'generate.files' has been renamed functions",
        if (missing(functions)) " - used as functions" else " - ignored, functions used", ".\n", sep = "")
    if (missing(functions)) functions <- dots$generate.files
    dots$generate.files <- NULL
  }
  if (length(dots)) stop(FN, ": unknown argument(s): ", paste(names(dots), collapse = ", "), call. = FALSE)
  db <- get0(".batz.db", envir = asNamespace("Batz"), inherits = FALSE)
  known <- sub("^plotopts\\.", "", grep("^plotopts\\.", names(db), value = TRUE))
  ## every batz.plot function, plus the other exported functions with built-in
  ## settings (batz.generate_appendix.aru, 2026-12-08)
  candidates <- sort(unique(c(plotutil_all_plots(), intersect(known, getNamespaceExports("Batz")))))
  was <- c("aru.appendix" = "batz.generate_appendix.aru", "capture.appendix" = "batz.generate_appendix.capture")   # renamed 2026-12-27
  if (is.character(functions)) for (o in names(was)) {
    i <- sub("^(batz\\.)?(generate_)?", "", tolower(trimws(functions))) %in% o
    if (any(i)) { cat("WARNING: ", FN, " - batz.generate_", o, " was renamed: \"", functions[i][1], "\" is read as ", was[[o]], ".\n", sep = ""); functions[i] <- was[[o]] }
  }
  functions <- plotutil_match_functions(functions, candidates, FN, what = "settings function")
  unknown <- setdiff(functions, known)
  if (length(unknown) > 0)
    stop(FN, ": no built-in settings for: ", paste(unknown, collapse = ", "),
         ". Functions with built-in settings: ", paste(known, collapse = ", "), ".", call. = FALSE)
  ff <- unique(tolower(trimws(as.character(file.format))))
  bad.ff <- setdiff(ff, c("csv", "xlsx"))
  if (!length(ff) || length(bad.ff))
    stop(FN, ": file.format must be \"csv\", \"xlsx\" or both - not: ", paste(bad.ff, collapse = ", "), call. = FALSE)
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  pj <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1])) "" else trimws(as.character(project.name[1]))
  pj.col <- if (nzchar(pj)) pj else NULL

  saved <- character(0)
  pooled <- list()
  for (fn.name in functions) {
    opts <- batz.db(paste0("plotopts.", fn.name))
    s <- special.strip(opts, strip.special.plotopts); opts <- s$df
    for (h in names(opts)) opts[[h]] <- as.character(opts[[h]])
    ## $override.value is named after the project (2026-11-10); blank project.name keeps override.value
    if (!is.null(pj.col) && "override.value" %in% names(opts)) names(opts)[names(opts) == "override.value"] <- pj.col
    tab.name <- plotutil_tab(fn.name)   # same name as the Batz_reference_db tab
    pooled[[tab.name]] <- opts
    if ("csv" %in% ff) {
      out.name <- if (nzchar(pj)) sprintf("%s_%s.csv", pj, tab.name) else sprintf("%s.csv", tab.name)
      if (!is.na(sv$out(opts, file.path(dir.save, out.name), function(.f) utils::write.csv(opts, .f, row.names = FALSE))))
        saved <- c(saved, out.name)
    }
  }
  if ("xlsx" %in% ff) {
    out.name <- if (nzchar(pj)) sprintf("%s_pltop.pooled.xlsx", pj) else "pltop.pooled.xlsx"
    wb <- openxlsx::createWorkbook()
    bold <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "bottom")
    for (tab.name in names(pooled)) {
      d <- pooled[[tab.name]]
      openxlsx::addWorksheet(wb, tab.name)
      openxlsx::writeData(wb, tab.name, d, headerStyle = bold)
      w <- vapply(names(d), function(h) min(60, max(nchar(c(h, d[[h]]), type = "width"), 8) + 2), numeric(1))
      openxlsx::setColWidths(wb, tab.name, seq_along(d), widths = w)
      openxlsx::freezePane(wb, tab.name, firstRow = TRUE)
    }
    tabs <- sv$std(pooled, main = NA)       # the pltop.<function> tabs keep their names (read by name), + function.inputs, log
    util_save_setting_tab(wb, tabs)
    if (!is.na(sv$out(tabs, file.path(dir.save, out.name), function(.f) openxlsx::saveWorkbook(wb, .f, overwrite = TRUE)))) {
      cat(sprintf("  %d tab(s): %s\n", length(pooled), paste(names(pooled), collapse = ", ")))
      saved <- c(saved, out.name)
    }
  }
  invisible(saved)
  })
}
