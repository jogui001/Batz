#' A data-frame input given as a list: find its table (internal)
#'
#' Used at the start of the Batz functions for every input that takes a data
#' frame (\code{data}, \code{weather}, \code{arulist} / \code{aru.list},
#' \code{fig.list}, \code{suntimes}, ...). When a list (or a list of lists,
#' e.g. a workbook read one tab per element, or a function's list output)
#' is given instead of a data frame, its data frames are searched, at any
#' depth, and the comparable one is used (NOTE):
#' \enumerate{
#'   \item the table named like the input, ignoring case and "." / "_" /
#'     spaces (e.g. \code{$fig.list}, \code{$aru_list} for \code{arulist});
#'   \item else the table whose name contains the input's name (e.g.
#'     \code{$vetted.merged} for \code{data} is not matched, but
#'     \code{$suntimes.aru} for \code{suntimes} is);
#'   \item else the table that has all of \code{need} (headers matched the
#'     same way), when \code{need} is given;
#'   \item else the table named \code{data} (the main table of a saved
#'     Batz workbook);
#'   \item else the only table that is not a \code{function.inputs} (or old
#'     \code{function.setting}), \code{log} (\code{*_log.file}),
#'     \code{descriptions} or \code{aru.list} tab;
#'   \item else the only table in the list.
#' }
#' Otherwise the function stops and lists the tables found. A list with no
#' data frame in it is passed on unchanged.
#'
#' @param x The input as given.
#' @param name Character. The input's name (e.g. \code{"fig.list"}).
#' @param FN Character. The calling function, for messages.
#' @param need Optional character vector of headers the table must have.
#' @return \code{x} unchanged when it is not a list (a data frame, a path,
#'   a vector, \code{NULL}); else the data frame found.
#' @keywords internal
#' @noRd
util_df.layer <- function(x, name, FN, need = NULL) {
  if (!util_is.layered(x)) return(x)
  found <- list()
  walk <- function(o, path) {
    if (is.data.frame(o)) { found[[length(found) + 1]] <<- list(path = path, df = o); return(invisible()) }
    if (is.list(o) && !inherits(o, c("gg", "ggplot", "rdocx", "patchwork"))) {
      nm <- names(o); if (is.null(nm)) nm <- rep("", length(o))
      for (i in seq_along(o)) walk(o[[i]], c(path, if (!is.na(nm[i]) && nzchar(nm[i])) nm[i] else paste0("[[", i, "]]")))
    }
    invisible()
  }
  walk(x, character(0))
  if (!length(found)) return(x)   # no table in it (e.g. a list of names): left to the function
  key <- function(s) gsub("[^a-z0-9]", "", tolower(s))
  leaf <- vapply(found, function(f) if (length(f$path)) utils::tail(f$path, 1) else "", "")
  path <- vapply(found, function(f) paste(f$path, collapse = "$"), "")
  pick <- which(key(leaf) == key(name))
  if (!length(pick)) pick <- which(nzchar(key(leaf)) & grepl(key(name), key(leaf), fixed = TRUE))
  if (!length(pick) && length(need))
    pick <- which(vapply(found, function(f) all(key(need) %in% key(names(f$df))), logical(1)))
  ## a Batz output list: its main table is 'data'; function.inputs / log / description / aru.list tabs are not data
  if (!length(pick)) pick <- which(key(leaf) == "data")
  meta <- grepl("^(functionsetting|functioninputs|log|logfile|.*logfile|descriptions?|readme|settings?|arulist)$", key(leaf))
  if (!length(pick) && sum(!meta) == 1) pick <- which(!meta)
  if (!length(pick) && length(found) == 1) pick <- 1L
  if (!length(pick))
    stop(FN, ": ", name, " is a list of ", length(found), " table(s) (", paste(path, collapse = ", "),
         ") and none is named ", name, " - give the table itself, e.g. ", name, " = <list>$", path[1], ".", call. = FALSE)
  if (length(pick) > 1)
    cat(sprintf("NOTE: %s - %s is a list with %d tables that fit (%s) - the first is used.\n",
                FN, name, length(pick), paste(path[pick], collapse = ", ")))
  cat(sprintf("NOTE: %s - %s is a list - its '%s' table is used.\n", FN, name, path[pick[1]]))
  found[[pick[1]]]$df
}

#' TRUE for a list that is not a data frame (internal)
#' @keywords internal
#' @noRd
util_is.layered <- function(x) is.list(x) && !is.data.frame(x)
