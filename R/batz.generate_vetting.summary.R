#' Remake the vetting summary from a merged vetting table
#'
#' Makes \code{vetted.merged_summary.updated}: the same ARU x species
#' summary as \code{vetted.merged_summary} from
#' \code{\link{batz.merge_vetted.acoustics}}, from a merged table that has
#' been changed since, e.g. after \code{\link{batz.datawrangler_rename_arulist}}
#' added \code{$aru.label}. The ARU column is \code{$aru.name} or
#' \code{$aru.label}.
#'
#' @param data (required) A data frame, or the path of a .csv or .xlsx file, e.g.
#'   \code{vetted.merged} from \code{\link{batz.merge_vetted.acoustics}} or
#'   the saved \verb{*vetted.merged_*.xlsx} (its \code{data} tab, else its first tab
#'   that is not \code{function.inputs} or \code{log}). Needs the column chosen in
#'   \code{aru.name} and at least one of \code{$manid}, \code{$autoid.kp},
#'   \code{$autoid.sb}. Headers are matched ignoring case and "." / "_" /
#'   spaces (so snake_case files work); a blank or \code{X} column of row
#'   numbers left by \code{write.csv()} is ignored.
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. First part of the file
#'   name: \verb{<project.name>_vetted.merged_summary.updated_<YYYYMMDDHHMMSS>.xlsx}
#'   (blank: no prefix). Tabs:
#'   \code{data} (the updated summary), \code{function.inputs} (one row per input: \code{$input}, \code{$value.entered}, \code{$value.used}), \code{log} (everything the function printed, then its own log rows).
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the file is saved in \code{dir.save}.
#'   \code{FALSE}: no file is saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; the summary is printed instead.
#'   \code{"generate <number>"} (e.g. \code{"generate 5"}): nothing is saved;
#'   the summary is created as an object in the R global environment, named
#'   after the file it would have been saved as, without the extension and
#'   the time stamp; \code{"generate"} alone does the same.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the Excel file is saved
#'   in (created if needed).
#' @param aru.name (optional, default = \code{c("aru.name", "aru.label")}) Character, \code{"aru.name"} (default) or
#'   \code{"aru.label"}: the column used as the ARU in the summary.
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
#' One row per unique ARU (the \code{aru.name} column) and \code{$species}.
#' \code{$species} is every value found in \code{$manid}, \code{$autoid.kp}
#' or \code{$autoid.sb}; blanks, \code{"NOISE"} and \code{"NoID"} are not
#' species and are not counted. Columns:
#' \itemize{
#'   \item The ARU column, named as chosen in \code{aru.name}
#'     (\code{$aru.name} or \code{$aru.label}), then \code{$species}.
#'   \item \code{$autoid.kp_count}: number of rows with that species in
#'     \code{$autoid.kp} - only when \code{data} has \code{$manid.kp} (made
#'     by \code{batz.merge_vetted.acoustics} with \code{manid.kp = TRUE}).
#'   \item \code{$manid_count}: number of rows with that species in
#'     \code{$manid}.
#'   \item \code{$autoid.sb_count}: number of rows with that species in
#'     \code{$autoid.sb} - only when \code{data} has \code{$manid.sb}.
#' }
#' Rows are sorted by ARU then species. Records with a blank ARU are
#' counted under \code{NA} (NOTE). Snake_case input gives snake_case output
#' (\code{$aru_label}, \code{$autoid_kp_count}, ...).
#'
#' @return Invisibly, \code{vetted.merged_summary.updated} (data frame), also
#'   assigned in the calling environment.
#'
#' @seealso \code{\link{batz.merge_vetted.acoustics}},
#'   \code{\link{batz.datawrangler_rename_arulist}}
#'
#' @examples
#' \dontrun{
#' vm <- batz.datawrangler_rename_arulist(vetted.merged, aru.list = "project_arulist.csv")
#' batz.generate_vetting.summary(vm, aru.name = "aru.label",
#'                               dir.save = "path/to/out", project.name = "Norcross")
#' head(vetted.merged_summary.updated)
#' }
#'
#' @export
batz.generate_vetting.summary <- function(data,
                                          project.name = batz.util_session.default("project.name", ""),
                                          save.auto = TRUE,
                                          dir.save = getwd(),
                                          aru.name = c("aru.name", "aru.label"),
                                          beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (!missing(data) && util_is.layered(data)) data <- util_df.layer(data, "data", "batz.generate_vetting.summary")
  FN <- "batz.generate_vetting.summary"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"
  aru.name <- match.arg(aru.name)
  if (is.character(data) && length(data) == 1) {
    if (!file.exists(data)) stop(FN, ": data file not found: ", data, call. = FALSE)
    data <- special.read.csv(data, stringsAsFactors = FALSE, check.names = FALSE)
  }
  if (!is.data.frame(data)) stop(FN, ": data must be a data frame or the path of a CSV file.", call. = FALSE)
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  ## row-number column left by write.csv(): "" or "X" (or "...1" from readr) holding 1, 2, 3, ...
  rn <- names(data) %in% c("", "X", "...1") &
    vapply(data, function(x) identical(suppressWarnings(as.numeric(x)), as.numeric(seq_along(x))), logical(1))
  data <- data[, !rn, drop = FALSE]

  ## headers matched ignoring case and "." / "_" / spaces
  hk <- function(x) tolower(gsub("[._ ]+", "", x))
  snake <- any(grepl("_", names(data)[hk(names(data)) %in% hk(c("aru.name", "aru.label", "autoid.kp", "manid.kp"))]))
  pick <- function(h) { i <- match(hk(h), hk(names(data))); if (is.na(i)) NULL else data[[i]] }
  aru <- pick(aru.name)
  if (is.null(aru)) stop(FN, ": data has no $", aru.name, " column - use aru.name = \"",
                         setdiff(c("aru.name", "aru.label"), aru.name), "\" or add it (e.g. with batz.datawrangler_rename_arulist()).",
                         call. = FALSE)
  ids <- list(manid = pick("manid"), autoid.kp = pick("autoid.kp"), autoid.sb = pick("autoid.sb"))
  ids <- ids[!vapply(ids, is.null, logical(1))]
  if (!length(ids)) stop(FN, ": data has none of the ID columns $manid, $autoid.kp, $autoid.sb.", call. = FALSE)
  count.of <- c(if (!is.null(pick("manid.kp"))) "autoid.kp", "manid", if (!is.null(pick("manid.sb"))) "autoid.sb")
  count.of <- intersect(count.of, names(ids))

  aru <- trimws(as.character(aru)); aru[!nzchar(aru)] <- NA
  if (anyNA(aru)) cat(sprintf("NOTE: %s - %d record(s) with a blank $%s, counted under NA.\n", FN, sum(is.na(aru)), aru.name))
  out <- util_vetting.summary(aru, ids, count.of, aru.col = aru.name)
  if (snake) names(out) <- snake.headers(names(out))
  vetted.merged_summary.updated <- out

  pj <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1]) || !nzchar(trimws(project.name[1]))) "" else
    paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(project.name[1]))), "_")
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
  sv$xlsx(list(vetted.merged_summary.updated = out),
          file.path(dir.save, paste0(pj, "vetted.merged_summary.updated_", format(Sys.time(), "%Y%m%d%H%M%S"), ".xlsx")))

  assign("vetted.merged_summary.updated", vetted.merged_summary.updated, envir = parent.frame())
  invisible(vetted.merged_summary.updated)
  })
}


#' ARU x species vetting summary (internal)
#'
#' Used by \code{batz.merge_vetted.acoustics} (\code{vetted.merged_summary})
#' and \code{batz.generate_vetting.summary}
#' (\code{vetted.merged_summary.updated}): one row per ARU and species found
#' in any of the ID columns, with the number of records of that species in
#' each column of \code{count.of}. Blanks, "NOISE" and "NoID" are not
#' species.
#' @param aru Character vector: the ARU of each record.
#' @param ids Named list of ID vectors (e.g. \code{manid}, \code{autoid.kp},
#'   \code{autoid.sb}), each as long as \code{aru}.
#' @param count.of Names of \code{ids} to count, in column order; each gives
#'   \code{$<name>_count}.
#' @param aru.col Name of the ARU column of the result.
#' @return A data frame: \code{$<aru.col>}, \code{$species},
#'   \code{$<count.of>_count}.
#' @keywords internal
#' @noRd
util_vetting.summary <- function(aru, ids, count.of, aru.col = "aru.name") {
  is.sp <- function(x) { x <- trimws(as.character(x)); !is.na(x) & nzchar(x) & !(tolower(x) %in% c("noise", "noid")) }
  long <- do.call(rbind, lapply(names(ids), function(cl) {
    keep <- is.sp(ids[[cl]])
    data.frame(aru = aru[keep], species = trimws(as.character(ids[[cl]][keep])),
               id.col = rep(cl, sum(keep)), stringsAsFactors = FALSE)
  }))
  if (is.null(long) || nrow(long) == 0) {
    out <- data.frame(aru = character(0), species = character(0), stringsAsFactors = FALSE)
    for (cl in count.of) out[[paste0(cl, "_count")]] <- integer(0)
  } else {
    combo <- unique(long[, c("aru", "species")])
    combo <- combo[order(combo$aru, combo$species, na.last = TRUE), , drop = FALSE]
    k.combo <- paste(combo$aru, combo$species, sep = "\r")
    k.long  <- paste(long$aru, long$species, sep = "\r")
    out <- combo
    for (cl in count.of) {
      n <- table(factor(k.long[long$id.col == cl], levels = k.combo))
      out[[paste0(cl, "_count")]] <- as.integer(n[k.combo])
    }
  }
  names(out)[1] <- aru.col
  rownames(out) <- NULL
  out
}
