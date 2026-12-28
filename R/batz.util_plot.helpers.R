## Shared internal helpers for the batz plot functions.
## Added 2026-10-02, per Josh: species panel labels from fig.list
## $facet.label, and plotting data made by batz.generate.pltfr_bat.calls()
## with groupby.interval other than "1day".

#' Species facet-panel labels from fig.list $facet.label_format (internal)
#'
#' Used when fig.list \code{$facet.header = "sppid"}. Recodes each species name
#' in \code{levels} with \code{batz.batusa_recode.names()} to the format in
#' \code{fmt}.
#' @param levels Species names (the facet levels).
#' @param fmt The fig.list row's \code{$facet.label_format}: any value
#'   \code{batz.batusa_recode.names()} accepts for \code{batname.format.out}
#'   (\code{"common_name"}, \code{"scientific_name"}, \code{"label_name"},
#'   \code{"label2_name"}, \code{"label3_name"}, \code{"code4"}, \code{"code6"},
#'   \code{"both"}, ...). Quotes are dropped; blank or
#'   \code{NA} means \code{"common_name"}.
#' @param job.label,fn.name fig.list row label and calling function, used in
#'   messages.
#' @param alt The fig.list row's \code{$facet.label} (alternative labels;
#'   see \code{plotutil_facet_relabel()}).
#' @details A panel whose recoded label is blank (e.g. \code{"All detections"}
#'   with a species-only format) keeps its original name. A \code{fmt} that
#'   cannot be used stops with an error naming the fig.list row.
#' @return Named character vector of labels, named by \code{levels}.
#' @keywords internal
#' @noRd
plotutil_facet_labels <- function(levels, fmt, job.label, fn.name, alt = "") {
  fmt <- if (length(fmt) == 0 || is.na(fmt)) "" else trimws(gsub('"', "", as.character(fmt)))
  if (!nzchar(fmt)) fmt <- "common_name"
  res <- tryCatch(
    batz.batusa_recode.names(levels, batname.format.out = fmt),
    error = function(e) {
      stop(sprintf("%s: fig.list row '%s' has $facet.label_format = '%s', which can't be used as a species name format.\n%s",
                   fn.name, job.label, fmt, conditionMessage(e)), call. = FALSE)
    })
  res <- as.character(res)
  blank <- is.na(res) | !nzchar(trimws(res))
  res[blank] <- levels[blank]
  names(res) <- levels
  ## other names a $facet.label pair may use for a panel: species codes and names, AllDet, 40kMyo
  aka <- lapply(levels, function(l) l)
  lab.cols <- grep("^label[0-9]*_name$", names(batz.db("bat.ref.names")), value = TRUE)
  for (f in c("code4", "code6", "common_name", "scientific_name", lab.cols)) {
    v <- tryCatch(as.character(suppressMessages(suppressWarnings(batz.batusa_recode.names(levels, batname.format.out = f)))),
                  error = function(e) rep(NA_character_, length(levels)))
    if (length(v) == length(levels)) for (i in seq_along(levels)) if (!is.na(v[i]) && nzchar(v[i])) aka[[i]] <- c(aka[[i]], v[i])
  }
  k <- gsub("[^a-z0-9]", "", tolower(levels))
  for (i in seq_along(levels)) {
    if (k[i] %in% c("alldetections", "alldet")) aka[[i]] <- c(aka[[i]], "AllDet", "All detections")
    if (grepl("40k", k[i])) aka[[i]] <- c(aka[[i]], "40khzmyo", "40kMyo")
  }
  plotutil_facet_relabel(res, alt, job.label, fn.name, aka = aka)
}

#' Collapse pooled plot-frame rows to one row per date (internal)
#'
#' \code{batz.generate.pltfr_bat.calls()} with a \code{groupby.interval}
#' shorter than one day gives several rows per species/group/date (one per
#' time bin). Plots
#' that draw one bar or crossbar per date need one row per date.
#' @param data Plot-frame data frame.
#' @param fn.name Calling function, used in the NOTE.
#' @details Rows that are identical in every column except
#'   \code{$observation.count} (or old \code{$obs}), \code{$mins2.noon.min},
#'   \code{$mins2.noon.max}, \code{$pool.start}, \code{$pool.end} and the ARU
#'   columns (\code{$aru.name}, \code{$aru.serial},
#'   \code{$aru.deployed_count}, \code{$aru.active_count},
#'   \code{$aru.monitoringnights_count}, \code{$aru.detected_count}) are combined: counts are
#'   summed, ARU names / serials joined, ARU numbers the largest,
#'   \code{$mins2.noon.min} takes the minimum,
#'   \code{$mins2.noon.max} the maximum, \code{$pool.start} the earliest and
#'   \code{$pool.end} the latest value. Prints a NOTE with the row counts.
#'   Data without \code{$pool.start}/\code{$pool.end}, with no rows, or with
#'   nothing to combine (e.g. \code{pool.interval = "1day"}) is returned
#'   unchanged.
#' @return \code{data}, with one row per combined group and row names reset.
#' @keywords internal
#' @noRd
plotutil_collapse_pools <- function(data, fn.name) {
  if (!all(c("pool.start", "pool.end") %in% names(data)) || nrow(data) == 0) return(data)
  value.cols <- intersect(c("observation.count", "obs", "mins2.noon.min", "mins2.noon.max", "pool.start", "pool.end",
                            "aru.name", "aru.serial", "aru.deployed_count", "aru.active_count", "aru.monitoringnights_count",
                            "aru.detected_count", "passes.total"),
                          names(data))
  key.cols <- setdiff(names(data), value.cols)
  key <- do.call(paste, c(lapply(data[key.cols], function(x) ifelse(is.na(x), "<NA>", as.character(x))),
                          sep = "\r"))
  if (!anyDuplicated(key)) return(data)
  first <- !duplicated(key)
  out <- data[first, , drop = FALSE]
  g <- factor(key, levels = unique(key))
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  if ("observation.count" %in% names(data)) {
    out$observation.count <- as.vector(tapply(num(data$observation.count), g, sum, na.rm = TRUE))
  }
  if ("obs" %in% names(data)) out$obs <- as.vector(tapply(num(data$obs), g, sum, na.rm = TRUE))
  if ("mins2.noon.min" %in% names(data)) {
    out$mins2.noon.min <- as.vector(tapply(num(data$mins2.noon.min), g, function(v) if (all(is.na(v))) NA else min(v, na.rm = TRUE)))
  }
  if ("mins2.noon.max" %in% names(data)) {
    out$mins2.noon.max <- as.vector(tapply(num(data$mins2.noon.max), g, function(v) if (all(is.na(v))) NA else max(v, na.rm = TRUE)))
  }
  ## pool.start / pool.end are text ("YYYY-MM-DD" or "YYYY-MM-DD HH:MM:SS"),
  ## which sort correctly as text
  ## ARUs: names / serials joined, counts the largest of the pools (they are per night already)
  for (h in intersect(c("aru.name", "aru.serial"), names(data)))
    out[[h]] <- as.vector(tapply(as.character(data[[h]]), g, function(v) {
      v <- sort(unique(trimws(unlist(strsplit(v[!is.na(v)], ";", fixed = TRUE))))); v <- v[nzchar(v)]
      if (length(v)) paste(v, collapse = "; ") else NA_character_ }))
  for (h in intersect(c("aru.deployed_count", "aru.active_count", "aru.monitoringnights_count", "aru.detected_count"), names(data)))
    out[[h]] <- as.vector(tapply(num(data[[h]]), g, function(v) if (all(is.na(v))) NA else max(v, na.rm = TRUE)))
  if ("passes.total" %in% names(data)) out$passes.total <- as.vector(tapply(num(data$passes.total), g, sum, na.rm = TRUE))
  if ("pool.start" %in% names(data)) out$pool.start <- as.vector(tapply(as.character(data$pool.start), g, min))
  if ("pool.end" %in% names(data))   out$pool.end   <- as.vector(tapply(as.character(data$pool.end), g, max))
  cat(sprintf("NOTE: %s - data has %spools shorter than one day; combined %d row(s) into %d (one per species/group/date) for plotting.\n",
              fn.name, if ("pool.interval" %in% names(data)) paste0("'", data$pool.interval[1], "' ") else "",
              nrow(data), nrow(out)))
  rownames(out) <- NULL
  out
}


## ---------------------------------------------------------------------------
## fig.list format, 2026-10-09 (per Josh): $facet -> $facet.header,
## new $facet.plot, $facet.set = preset or ordered list, new file names.
## Shared by batz.plot.bar_activity.site(), batz.plot.barfloat_detect.1st.last()
## and batz.plot.heatmap_activity.species().
## ---------------------------------------------------------------------------

#' Preset facet sets for fig.list $facet.set (internal)
#'
#' Named list: each name is a preset short hand (matched ignoring case and
#' punctuation) and each value the species, as common names, in plotting
#' order. \code{NE} (New England) holds the eight New England species. Add a
#' preset by adding an entry. \code{plotutil_facet_preset_aliases} maps other
#' spellings (e.g. \code{"new england"}) to a preset name.
#' @keywords internal
#' @noRd
plotutil_facet_presets <- list(
  NE = c("Big brown bat", "Eastern red bat", "Eastern small-footed myotis", "Hoary bat",
         "Little brown bat", "Northern long-eared bat", "Silver-haired bat", "Tri-colored bat")
)
plotutil_facet_preset_aliases <- c("new england" = "NE")

#' Old fig.list headers to current ones (internal)
#'
#' Accepts fig.list tables that use old headers.
#' @param fig.list fig.list data frame (anything else is returned unchanged).
#' @param fn.name Calling function, used in messages.
#' @details
#' \itemize{
#'   \item \code{$facet} is used as \code{$facet.header};
#'   \item \code{$Alldect} and the misspelled \code{$all.dectections} are used
#'     as \code{$all.detections};
#'   \item a missing \code{$facet.plot} is added as \code{TRUE} (one faceted
#'     plot per row);
#'   \item old \code{$facet.panel}, \code{$facpan} and \code{$plot.order}
#'     columns are ignored (\code{$facet.set} sets the facets and their order).
#' }
#' Each rename or added column prints a WARNING; ignored columns print a NOTE.
#' A rename is skipped when the current header is already present. Headers
#' are matched after \code{standardize.headers()}.
#' @return \code{fig.list} with current headers.
#' @keywords internal
#' @noRd
plotutil_figlist_legacy <- function(fig.list, fn.name) {
  if (!is.data.frame(fig.list)) return(fig.list)
  std <- standardize.headers(names(fig.list))
  rename.old <- function(old, new) {
    if (old %in% std && !(standardize.headers(new) %in% std)) {
      old <- names(fig.list)[std == old][1]
      names(fig.list)[standardize.headers(names(fig.list)) == standardize.headers(old)] <<- new
      std[std == standardize.headers(old)] <<- standardize.headers(new)
      cat(sprintf("WARNING: %s - fig.list has the old header $%s - used as $%s.\n", fn.name, old, new))
    }
  }
  rename.old("facet", "facet.header")
  rename.old("alldect", "all.detections")
  rename.old("all_dectections", "all.detections")  # spelling fix 2026-11-04, per Josh
  fig.list <- plotutil_figlist_labelformat(fig.list, fn.name)
  std <- standardize.headers(names(fig.list))
  if (!("facet_plot" %in% std)) {
    fig.list$facet.plot <- rep(TRUE, nrow(fig.list))
    cat(sprintf("WARNING: %s - fig.list has no $facet.plot column - every row is drawn as one faceted plot (facet.plot = TRUE).\n", fn.name))
  }
  ignored <- names(fig.list)[std %in% c("facet_panel", "facpan", "plot_order")]
  if (length(ignored) > 0) {
    cat(sprintf("NOTE: %s - fig.list column(s) %s are no longer used - $facet.set sets the facets and their order.\n",
                fn.name, paste0("$", ignored, collapse = ", ")))
  }
  fig.list
}

#' Resolve a fig.list $facet.set value into ordered facets (internal)
#'
#' @param x A preset short hand (e.g. \code{"NE"}) or a list separated by
#'   \code{";"} (or \code{","}) of species in any format
#'   \code{batz.batusa_recode.names()} reads, \code{"AllDet"} /
#'   \code{"All detections"}, \code{"40khzmyo"}, or preset names, mixed
#'   freely (e.g. \code{"AllDet;NE"} or \code{"AllDet;epfu;labo;lano"}). The
#'   order written is the plotting order. Blank means the \code{"NE"} preset
#'   (with a NOTE).
#' @param job.label,fn.name fig.list row label and calling function, used in
#'   messages.
#' @param alt The fig.list row's \code{$facet.label} (alternative labels;
#'   see \code{plotutil_facet_relabel()}).
#' @details Species are recoded to common names. An entry that is neither a
#'   preset nor a recognized species is kept as written, with a NOTE.
#'   Duplicates (ignoring case and punctuation) are dropped.
#' @return Character vector of facet names (common names, plus
#'   \code{"All detections"} / \code{"40khzmyo"}), in order.
#' @keywords internal
#' @noRd
plotutil_resolve_facet_set <- function(x, job.label, fn.name) {
  x <- if (length(x) == 0 || is.na(x)) "" else trimws(as.character(x))
  if (!nzchar(x)) {
    cat(sprintf("NOTE: %s - '%s' has a blank $facet.set - using the \"NE\" preset.\n", fn.name, job.label))
    x <- "NE"
  }
  tokens <- trimws(strsplit(x, "[;,]")[[1]])
  tokens <- tokens[nzchar(tokens)]
  simple <- function(v) gsub("[^a-z0-9]", "", tolower(v))
  preset.names <- names(plotutil_facet_presets)
  alias.map <- c(stats::setNames(preset.names, simple(preset.names)),
                 stats::setNames(unname(plotutil_facet_preset_aliases), simple(names(plotutil_facet_preset_aliases))))
  out <- character(0)
  for (tk in tokens) {
    st <- simple(tk)
    if (st %in% names(alias.map)) {
      out <- c(out, plotutil_facet_presets[[alias.map[[st]]]])
    } else if (st %in% c("alldet", "alldetections", "alldetection", "alldect")) {
      out <- c(out, "All detections")
    } else if (st %in% c("40khzmyo", "40kmyo")) {
      out <- c(out, "40khzmyo")
    } else {
      rec <- suppressWarnings(utils::capture.output(
        v <- batz.batusa_recode.names(tk, batname.format.out = "common_name")))
      if (any(grepl("did not match", rec))) {
        ## unmatched - recode passes the input back unchanged
        cat(sprintf("NOTE: %s - '%s' $facet.set entry '%s' is not a preset or a recognized species - kept as written.\n",
                    fn.name, job.label, tk))
      }
      out <- c(out, v)
    }
  }
  out[!duplicated(simple(out))]
}

#' Short facet ID for file names (internal)
#'
#' @param x Facet names.
#' @param facet.header The fig.list \code{$facet.header}; default \code{"sppid"}.
#' @details With \code{facet.header = "sppid"} species are recoded to their
#'   four-letter code (\code{code4}). In every case \code{"All detections"}
#'   becomes \code{"AllDet"} and \code{"40khzmyo"} becomes \code{"40kMyo"};
#'   anything else is kept as is.
#' @return Character vector of IDs, same length as \code{x}.
#' @keywords internal
#' @noRd
plotutil_facet_id <- function(x, facet.header = "sppid") {
  x <- as.character(x)
  simple <- gsub("[^a-z0-9]", "", tolower(x))
  out <- x
  if (identical(tolower(trimws(facet.header)), "sppid")) {
    rec <- utils::capture.output(code <- batz.batusa_recode.names(x, batname.format.out = "code4"))
    out <- as.character(code)
  }
  out[simple %in% c("alldetections", "alldet")] <- "AllDet"
  out[simple %in% c("40khzmyo", "40kmyo")] <- "40kMyo"
  out
}

#' Save name for a fig.list plot (internal)
#'
#' Faceted (\code{faceted = TRUE}):
#' \verb{[<project.name>_]<plot.name>_F_<facet.first>to<facet.last>_<plot.set>_<YYYYMMDD>to<YYYYMMDD>_<TIMESTAMP>.png};
#' one plot per facet (\code{FALSE}):
#' \verb{[<project.name>_]<plot.name>_<facet>_<plot.set>_<YYYYMMDD>to<YYYYMMDD>_<TIMESTAMP>.png}.
#' @param plot.name,plot.set Name parts (several values are joined with
#'   \code{"+"}).
#' @param facet.ids Facet IDs in plotted order (first and last are used when
#'   \code{faceted = TRUE}; the first one otherwise).
#' @param faceted \code{TRUE} for a faceted plot.
#' @param date.start,date.end Date range of the plot.
#' @param max.len Maximum file-name length; default 100.
#' @param timestamp Default \code{format(Sys.time(), "\%Y\%m\%d\%H\%M\%S")}.
#' @param fn.name Calling function, used in the NOTE; default \code{"batz"}.
#' @param project.name Put first in the file name, followed by \code{"_"};
#'   default \code{""} (left out).
#' @details Spaces become \code{"-"}, characters Windows does not allow are
#'   removed, and an empty part becomes \code{"all"}. A name longer than
#'   \code{max.len} is shortened in this order, stopping as soon as it fits:
#'   (1) when both dates are in the same year, the year is dropped from the
#'   end date; (2) each word in the facet IDs is cut to 6 characters; (3) each
#'   word in \code{plot.set} is cut to 6; (4) each word in \code{plot.name} is
#'   cut to 6. A word is a run of letters and digits. If it is still too long
#'   a NOTE is printed.
#' @return File name (no folder).
#' @keywords internal
#' @noRd
plotutil_figlist_filename <- function(plot.name, facet.ids, faceted, plot.set, date.start, date.end,
                                  max.len = 100, timestamp = format(Sys.time(), "%Y%m%d%H%M%S"),
                                  fn.name = "batz", project.name = "") {
  clean <- function(x) {
    x <- paste(trimws(as.character(x)), collapse = "+")
    x <- gsub('[\\\\/:*?"<>|]+', "", x)
    x <- gsub("\\s+", "-", x)
    if (!nzchar(x)) "all" else x
  }
  cut.words <- function(x, n = 6) {
    m <- gregexpr("[A-Za-z0-9]+", x)
    regmatches(x, m) <- lapply(regmatches(x, m), function(w) substr(w, 1, n))
    x
  }
  name.tok  <- clean(plot.name)
  set.tok   <- clean(plot.set)
  ids       <- vapply(facet.ids, clean, character(1))
  first.tok <- ids[1]
  last.tok  <- ids[length(ids)]
  d1 <- format(as.Date(date.start), "%Y%m%d")
  d2 <- format(as.Date(date.end), "%Y%m%d")
  build <- function() {
    facet.tok <- if (isTRUE(faceted)) paste0("F_", first.tok, "to", last.tok) else first.tok
    parts <- c(name.tok, facet.tok, set.tok, paste0(d1, "to", d2), timestamp)
    if (length(project.name) == 1 && !is.na(project.name) && nzchar(trimws(project.name))) parts <- c(clean(project.name), parts)
    paste0(paste(parts, collapse = "_"), ".png")
  }
  f <- build()
  if (nchar(f) > max.len && identical(substr(d1, 1, 4), substr(d2, 1, 4))) {
    d2 <- substr(d2, 5, 8); f <- build()
  }
  if (nchar(f) > max.len) { first.tok <- cut.words(first.tok); last.tok <- cut.words(last.tok); f <- build() }
  if (nchar(f) > max.len) { set.tok <- cut.words(set.tok); f <- build() }
  if (nchar(f) > max.len) { name.tok <- cut.words(name.tok); f <- build() }
  if (nchar(f) > max.len) {
    cat(sprintf("NOTE: %s - file name is still %d characters after shortening: %s\n", fn.name, nchar(f), f))
  }
  f
}

#' Split a faceted plot entry into one entry per facet (internal)
#'
#' Used for \code{$facet.plot = FALSE}.
#' @param entry Plot entry; \code{entry$pd$facet.panel.value} is a factor whose
#'   levels are the facet labels in plotted order.
#' @param facet.raw Raw facet names matching those levels.
#' @param facet.header The fig.list \code{$facet.header}, passed to
#'   \code{plotutil_facet_id()}.
#' @param fn.name Calling function, used in messages.
#' @return List of entries, each with \code{pd} cut to one facet,
#'   \code{facet.ids} set to that facet's ID and \code{facet.plot = FALSE}.
#'   Facets with no data are skipped with a NOTE.
#' @keywords internal
#' @noRd
plotutil_split_facets <- function(entry, facet.raw, facet.header, fn.name) {
  labs <- levels(entry$pd$facet.panel.value)
  out <- list()
  for (i in seq_along(labs)) {
    sub <- entry$pd[as.character(entry$pd$facet.panel.value) == labs[i], , drop = FALSE]
    if (nrow(sub) == 0) {
      cat(sprintf("NOTE: %s - '%s' facet '%s' has no data in range - no plot for it.\n",
                  fn.name, entry$job.label, labs[i]))
      next
    }
    sub$facet.panel.value <- factor(as.character(sub$facet.panel.value), levels = labs[i])
    e <- entry
    e$pd <- sub
    e$facet.ids <- plotutil_facet_id(facet.raw[i], facet.header)
    e$facet.plot <- FALSE
    out[[length(out) + 1]] <- e
  }
  out
}

#' Column of aes.plotopts that holds the custom style (internal)
#'
#' @param aes.plotopts Plot-options (aes.plotopts) data frame.
#' @param aes.style Name of the custom-style column (the plot functions'
#'   default is \code{"override.value"}).
#' @return \code{aes.style} when that column exists (also written another
#'   way: case, spaces, "." and "_" ignored, e.g. \code{bristol_nh} for
#'   \code{"Bristol NH"}). When
#'   \code{"override.value"} is asked for and only the old misspelled
#'   \code{"overide.value"} column exists, \code{"overide.value"}.
#'   \code{NA} when neither exists or \code{aes.style} is not a single value.
#' @keywords internal
#' @noRd
plotutil_aes_style_col <- function(aes.plotopts, aes.style) {
  if (is.null(aes.style) || length(aes.style) != 1 || is.na(aes.style)) return(NA_character_)
  if (aes.style %in% names(aes.plotopts)) return(aes.style)
  ## same name written another way ("Bristol NH" / bristol_nh, as batz.prep_load.files() gives)
  k <- function(v) gsub("[^a-z0-9]", "", tolower(v))
  hit <- names(aes.plotopts)[k(names(aes.plotopts)) == k(aes.style)]
  if (length(hit)) return(hit[1])
  if (identical(aes.style, "override.value") && "overide.value" %in% names(aes.plotopts)) return("overide.value")
  NA_character_
}

#' $myso = TRUE: Indiana bat facet, or MYLU and MYSO pooled as LUSO (internal)
#'
#' Called when a fig.list row has \code{$myso = TRUE}.
#' @param spp.common Common name of each record.
#' @param spp.plot Species to plot.
#' @param facpan Facets, in order.
#' @param present Logical, one per record: \code{TRUE} when the record is in
#'   the plotted data (plot set and date range).
#' @param fn.name,job.label Calling function and fig.list row label, used in
#'   the NOTE.
#' @details When little brown bat (MYLU) records are present, every MYLU and
#'   MYSO record is recoded to LUSO (little brown bat / Indiana bat), and LUSO
#'   replaces MYLU/MYSO in \code{spp.plot} and \code{facpan} (at the place of
#'   the first of them, or added at the end); a NOTE gives the number of
#'   records pooled. Otherwise Indiana bat is kept and added to
#'   \code{facpan} and \code{spp.plot} if it is not there already.
#' @return List with \code{spp.common}, \code{spp.plot} and \code{facpan}.
#' @keywords internal
#' @noRd
plotutil_myso_luso <- function(spp.common, spp.plot, facpan, present, fn.name, job.label) {
  nm <- batz.batusa_recode.names(c("MYLU", "MYSO", "LUSO"), batname.format.out = "common_name")
  lc <- tolower(trimws(spp.common))
  present <- !is.na(present) & present
  swap.in <- function(v, new, old) {
    l <- tolower(trimws(v))
    pos <- which(l %in% tolower(old))
    if (length(pos) == 0) return(unique(c(v, new)))
    v[pos[1]] <- new
    if (length(pos) > 1) v <- v[-pos[-1]]
    unique(v)
  }
  if (any(present & lc == tolower(nm[1]))) {
    hit <- lc %in% tolower(nm[1:2])
    spp.common[hit] <- nm[3]
    spp.plot <- swap.in(spp.plot, nm[3], nm)
    facpan <- swap.in(facpan, nm[3], nm)
    cat(sprintf("NOTE: %s - '%s': $myso = TRUE and little brown bat (MYLU) is present - %d MYLU/MYSO record(s) plotted together as LUSO (%s).\n",
                fn.name, job.label, sum(hit), nm[3]))
  } else {
    if (!(tolower(nm[2]) %in% tolower(facpan))) facpan <- c(facpan, nm[2])
    if (!(tolower(nm[2]) %in% tolower(spp.plot))) spp.plot <- c(spp.plot, nm[2])
  }
  list(spp.common = spp.common, spp.plot = spp.plot, facpan = facpan)
}

#' Key for matching plotopts parameter names (internal)
#'
#' Lower case with all spaces removed, so \code{"Yaxe.trans"},
#' \code{" yaxe.trans "} and \code{"yaxe. trans"} all match \code{"yaxe.trans"}.
#' Used both to check for required \code{$parameter} rows and to read them.
#' @param x Character vector of parameter names.
#' @return Character vector of keys.
#' @keywords internal
#' @noRd
plotutil_param_key <- function(x) tolower(gsub("\\s+", "", as.character(x)))


#' Collect the \code{...} settings of a plot function call (internal)
#'
#' Like \code{list(...)}, but empty arguments (e.g. from a trailing comma,
#' \code{f(x = 1, )}) are skipped instead of stopping with
#' "argument is missing, with no default".
#' @keywords internal
#' @noRd
plotutil_dots <- function(...) {
  n <- ...length()
  if (n == 0) return(list())
  ex <- as.list(substitute(list(...)))[-1]
  nm <- names(ex); if (is.null(nm)) nm <- rep("", n)
  out <- list()
  for (i in seq_len(n)) {
    if (identical(ex[[i]], quote(expr = ))) next          # empty argument (trailing comma)
    v <- list(...elt(i)); names(v) <- nm[i]
    out <- c(out, v)
  }
  if (all(!nzchar(names(out)))) names(out) <- NULL
  out
}


#' Settings typed into a plot function call (internal)
#'
#' Every Batz plot function takes plot settings in \code{...}
#' (e.g. \code{legend.position = "bottom"}). They are used before fig.list
#' and plotopts. \code{plotutil_plot_inputs()} turns \code{list(...)} into a
#' named list of text values (a vector becomes one ";"-separated string),
#' keyed by \code{plotutil_param_key()}; \code{plotutil_input_get()} returns
#' one value or \code{NULL}; \code{plotutil_plot_inputs_check()} prints a
#' NOTE naming the settings used and any the function does not know;
#' \code{plotutil_required_left()} drops required plotopts rows given in
#' the call.
#' @keywords internal
#' @noRd
plotutil_plot_inputs <- function(dots, fn) {
  if (length(dots) && !is.null(names(dots))) dots <- dots[!names(dots) %in% c("aes.default", "plotopts")]   # old names of aes.plotopts
  if (!length(dots)) return(list())
  nm <- names(dots)
  if (is.null(nm) || any(is.na(nm) | !nzchar(nm)))
    stop(fn, ': settings given in the function call must be named, e.g. legend.position = "bottom".', call. = FALSE)
  out <- lapply(dots, function(v) if (is.null(v) || length(v) == 0) NA_character_ else paste(as.character(v), collapse = ";"))
  names(out) <- plotutil_param_key(nm)
  attr(out, "given") <- nm
  out
}

#' @rdname plotutil_plot_inputs
#' @keywords internal
#' @noRd
plotutil_input_get <- function(inputs, param) {
  if (!length(inputs)) return(NULL)
  v <- inputs[[plotutil_param_key(param)]]
  if (is.null(v) || is.na(v)) NULL else v
}

#' @keywords internal
#' @noRd
plotutil_plot_inputs_check <- function(inputs, known, fn) {
  if (!length(inputs)) return(invisible(NULL))
  nm <- attr(inputs, "given")
  bad <- nm[!plotutil_param_key(nm) %in% plotutil_param_key(known)]
  ok <- setdiff(nm, bad)
  if (length(ok)) cat(sprintf("NOTE: %s - settings from the function call (used before fig.list and plotopts): %s\n",
                              fn, paste(ok, collapse = ", ")))
  if (length(bad)) cat(sprintf("NOTE: %s - setting(s) in the function call that this function does not use: %s\n",
                               fn, paste(bad, collapse = ", ")))
  invisible(NULL)
}

#' @keywords internal
#' @noRd
plotutil_required_left <- function(required, inputs) required[!plotutil_param_key(required) %in% names(inputs)]


#' Built-in plot settings (plotopts) of a plot function (internal)
#'
#' Every plot function that takes \code{aes.plotopts} uses its built-in
#' settings table when \code{aes.plotopts} is not given (\code{NULL}). The
#' tables are kept in Batz_reference_db (tabs \code{pltop.*}, listed in
#' its \code{database.names} tab as \code{plotopts.<function name>}) and
#' carried by the package in \verb{R/sysdata.rda}
#' (\code{\link{batz.util_refdb.sync}}). A NOTE says when they are used. A
#' data frame given as \code{aes.plotopts} is used instead, and the built-in
#' table is not read.
#' @param fn Plot function name, e.g. \code{"batz.plot.bar_activity.site"}.
#' @keywords internal
#' @noRd
plotutil_default_plotopts <- function(fn) {
  d <- batz.db(paste0("plotopts.", fn))
  cat(sprintf("NOTE: %s - no aes.plotopts given: the built-in settings (Batz_reference_db) are used.\n", fn))
  d
}


#' fig.list cells "NA" (heading not used by that plot type) become NA (internal)
#'
#' A fig.list made with \code{batz.generate_figlist()} has every heading for
#' every plot type, with \code{"NA"} where a heading is not used by that
#' row's plot type. Text cells that are \code{"NA"} (any case, spaces
#' trimmed) are set to \code{NA}, so they are treated as blank: the setting
#' then comes from plotopts. Cells still holding the template's example for
#' an optional heading (\code{"optional"} or \code{"optional_<example>"},
#' e.g. \code{"optional_2026-04-03"}) are blank too.
#'
#' The fig.list can also be given as the path to a \code{.csv} or
#' \code{.xlsx} (its \code{fig.list} tab, else the first tab), or as a list
#' of data frames such as the template workbook loaded with
#' \code{batz.prep_load.files()} (its \code{$fig.list} element, else
#' the first data frame); a NOTE says which. Headers are matched to the
#' fig.list headings of Batz_reference_db (FIGLIST_all) ignoring case and
#' "." / "_" / space, so \code{time_start} is read as \code{$time.start}.
#' @keywords internal
#' @noRd
plotutil_figlist_na <- function(fig.list) {
  if (is.character(fig.list) && length(fig.list) == 1 && !is.na(fig.list)) {     # a file
    f <- fig.list
    if (!file.exists(f)) stop("fig.list file not found: ", f, call. = FALSE)
    fig.list <- if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) {
      sh <- readxl::excel_sheets(f); s <- if ("fig.list" %in% sh) "fig.list" else sh[1]
      cat(sprintf("NOTE: fig.list read from %s, tab %s.\n", basename(f), s))
      as.data.frame(readxl::read_excel(f, sheet = s, .name_repair = "minimal"), check.names = FALSE, stringsAsFactors = FALSE)
    } else {
      cat(sprintf("NOTE: fig.list read from %s.\n", basename(f)))
      utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
    }
  }
  if (is.list(fig.list) && !is.data.frame(fig.list)) {                             # e.g. a loaded workbook
    is.df <- vapply(fig.list, is.data.frame, logical(1))
    if (!any(is.df)) stop("fig.list is a list with no data frame - give the fig.list data frame, file or workbook.", call. = FALSE)
    k <- if ("fig.list" %in% names(fig.list) && is.df[["fig.list"]]) "fig.list" else names(fig.list)[which(is.df)[1]]
    if (is.null(k) || is.na(k)) k <- which(is.df)[1]
    cat(sprintf("NOTE: fig.list is a list of %d table(s) - its '%s' table is used.\n", length(fig.list), k))
    fig.list <- fig.list[[k]]
  }
  if (!is.data.frame(fig.list)) return(fig.list)
  fig.list <- plotutil_figlist_renamed(fig.list)             # old $pool / $group.labels
  ## read.csv(check.names = TRUE) adds "X" to headers that start with a digit
  ## ("40khzmyo" -> "X40khzmyo"): take the "X" off again
  nm <- names(fig.list)
  xd <- grepl("^X[0-9]", nm) & !(sub("^X", "", nm) %in% nm)
  names(fig.list)[xd] <- sub("^X", "", nm[xd])
  ## headers written another way (time_start, Plot Type, ...) -> the fig.list heading
  h <- tryCatch(names(batz.db("figlist.all")), error = function(e) character(0))
  if (length(h)) fig.list <- canonicalize.headers(fig.list, h)$df
  fig.list <- plotutil_excel_datetime(fig.list)
  for (cl in names(fig.list)) {
    v <- fig.list[[cl]]
    if (is.character(v) || is.factor(v)) {
      v <- as.character(v); v[!is.na(v) & toupper(trimws(v)) == "NA"] <- NA
      v[!is.na(v) & grepl("^optional(_|$)", trimws(v), ignore.case = TRUE)] <- NA   # template example of an optional heading
      fig.list[[cl]] <- v
    }
  }
  fig.list
}


#' fig.list rows to plot: $plot TRUE or 1 (internal)
#'
#' Keeps the rows whose $plot is TRUE or 1 (text, number or logical; case
#' and spaces ignored); FALSE, any other entry or a blank is skipped. With
#' no $plot column every row is kept. Prints a NOTE either way. Non-data-
#' frames (e.g. NULL) are returned unchanged.
#' @keywords internal
#' @noRd
plotutil_figlist_plot <- function(fig.list, fn) {
  if (!is.data.frame(fig.list)) return(fig.list)
  j <- match("plot", tolower(trimws(names(fig.list))))
  if (is.na(j)) {
    cat(sprintf("NOTE: %s - fig.list has no $plot column: every row is plotted.\n", fn))
    return(fig.list)
  }
  v <- toupper(trimws(as.character(fig.list[[j]])))
  keep <- !is.na(v) & v %in% c("TRUE", "1")
  cat(sprintf("NOTE: %s - %d of %d fig.list row(s) have $plot = TRUE or 1 and are plotted%s.\n", fn, sum(keep), length(keep),
              if (any(!keep)) "; the others are skipped" else ""))
  out <- fig.list[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}


#' Old fig.list $facet.label (a name format) read as $facet.label_format (internal)
#'
#' Until 2026-11-09 $facet.label held the species name format
#' (common_name, code4, ...). It is now $facet.label_format, and $facet.label
#' holds alternative labels. A fig.list with $facet.label but no
#' $facet.label_format, whose $facet.label cells are all name formats or
#' blank / "NA", has that column renamed (WARNING).
#' @keywords internal
#' @noRd
plotutil_figlist_labelformat <- function(fig.list, fn.name) {
  if (!is.data.frame(fig.list)) return(fig.list)
  std <- standardize.headers(names(fig.list))
  if (!"facet_label" %in% std || "facet_label_format" %in% std) return(fig.list)
  j <- which(std == "facet_label")[1]
  v <- tolower(trimws(gsub('"', "", as.character(fig.list[[j]]))))
  v <- v[!is.na(v) & nzchar(v) & v != "na"]
  fmts <- c("common_name", "scientific_name", "code4", "code6", "both", "common", "latin", "scientific")
  if (all(v %in% fmts | grepl("^label[0-9]*(_name)?$", v))) {                                    # name formats, or all blank / "NA"
    names(fig.list)[j] <- "facet.label_format"
    cat(sprintf("WARNING: %s - fig.list has $facet.label but no $facet.label_format%s - used as $facet.label_format (the new name); $facet.label is now for alternative labels.\n",
                fn.name, if (length(v)) sprintf(" (it holds name formats: %s)", paste(unique(v), collapse = ", ")) else ""))
  }
  fig.list
}


#' Text of one fig.list cell, "" when absent / NA / "NA" (internal)
#' @keywords internal
#' @noRd
plotutil_job_text <- function(job, name) {
  if (is.null(job) || !name %in% names(job)) return("")
  v <- trimws(as.character(job[[name]])[1])
  if (is.na(v) || toupper(v) == "NA") "" else v
}


#' Alternative panel labels from fig.list $facet.label (internal)
#'
#' \code{alt} is a ";" list: either \code{name=label} pairs (a name is matched
#' to a panel's name, its current label or one of \code{aka} (e.g. species
#' codes), ignoring case, spaces, dots and underscores), or labels in panel
#' order. Panels not given a label keep theirs. A
#' NOTE names pairs that match no panel or a count that doesn't match.
#' @param labels Named character vector: current labels, named by panel.
#' @return \code{labels} with the alternative labels in place.
#' @keywords internal
#' @noRd
plotutil_facet_relabel <- function(labels, alt, job.label, fn.name, aka = NULL) {
  alt <- if (length(alt) == 0 || is.na(alt[1])) "" else trimws(as.character(alt[1]))
  if (!nzchar(alt) || toupper(alt) == "NA") return(labels)
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  parts <- trimws(strsplit(alt, ";", fixed = TRUE)[[1]]); parts <- parts[nzchar(parts)]
  if (any(grepl("=", parts, fixed = TRUE))) {
    for (pr in parts) {
      kv <- trimws(strsplit(pr, "=", fixed = TRUE)[[1]])
      if (length(kv) < 2 || !nzchar(kv[2])) next
      i <- which(key(names(labels)) == key(kv[1]) | key(labels) == key(kv[1]) |
                   vapply(seq_along(labels), function(j) !is.null(aka) && key(kv[1]) %in% key(aka[[j]]), logical(1)))
      if (!length(i)) cat(sprintf("NOTE: %s - '%s': $facet.label '%s' matches no panel.\n", fn.name, job.label, kv[1]))
      labels[i] <- paste(kv[-1], collapse = "=")
    }
  } else {
    if (length(parts) != length(labels))
      cat(sprintf("NOTE: %s - '%s': $facet.label has %d label(s) for %d panel(s) - %s.\n", fn.name, job.label, length(parts),
                  length(labels), if (length(parts) < length(labels)) "the rest keep their names" else "the extra labels are not used"))
    n <- min(length(parts), length(labels))
    if (n) labels[seq_len(n)] <- parts[seq_len(n)]
  }
  labels
}


#' Saved-chart size from $plot.dimensions (internal)
#'
#' The value is taken from the function call, then the fig.list row
#' ($plot.dimensions, or the old spelling $plot.dimentions). Blank or "NA":
#' NULL (the plotopts plot.width / plot.height are used). A size name
#' (case and spaces ignored) or "<width> x <height>" in inches gives
#' c(width, height); anything else gives NULL with a NOTE.
#' @keywords internal
#' @noRd
plotutil_plot_dimensions <- function(job, inputs, job.label, fn.name, units = "in") {
  SIZES <- list("1/3 page" = c(6, 3.5), "1/2 page" = c(6.5, 4), "2/3 page" = c(6.5, 6), "1 page" = c(6.5, 7.5),
                "1/3 ppt" = c(6, 3), "1/2 ppt" = c(12, 3), "2/3 ppt" = c(8, 6), "1 ppt" = c(12, 6))
  v <- NULL
  for (nm in c("plot.dimensions", "plot.dimentions")) {
    if (is.null(v)) v <- plotutil_input_get(inputs, nm)
  }
  if (is.null(v)) for (nm in c("plot.dimensions", "plot.dimentions")) {
    t <- plotutil_job_text(job, nm)
    if (nzchar(t)) { v <- t; break }
  }
  v <- if (is.null(v)) "" else trimws(as.character(v)[1])
  if (is.na(v) || !nzchar(v) || toupper(v) == "NA") return(NULL)
  key <- function(x) gsub("\\s+", "", tolower(x))
  hit <- match(key(v), key(names(SIZES)))
  if (!is.na(hit)) return(SIZES[[hit]])
  ## "<width> x <height>": in ggsave.units (in, cm, mm), or with its own unit ("15 x 10 cm")
  m <- regmatches(key(v), regexec("^([0-9]*\\.?[0-9]+)(in|cm|mm)?x([0-9]*\\.?[0-9]+)(in|cm|mm)?$", key(v)))[[1]]
  if (length(m)) {
    u <- if (nzchar(m[5])) m[5] else if (nzchar(m[3])) m[3] else units
    return(plotutil_to_inch(c(as.numeric(m[2]), as.numeric(m[4])), u))
  }
  cat(sprintf("NOTE: %s - '%s': $plot.dimensions '%s' is not one of %s or \"<width> x <height>\" - the plotopts plot.width / plot.height are used.\n",
              fn.name, job.label, v, paste0('"', names(SIZES), '"', collapse = ", ")))
  NULL
}


#' Plot settings given under the old argument name (internal)
#'
#' \code{aes.default} (fig.list plot functions) and \code{plotopts}
#' (vegetation plots) were renamed \code{aes.plotopts} (2026-11-10). A call
#' that still uses an old name passes it through \code{...}; this returns
#' it (WARNING), or \code{NULL}.
#' @keywords internal
#' @noRd
plotutil_aes_legacy <- function(dots, fn) {
  if (!length(dots) || is.null(names(dots))) return(NULL)
  for (nm in c("aes.default", "plotopts")) {
    if (nm %in% names(dots) && !is.null(dots[[nm]])) {
      cat(sprintf("WARNING: %s - argument '%s' is now called aes.plotopts - used as aes.plotopts.\n", fn, nm))
      return(dots[[nm]])
    }
  }
  NULL
}


#' Font face of a plot text setting (internal)
#'
#' Returns the setting's face ("plain", "bold", "italic" or "bold.italic",
#' case ignored), or \code{default} when it is missing, blank or not a face
#' (e.g. a plotopts table saved before the *.face rows were added).
#' @keywords internal
#' @noRd
plotutil_face <- function(v, default = "bold") {
  v <- if (is.null(v) || !length(v)) NA_character_ else tolower(trimws(as.character(v[1])))
  if (!is.na(v) && v %in% c("plain", "bold", "italic", "bold.italic")) v else default
}


#' Number from a plot setting, or a default (internal)
#'
#' For optional settings that may be missing from an older plotopts table.
#' @keywords internal
#' @noRd
plotutil_num <- function(v, default) {
  v <- suppressWarnings(as.numeric(if (is.null(v) || !length(v)) NA else v[1]))
  if (is.na(v)) default else v
}


#' plot.zero setting: draw zero values? (internal)
#'
#' TRUE / T / YES / 1 (case ignored) = zero values are drawn; anything else,
#' blank or missing = they are not (the default).
#' @keywords internal
#' @noRd
plotutil_plot_zero <- function(v) {
  v <- if (is.null(v) || !length(v)) "" else toupper(trimws(as.character(v[1])))
  !is.na(v) && v %in% c("TRUE", "T", "YES", "Y", "1")
}


#' plot.zero for one data set of a plot (internal)
#'
#' For plots with several data sets: \code{plot.zero_<name>}, else
#' \code{plot.zero}, taken from the function call, then the fig.list row,
#' then plotopts (a data set's own setting wins over \code{plot.zero} at
#' the same level). Nothing set: FALSE (zeros not drawn).
#' @keywords internal
#' @noRd
plotutil_zero_set <- function(name, inputs, job, plotopts.get) {
  keys <- c(paste0("plot.zero_", name), "plot.zero")
  given <- function(v) !(is.null(v) || !length(v) || is.na(v[1]) || !nzchar(trimws(as.character(v[1]))) ||
                           toupper(trimws(as.character(v[1]))) == "NA")
  for (k in keys) { v <- plotutil_input_get(inputs, k); if (given(v)) return(plotutil_plot_zero(v)) }
  for (k in keys) { v <- plotutil_job_text(job, k); if (given(v)) return(plotutil_plot_zero(v)) }
  for (k in keys) { v <- tryCatch(plotopts.get(k), error = function(e) NA); if (given(v)) return(plotutil_plot_zero(v)) }
  FALSE
}


#' Recode species names to common_name, keeping 40kHzMyo as "40khzmyo"
#'
#' Internal. \code{batz.batusa_recode.names()} looks values up in the NABAT
#' frequency class table first, which turns \code{40KHzMyo} / \code{40kMyo}
#' into "Unidentifiable Myotis Species". The observation and first/last
#' plots draw 40kHzMyo as its own bar or crossbar, so those values are kept
#' as \code{"40khzmyo"} and everything else is recoded to common_name.
#' @param x Character vector of species names or codes.
#' @return Character vector, same length as \code{x}.
#' @keywords internal
#' @noRd
plotutil_recode_keep40k <- function(x) {
  x <- as.character(x)
  k <- gsub("[^a-z0-9]", "", tolower(trimws(x))) %in% c("40khzmyo", "40kmyo")
  out <- x
  if (any(!k)) out[!k] <- batz.batusa_recode.names(x[!k], batname.format.out = "common_name")
  out[k] <- "40khzmyo"
  out
}


#' Fit a top/bottom legend to the saved width, then save (internal)
#'
#' Used by every plot function in place of \code{ggplot2::ggsave()}. When the
#' legend is at the top or bottom and is wider than the saved image, the
#' legends are first stacked (one under the other) and then each legend's
#' keys are wrapped over 2, 3, ... lines (up to 8) until it fits. The saved
#' height grows by the extra legend height, so the panels keep their size.
#' The legend is measured on the same kind of PNG device that saves the plot.
#' Colour bars (continuous legends) are not wrapped. ggplot2's warning
#' "no non-missing arguments to max; returning -Inf" (a facet with no bars in
#' a side-by-side bar layer) is not shown.
#' @param filename,plot,width,height,units,dpi,... As for \code{ggplot2::ggsave()}.
#' @return Invisibly, a list: \code{$plot} (the plot as saved), \code{$width},
#'   \code{$height} (in \code{units}) and \code{$legend.rows}.
#' @keywords internal
#' @noRd
plotutil_ggsave <- function(filename, plot, width, height, units = "in", dpi = 300, space = NULL, ...) {
  ## a facet with no bars in a dodged layer makes ggplot2 warn "no non-missing
  ## arguments to max; returning -Inf" (once per layer) - harmless, so not shown
  quiet <- function(expr) withCallingHandlers(expr, warning = function(w) {
    if (grepl("no non-missing arguments to max", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
  })
  fit <- quiet(tryCatch(plotutil_legend_fit(plot, width, height, units, dpi),
                        error = function(e) list(plot = plot, height = height, rows = NA)))
  out <- fit$plot
  if (!is.null(space)) {                                          # same panel size / place in every plot (plotutil_space)
    gt <- quiet(tryCatch(plotutil_space(fit$plot, width, fit$height, units, dpi, space),
                         error = function(e) { cat(sprintf("NOTE: plot spacing not applied (%s).\n", conditionMessage(e))); NULL }))
    if (!is.null(gt)) out <- gt
  }
  quiet(ggplot2::ggsave(filename, plot = out, width = width, height = fit$height, units = units, dpi = dpi, ...))
  invisible(list(plot = fit$plot, width = width, height = fit$height, legend.rows = fit$rows))
}

#' Fixed space around the panels, so plots of different kinds line up (internal)
#'
#' Pads the plot's left axis (labels + title), right axis (labels + title,
#' also when the plot has no right axis) and the area under the X axis
#' title (legend + caption) to the same width / height, and wraps the facet
#' panel titles to the panel width, so a batz.plot.bar_activity.site and a
#' batz.plot.barline_meancalls.weather plot of the same size have panels of
#' the same size in the same place. \code{space} is a list with
#' \code{left}, \code{right}, \code{bottom}: \code{"AUTO"} (room for
#' 4-digit labels and a blank line + one title line on the left, 2-digit labels and one
#' title line on the right, a one-row legend and a 2-line caption below),
#' a number (in \code{units}) or \code{"NONE"} (no padding). A side that
#' needs more than its space keeps what it needs (NOTE). \code{space$caption.size}:
#' caption text size used for the AUTO bottom space (default 8).
#' @return A gtable to save with ggsave().
#' @keywords internal
#' @noRd
plotutil_space <- function(plot, width, height, units = "in", dpi = 300, space = list()) {
  to.in <- switch(tolower(units), "in" = 1, "cm" = 1 / 2.54, "mm" = 1 / 25.4, "px" = 1 / dpi, 1)
  w.in <- width * to.in; h.in <- height * to.in
  tf <- tempfile(fileext = ".png")
  if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(tf, width = w.in, height = h.in, units = "in", res = dpi)
  else grDevices::png(tf, width = w.in, height = h.in, units = "in", res = dpi)
  on.exit({ grDevices::dev.off(); unlink(tf) })
  wd <- function(u) vapply(seq_along(u), function(i) grid::convertWidth(u[i], "in", valueOnly = TRUE), numeric(1))
  ht <- function(u) vapply(seq_along(u), function(i) grid::convertHeight(u[i], "in", valueOnly = TRUE), numeric(1))
  ## the three areas of a built plot, in inches
  areas <- function(gt) {
    lay <- gt$layout; pan <- lay[grepl("^panel", lay$name), , drop = FALSE]
    xl <- lay[lay$name == "xlab-b", , drop = FALSE]
    nc <- length(gt$widths); nr <- length(gt$heights)
    w <- wd(gt$widths); h <- ht(gt$heights)
    c(left = sum(w[seq_len(min(pan$l) - 1)][-1]),                 # columns before the first panel (not the outer margin)
      right = if (max(pan$r) < nc - 1) sum(w[(max(pan$r) + 1):(nc - 1)]) else 0,
      bottom = if (nrow(xl) && xl$b[1] < nr - 1) sum(h[(xl$b[1] + 1):(nr - 1)]) else 0)
  }
  th <- plot$theme
  cap.size <- suppressWarnings(as.numeric(space$caption.size)); if (!length(cap.size) || is.na(cap.size)) cap.size <- 8
  ## AUTO: the same areas of a stand-in plot drawn with this plot's theme
  dummy <- ggplot2::ggplot(data.frame(x = c("a", "b"), y = c(1, 2), f = c("A", "B")), ggplot2::aes(x, y, fill = f)) +
    ggplot2::geom_col() +
    ggplot2::scale_y_continuous(name = "\nY", breaks = c(1, 2), labels = c("0", "0000"),   # bar plots put a blank line before the Y title
                                sec.axis = ggplot2::sec_axis(~ ., name = "Y", breaks = c(1, 2), labels = c("0", "00"))) +
    ggplot2::labs(x = "X", fill = "Legend", caption = "Caption\nCaption") + th +
    ggplot2::theme(legend.position = "bottom", plot.caption = ggplot2::element_text(size = cap.size))
  cs <- th$plot.caption$size                                      # a caption size set for this plot (not theme_bw's rel(0.8))
  if (is.numeric(cs) && !inherits(cs, "rel")) dummy <- dummy + ggplot2::theme(plot.caption = ggplot2::element_text(size = cs))
  auto <- areas(ggplot2::ggplotGrob(dummy))
  want <- function(k) {
    v <- space[[k]]
    if (is.null(v) || !length(v) || is.na(v[1]) || !nzchar(trimws(as.character(v[1]))) || toupper(trimws(v[1])) == "AUTO") return(auto[[k]])
    if (toupper(trimws(v[1])) %in% c("NONE", "FALSE", "NA")) return(NA_real_)
    n <- suppressWarnings(as.numeric(v[1]))
    if (is.na(n)) { cat(sprintf("NOTE: space.%s '%s' is not AUTO, NONE or a number - AUTO used.\n", k, v[1])); return(auto[[k]]) }
    n * to.in
  }
  res <- c(left = want("left"), right = want("right"), bottom = want("bottom"))

  ## facet panel titles wrapped to the panel width (same in every plot with the same space)
  if (inherits(plot$facet, "FacetWrap")) {
    gt0 <- ggplot2::ggplotGrob(plot); a0 <- areas(gt0)
    pan <- gt0$layout[grepl("^panel", gt0$layout$name), , drop = FALSE]
    w0 <- wd(gt0$widths); nul <- vapply(seq_along(gt0$widths), function(i) grid::unitType(gt0$widths[i]) == "null", logical(1))
    extra <- sum(pmax(0, (res - a0)[c("left", "right")]), na.rm = TRUE)
    pw <- (w.in - sum(w0[!nul]) - extra) / max(1, sum(nul))
    st <- tryCatch(ggplot2::calc_element("strip.text.x.top", th), error = function(e) NULL)
    if (is.null(st)) st <- tryCatch(ggplot2::calc_element("strip.text", th), error = function(e) NULL)
    fs <- if (!is.null(st$size)) st$size else 8.8
    fam <- if (!is.null(st$family) && nzchar(st$family)) st$family else ""
    fc <- if (!is.null(st$face)) switch(st$face, bold = 2, italic = 3, bold.italic = 4, 1) else 1
    gp <- grid::gpar(fontsize = fs, fontfamily = fam, fontface = fc)
    fits <- function(x) grid::convertWidth(grid::grobWidth(grid::textGrob(x, gp = gp)), "in", valueOnly = TRUE) <= pw - 0.1
    wrap1 <- function(x) {
      if (is.na(x) || fits(x)) return(x)
      words <- strsplit(x, " ", fixed = TRUE)[[1]]; lines <- character(0); cur <- ""
      for (wd1 in words) { tryx <- if (nzchar(cur)) paste(cur, wd1) else wd1
        if (nzchar(cur) && !fits(tryx)) { lines <- c(lines, cur); cur <- wd1 } else cur <- tryx }
      paste(c(lines, cur), collapse = "\n")
    }
    if (pw > 0.3) plot$facet$params$labeller <- ggplot2::as_labeller(function(v) vapply(as.character(v), wrap1, character(1)))
  }

  gt <- ggplot2::ggplotGrob(plot); act <- areas(gt)
  over <- names(res)[!is.na(res) & act > res + 0.005]
  if (length(over))
    cat(sprintf("NOTE: plot spacing - %s needs more room than its space (%s in) - the panels are smaller than in plots that fit; set space.%s to %s in both plot types to line them up.\n",
                paste(over, collapse = ", "), paste(sprintf("%.2f", res[over]), collapse = ", "),
                c(left = "yaxe.left", right = "yaxe.right", bottom = "legend")[[over[1]]], format(round(act[over[1]] / to.in, 2))))
  pad <- stats::setNames(pmax(0, res - act), names(res)); pad[is.na(pad)] <- 0
  nc <- length(gt$widths); nr <- length(gt$heights)
  if (pad[["bottom"]] > 0) gt <- gtable::gtable_add_rows(gt, grid::unit(pad[["bottom"]], "in"), pos = nr - 1)
  if (pad[["right"]] > 0) gt <- gtable::gtable_add_cols(gt, grid::unit(pad[["right"]], "in"), pos = nc - 1)
  if (pad[["left"]] > 0) gt <- gtable::gtable_add_cols(gt, grid::unit(pad[["left"]], "in"), pos = 1)
  gt
}

#' @rdname plotutil_ggsave
#' @keywords internal
#' @noRd
plotutil_legend_fit <- function(plot, width, height, units = "in", dpi = 300) {
  same <- list(plot = plot, height = height, rows = NA)
  if (!inherits(plot, "ggplot") || inherits(plot, "patchwork")) return(same)
  pos <- plot$theme$legend.position
  if (is.null(pos)) pos <- ggplot2::theme_get()$legend.position
  if (!is.character(pos) || !(pos[1] %in% c("top", "bottom"))) return(same)
  to.in <- switch(tolower(units), "in" = 1, "cm" = 1 / 2.54, "mm" = 1 / 25.4, "px" = 1 / dpi, 1)
  w.in <- width * to.in; h.in <- height * to.in

  measure <- function(p) {                       # legend box width / height in inches
    ## measured on the same kind of device ggsave() writes the PNG with, so the
    ## text widths match the saved file (a pdf device measures text narrower)
    tf <- tempfile(fileext = ".png")
    if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(tf, width = w.in, height = h.in, units = "in", res = dpi)
    else grDevices::png(tf, width = w.in, height = h.in, units = "in", res = dpi)
    on.exit({ grDevices::dev.off(); unlink(tf) })
    g <- ggplot2::ggplotGrob(p)
    i <- grep("^guide-box", g$layout$name)
    i <- i[!vapply(g$grobs[i], inherits, logical(1), "zeroGrob")]
    if (length(i) == 0) return(c(0, 0))
    gb <- g$grobs[[i[1]]]
    c(grid::convertWidth(sum(gb$widths), "in", valueOnly = TRUE),
      grid::convertHeight(sum(gb$heights), "in", valueOnly = TRUE))
  }
  avail <- w.in - 0.3                            # left/right plot margins
  m0 <- measure(plot)
  if (m0[1] <= avail) return(same)

  ## legend aesthetics drawn as keys (not colour bars)
  b <- ggplot2::ggplot_build(plot)
  aes.keys <- character(0)
  for (sc in b$plot$scales$scales) {
    a <- intersect(sc$aesthetics, c("fill", "colour", "color", "shape", "linetype", "alpha", "size"))[1]
    if (is.na(a) || !sc$is_discrete()) next
    gd <- sc$guide
    if (identical(gd, "none") || isFALSE(gd)) next
    aes.keys <- c(aes.keys, if (a == "color") "colour" else a)
  }
  old.guide <- function(a) {                     # guide set with guides() or in the scale
    gl <- plot$guides
    if (inherits(gl, "ggproto") && !is.null(gl$guides)) gl <- gl$guides
    gd <- if (is.list(gl)) gl[[a]] else NULL
    if (is.null(gd)) gd <- plot$scales$get_scales(a)$guide
    gd
  }
  wrap <- function(n) {
    p <- plot + ggplot2::theme(legend.box = "vertical")
    gl <- list()
    for (a in unique(aes.keys)) {
      gd <- old.guide(a)
      if (inherits(gd, "ggproto") && !is.null(gd$params)) {            # ggplot2 >= 3.5
        if (!inherits(gd, "GuideLegend")) next
        gd$params$nrow <- n; gd$params$ncol <- NULL; gd$params$byrow <- TRUE
      } else if (is.list(gd) && inherits(gd, "guide")) {               # ggplot2 < 3.5
        if (!inherits(gd, "legend")) next
        gd$nrow <- n; gd$ncol <- NULL; gd$byrow <- TRUE
      } else if (is.null(gd) || identical(gd, "legend")) {
        gd <- ggplot2::guide_legend(nrow = n, byrow = TRUE)
      } else next
      gl[[a]] <- gd
    }
    if (length(gl)) p <- p + do.call(ggplot2::guides, gl)
    p
  }
  best <- NULL
  for (n in 1:8) {                               # n = 1: legends stacked, keys on one line
    p <- wrap(n)
    m <- measure(p)
    best <- list(plot = p, m = m, rows = n)
    if (m[1] <= avail) break
  }
  extra <- max(0, best$m[2] - m0[2]) / to.in
  list(plot = best$plot, height = height + extra, rows = best$rows)
}


#' Size bar labels so they are as wide as one bar (internal)
#'
#' The panel width of the finished plot is measured at the saved size; one
#' bar is \code{bar.width} of the space between two X-axis categories (a
#' discrete axis has \code{n.x} categories plus 0.6 on each side). The text
#' size is set so the widest label is as wide as one bar, but never larger
#' than \code{max.pt} or smaller than \code{min.pt} (points).
#' @param g Finished ggplot.
#' @param layer The layer number of the label (geom_text) layer.
#' @param labels Character vector of the labels drawn.
#' @param n.x Number of X-axis categories.
#' @param bar.width Width of one bar, in X-axis units (e.g. 0.9, or 0.9 / 3
#'   for three grouped bars).
#' @param width,height Saved size in inches.
#' @param max.pt,min.pt Largest and smallest text size (pt).
#' @return The plot with the layer's text size set. Attribute
#'   \code{"label.pt"} holds the size used (pt).
#' @keywords internal
#' @noRd
plotutil_label_fit <- function(g, layer, labels, n.x, bar.width, width, height, max.pt = 10, min.pt = 4) {
  labels <- as.character(labels[!is.na(labels) & nzchar(labels)])
  if (!length(labels) || !is.finite(bar.width) || bar.width <= 0) return(g)
  grDevices::pdf(NULL, width = width, height = height)
  on.exit(grDevices::dev.off())
  gt <- ggplot2::ggplotGrob(g)
  panel.w <- width - sum(vapply(seq_along(gt$widths), function(i)
    grid::convertWidth(gt$widths[i], "in", valueOnly = TRUE), numeric(1)))     # panel column = "null" unit = 0
  ncol.panels <- length(unique(gt$layout$l[grepl("^panel", gt$layout$name)]))
  panel.w <- panel.w / max(1, ncol.panels)
  bar.in <- panel.w * bar.width / (n.x + 1.2)
  w10 <- max(vapply(labels, function(l)
    grid::convertWidth(grid::grobWidth(grid::textGrob(l, gp = grid::gpar(fontsize = 10))), "in", valueOnly = TRUE), numeric(1)))
  pt <- min(max.pt, max(min.pt, 10 * bar.in / w10))
  g$layers[[layer]]$aes_params$size <- pt / ggplot2::.pt
  attr(g, "label.pt") <- pt
  g
}


#' Read dates written as MM/DD/YYYY, YYYY-MM-DD, MM/DD/YY or YYYYMMDD (internal)
#' @param x Vector of dates (Date or text).
#' @return Date vector; NA where none of the formats fit.
#' @keywords internal
#' @noRd
plotutil_parse_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- trimws(as.character(x))
  out <- as.Date(rep(NA_character_, length(x)))
  for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y", "%Y%m%d")) {
    still.na <- is.na(out) & !is.na(x) & nzchar(x)
    if (!any(still.na)) break
    out[still.na] <- as.Date(x[still.na], format = fmt)
  }
  out
}

#' Raw detections (one row per call file) to nightly counts (internal)
#'
#' Used by \code{batz.plot.bar_activity.site()}. A \code{data} that has an
#' \code{$observation.count} (or old \code{$obs}) column is a plot frame and
#' is returned with only the \code{spp.id} / \code{groupby.date} columns
#' renamed to \code{$spp.id} / \code{$date}. Any other \code{data} is read as
#' raw detections, each row one detection: blank species become
#' \code{"NOID"}; with \code{trim.noid = TRUE} \code{"NoID"} rows are removed;
#' rows are counted per species, night and group (\code{$group}, else
#' \code{$aru.name}, else one group \code{"all"}), and an
#' \code{"All Detections"} row per night and group holds the total.
#' @return Data frame with \code{$spp.id}, \code{$date} (YYYY-MM-DD),
#'   \code{$group}, \code{$observation.count} (raw input), or \code{data}.
#' @keywords internal
#' @noRd
plotutil_observations_raw <- function(data, spp.id = "spp.id", groupby.date = "date", trim.noid = FALSE, fn = "") {
  std <- standardize.headers(names(data))
  find <- function(v) match(standardize.headers(v), std)
  rename.to <- function(df, from, to) {
    i <- find(from)
    if (!is.na(i) && standardize.headers(from) != standardize.headers(to)) {
      df <- df[, standardize.headers(names(df)) != standardize.headers(to), drop = FALSE]
      names(df)[standardize.headers(names(df)) == standardize.headers(from)][1] <- to
    }
    df
  }
  if (any(c("observation_count", "observations_count", "obs") %in% std)) {        # plot frame
    data <- util_count.header(data, fn)
    data <- rename.to(data, spp.id, "spp.id")
    return(rename.to(data, groupby.date, "date"))
  }
  i.s <- find(spp.id)
  if (is.na(i.s)) stop(sprintf("%s: `data` has no $observation.count, so each row is read as one detection, but the species column spp.id = \"%s\" is not in it.",
                               fn, spp.id), call. = FALSE)
  i.d <- find(groupby.date)
  if (is.na(i.d)) {
    alt <- c("date.monitoringnight", "monnight", "monitoringnight", "date-12", "date")
    hit <- alt[!is.na(find(alt))][1]
    if (is.na(hit)) stop(sprintf("%s: the monitoring-night column groupby.date = \"%s\" is not in `data`.", fn, groupby.date), call. = FALSE)
    cat(sprintf("NOTE: %s - groupby.date = \"%s\" not in data: \"%s\" used.\n", fn, groupby.date, hit))
    i.d <- find(hit)
  }
  sp <- trimws(as.character(data[[i.s]]))
  sp[is.na(sp) | !nzchar(sp)] <- "NOID"
  keep <- rep(TRUE, length(sp))
  if (isTRUE(trim.noid)) {
    keep <- toupper(sp) != "NOID"
    cat(sprintf("NOTE: %s - trim.noid = TRUE: %d NoID row(s) removed.\n", fn, sum(!keep)))
  }
  dd <- plotutil_parse_date(data[[i.d]])
  if (any(is.na(dd) & keep)) cat(sprintf("NOTE: %s - %d row(s) with a date that cannot be read were dropped.\n", fn, sum(is.na(dd) & keep)))
  keep <- keep & !is.na(dd)
  if (!any(keep)) stop(fn, ": no detections left in `data`.", call. = FALSE)
  i.g <- find("group"); if (is.na(i.g)) i.g <- find("aru.name")
  grp <- if (is.na(i.g)) rep("all", nrow(data)) else as.character(data[[i.g]])
  d <- data.frame(spp.id = sp[keep], date = format(dd[keep]), group = grp[keep], n = 1, stringsAsFactors = FALSE)
  by.spp <- stats::aggregate(n ~ spp.id + date + group, data = d, FUN = sum)
  by.all <- stats::aggregate(n ~ date + group, data = d, FUN = sum)
  by.all$spp.id <- "All Detections"
  out <- rbind(by.all[c("spp.id", "date", "group", "n")], by.spp[c("spp.id", "date", "group", "n")])
  names(out)[4] <- "observation.count"
  cat(sprintf("NOTE: %s - `data` has no $observation.count: each of its %d row(s) is one detection, counted per night (%d night(s)), species and %s.\n",
              fn, sum(keep), length(unique(d$date)), if (is.na(i.g)) "one group \"all\"" else paste0("$", names(data)[i.g])))
  out
}


#' Read aes.plotopts given as a data frame, a CSV path or a pooled workbook (internal)
#'
#' \code{aes.plotopts} can be:
#' \itemize{
#'   \item a data frame (used as it is);
#'   \item the path to one settings CSV, e.g.
#'     \verb{acme_pltop.heatmap_aru.time.csv};
#'   \item the path to an Excel workbook (.xlsx / .xls), e.g. the pooled file
#'     from \code{batz.generate_plotopts()} or Batz_reference_db: the tab
#'     \verb{pltop.<function name without batz. / batz.plot.>} is read (a workbook
#'     with one tab not named \code{pltop.*}: that tab, NOTE). No such tab:
#'     the built-in settings are used (NOTE). A second element names another
#'     tab, e.g. \code{c("file.xlsx", "my.settings")} (missing: error);
#'   \item a named list of data frames (e.g. read from a pooled workbook):
#'     the element named after the tab or the function (case ignored; a tab
#'     named before the function was renamed is read too, NOTE); none:
#'     the built-in settings are used (NOTE). An unnamed list is an error.
#' }
#' Every cell is read as text, blanks as \code{""}. \code{NULL} stays
#' \code{NULL} (the built-in settings are then used).
#' @param x The \code{aes.plotopts} argument.
#' @param fn Plot function name, e.g. \code{"batz.plot.heatmap_aru.time"}.
#' @keywords internal
#' @noRd
plotutil_read_plotopts <- function(x, fn) {
  if (is.null(x)) return(x)
  ## headings in any spelling (batz.prep_load.files() makes default.value default_value)
  if (is.data.frame(x)) return(canonicalize.headers(x, c("category", "parameter", "default.value", "override.value", "notes"))$df)
  tab <- plotutil_tab(fn)   # batz.plot.x -> pltop.x; batz.generate_x -> pltop.generate_x
  old <- plotutil_old_tab(tab)                                  # tab name before the function was renamed
  txt <- function(d) {
    d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
    for (cl in names(d)) { v <- gsub("\r\n?", "\n", as.character(d[[cl]])); v[is.na(v)] <- ""; d[[cl]] <- v }   # Excel line breaks
    d[rowSums(d != "") > 0, , drop = FALSE]
  }
  if (is.list(x)) {
    if (is.null(names(x)) || !any(nzchar(names(x))))
      stop(fn, ": aes.plotopts is a list with no names - name it with the sheet names (names(x) <- readxl::excel_sheets(file)), or give the .xlsx path.", call. = FALSE)
    k <- names(x)[tolower(names(x)) %in% tolower(c(tab, fn))]
    if (!length(k) && length(k <- names(x)[tolower(names(x)) %in% tolower(old)]))
      cat(sprintf("NOTE: %s - aes.plotopts table %s (old name of %s) is used.\n", fn, k[1], tab))
    if (!length(k)) {
      cat(sprintf("NOTE: %s - aes.plotopts has no %s table (it has: %s) - the built-in settings are used. Add it with batz.generate_plotopts(\"%s\", file.format = \"xlsx\").\n",
                  fn, tab, paste(names(x), collapse = ", "), fn))
      return(NULL)
    }
    return(plotutil_read_plotopts(x[[k[1]]], fn))
  }
  if (!is.character(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(x[1])))
    stop(fn, ": aes.plotopts must be a data frame, the path to a settings .csv file or the path to a pooled .xlsx file.", call. = FALSE)
  f <- trimws(x[1])
  if (!file.exists(f)) stop(fn, ": aes.plotopts file not found: ", f, call. = FALSE)
  if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) {
    sh <- readxl::excel_sheets(f)
    want <- if (length(x) > 1 && !is.na(x[2]) && nzchar(trimws(x[2]))) trimws(x[2]) else tab
    hit <- sh[tolower(sh) == tolower(want)]
    if (!length(hit) && identical(want, tab)) hit <- sh[tolower(sh) %in% tolower(old)]
    if (!length(hit)) {
      if (length(x) >= 2) stop(fn, ": ", basename(f), " has no tab '", want, "'. Tabs: ", paste(sh, collapse = ", "), call. = FALSE)
      if (length(sh) == 1 && !grepl("^pltop\\.", sh, ignore.case = TRUE)) {
        cat(sprintf("NOTE: %s - %s has no tab %s - its only tab '%s' is used.\n", fn, basename(f), want, sh))
        hit <- sh
      } else {
        cat(sprintf("NOTE: %s - %s has no tab %s (it has: %s) - the built-in settings are used. Add it with batz.generate_plotopts(\"%s\", file.format = \"xlsx\").\n",
                    fn, basename(f), want, paste(sh, collapse = ", "), fn))
        return(NULL)
      }
    }
    d <- readxl::read_excel(f, sheet = hit[1], col_types = "text", .name_repair = "minimal")
    cat(sprintf("NOTE: %s - aes.plotopts read from %s, tab %s.\n", fn, basename(f), hit[1]))
    return(txt(d))
  }
  if (!grepl("\\.csv$", f, ignore.case = TRUE)) warning(fn, ": aes.plotopts file is not .csv / .xlsx - read as a CSV: ", basename(f), call. = FALSE)
  d <- utils::read.csv(f, check.names = FALSE, colClasses = "character", na.strings = character(0),
                       fileEncoding = "UTF-8-BOM")
  cat(sprintf("NOTE: %s - aes.plotopts read from %s.\n", fn, basename(f)))
  txt(d)
}


#' Settings tab of a function (internal)
#'
#' \verb{pltop.<function name without batz. / batz.plot.>}. Excel allows 31
#' characters: a longer name goes without \verb{generate_}
#' (\verb{pltop.appendix.batphoto}).
#' @param fn Function name.
#' @keywords internal
#' @noRd
plotutil_tab <- function(fn) {
  tab <- paste0("pltop.", sub("^batz\\.(plot\\.)?", "", fn))
  if (nchar(tab) > 31) sub("^pltop\\.generate_", "pltop.", tab) else tab
}


#' Old name of a settings tab, for settings files made before the function was renamed (internal)
#' @param tab \verb{pltop.<function>} tab name.
#' @keywords internal
#' @noRd
plotutil_old_tab <- function(tab) switch(tolower(tab),
  "pltop.generate_appendix.aru" = "pltop.generate_aru.appendix",
  "pltop.generate_appendix.capture" = "pltop.generate_capture.appendix",
  character(0))


#' Is a fig.list $plot.type this function's? (internal)
#'
#' \code{$plot.type} is the plot function name without \code{batz.plot.}
#' (e.g. \code{"heatmap_aru.time"}); the full name is also accepted. Case,
#' spaces at the ends and a leading \code{batz.plot.} are ignored. The old
#' plot types (e.g. \code{"sm4.heatmap"}) are still read, with a NOTE.
#' @param v The \code{$plot.type} value.
#' @param fn Plot function name.
#' @keywords internal
#' @noRd
plotutil_plot_type_ok <- function(v, fn) {
  v <- tolower(trimws(as.character(v)))
  if (!length(v) || is.na(v[1])) return(FALSE)
  v <- sub("^batz\\.plot\\.", "", v[1])
  new <- tolower(sub("^batz\\.plot\\.", "", fn))
  if (identical(v, new)) return(TRUE)
  old <- PLOTUTIL_PLOT_TYPE_OLD[[fn]]
  if (!is.null(old) && v %in% old) {
    cat(sprintf("NOTE: %s - $plot.type '%s' is the old name - now '%s' (still read).\n", fn, v, new))
    return(TRUE)
  }
  FALSE
}

#' Old fig.list $plot.type values, by plot function (internal)
#' @keywords internal
#' @noRd
PLOTUTIL_PLOT_TYPE_OLD <- list(
  batz.plot.bar_activity.community   = "bar.bat.group",
  batz.plot.heatmap_activity.site    = "heat.site.species",
  batz.plot.bar_activity.site        = "call.observations",
  batz.plot.barfloat_detect.1st.last = "bat.detection",
  batz.plot.heatmap_activity.species = "activity.heatmap",
  batz.plot.heatmap_aru.time         = "sm4.heatmap"
)


#' X-axis label dates from fig.list $date.interval (internal)
#'
#' \code{$date.interval}: dates separated by ";" (or ","), e.g.
#' \code{"6/26/2026; 7/1/2026; 7/15/2026"}, read as m/d/Y, Y-m-d or m/d/y.
#' The dates within \code{date.start} to \code{date.end} are the X-axis
#' labels, sorted, duplicates dropped; they replace \code{$xaxe.interval}.
#' Dates outside the window or not readable are dropped (NOTE). When it
#' holds a readable date, \code{$xaxe.interval} is ignored (no date within
#' the window: no labels, NOTE). Blank or no readable date: \code{NULL},
#' and \code{$xaxe.interval} is used.
#' @param v The \code{$date.interval} value.
#' @param date.start,date.end The plot's date window (Date).
#' @param job.label Plot name, for messages.
#' @keywords internal
#' @noRd
plotutil_date_interval <- function(v, date.start, date.end, job.label) {
  v <- if (is.null(v) || !length(v) || is.na(v[1])) "" else trimws(as.character(v[1]))
  if (!nzchar(v) || toupper(v) == "NA") return(NULL)
  x <- trimws(unlist(strsplit(v, "[;,]")))
  x <- x[nzchar(x)]
  d <- as.Date(rep(NA_character_, length(x)))
  for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y")) {
    na <- is.na(d)
    if (!any(na)) break
    p <- as.Date(x, format = fmt)
    ok <- na & !is.na(p) & (fmt != "%m/%d/%Y" | grepl("/[0-9]{4}$", x))
    d[ok] <- p[ok]
  }
  if (any(is.na(d))) cat(sprintf("NOTE: '%s' - $date.interval: not a date (m/d/Y or Y-m-d), left out: %s\n",
                                 job.label, paste(x[is.na(d)], collapse = ", ")))
  d <- d[!is.na(d)]
  lo <- if (length(date.start) && !is.na(date.start[1])) as.Date(date.start[1]) else as.Date(-Inf)   # blank window end: open
  hi <- if (length(date.end) && !is.na(date.end[1])) as.Date(date.end[1]) else as.Date(Inf)
  date.start <- lo; date.end <- hi
  out <- d[d < date.start | d > date.end]
  if (length(out)) cat(sprintf("NOTE: '%s' - $date.interval: outside %s to %s, left out: %s\n",
                               job.label, format(date.start), format(date.end), paste(format(out), collapse = ", ")))
  if (!length(d)) {                                   # nothing readable: as blank
    cat(sprintf("NOTE: '%s' - $date.interval has no readable date - $xaxe.interval used.\n", job.label))
    return(NULL)
  }
  d <- sort(unique(d[d >= date.start & d <= date.end]))
  if (!length(d)) cat(sprintf("NOTE: '%s' - $date.interval has no date within the plot window - no X-axis date labels ($xaxe.interval ignored).\n", job.label))
  d
}


#' Excel dates and times in a fig.list as text (internal)
#'
#' A fig.list read from Excel can hold dates and times as Excel values:
#' \itemize{
#'   \item date-time cells (POSIXct): a time on its own (Excel's day
#'     1899-12-30 / 1899-12-31) becomes \code{"HH:MM"}, otherwise
#'     \code{"YYYY-MM-DD"} (with \code{" HH:MM"} when not midnight);
#'   \item Date cells: \code{"YYYY-MM-DD"};
#'   \item numbers stored as text in the date columns (\code{$date.start},
#'     \code{$date.end}, \code{$date.interval}): an Excel day number
#'     (e.g. \code{46198} = 2026-06-25) becomes \code{"YYYY-MM-DD"};
#'   \item numbers between 0 and 1 in the time columns (\code{$time.start},
#'     \code{$time.end}): a fraction of a day (e.g. \code{0.8333} = 20:00)
#'     becomes \code{"HH:MM"}.
#' }
#' @keywords internal
#' @noRd
plotutil_excel_datetime <- function(fig.list) {
  if (!is.data.frame(fig.list)) return(fig.list)
  for (cl in names(fig.list)) {
    v <- fig.list[[cl]]
    if (inherits(v, "POSIXt")) {
      u <- format(v, "%Y-%m-%d", tz = "UTC"); t <- format(v, "%H:%M", tz = "UTC")
      out <- ifelse(u %in% c("1899-12-30", "1899-12-31"), t, ifelse(t == "00:00", u, paste(u, t)))
      out[is.na(v)] <- NA
      fig.list[[cl]] <- out
    } else if (inherits(v, "Date")) {
      out <- format(v); out[is.na(v)] <- NA; fig.list[[cl]] <- out
    }
  }
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  for (cl in intersect(c("date.start", "date.end", "date.interval"), names(fig.list))) {
    v <- as.character(fig.list[[cl]]); n <- num(v)
    ok <- !is.na(n) & n > 20000 & n < 80000 & grepl("^[0-9.]+$", trimws(v))    # Excel day numbers (1954 - 2118)
    v[ok] <- format(as.Date(floor(n[ok]), origin = "1899-12-30"))
    fig.list[[cl]] <- v
  }
  for (cl in intersect(c("time.start", "time.end"), names(fig.list))) {
    v <- as.character(fig.list[[cl]]); n <- num(v)
    ok <- !is.na(n) & n >= 0 & n < 1 & grepl("^[0-9.]+$", trimws(v))
    m <- round(n[ok] * 1440)
    v[ok] <- sprintf("%02d:%02d", (m %/% 60) %% 24, m %% 60)
    fig.list[[cl]] <- v
  }
  fig.list
}


#' Text settings of every text element (internal)
#'
#' Theme for the text settings in plotopts / fig.list / the call, added
#' after a plot function's own theme. Each setting is applied only when it
#' is not blank (blank keeps the function's own value).
#'
#' Every text element \code{E} - \code{plot.title}, \code{plot.caption},
#' \code{axis.title.x}, \code{axis.title.y}, \code{axis.title.y.right},
#' \code{axis.text.x}, \code{axis.text.y}, \code{axis.text.y.right},
#' \code{legend.title}, \code{legend.text}, \code{strip.text} (facet panel
#' titles) - reads \code{E.size} (pt), \code{E.face} (plain, bold, italic,
#' bold.italic), \code{E.color}, \code{E.angle} (degrees), \code{E.hjust}
#' and \code{E.vjust} (0 = left / bottom, 0.5 = centre, 1 = right / top).
#' The shared rows \code{axis.title.size} / \code{axis.title.face} (both
#' axis titles) and \code{axis.text.size} (both axes' labels) apply first;
#' the element's own row wins. \code{font.family}: one font for all text
#' (e.g. \code{"sans"}, \code{"serif"}, \code{"mono"} or an installed
#' font). \code{strip.text.box}: height of the facet title box -
#' \code{"AUTO"} fits it to \code{strip.text.size} (a quarter of the text
#' size above and below), a number is the box height in \code{ggsave.units}
#' (in, cm or mm; over 1 inch is taken as AUTO, WARNING), blank keeps R's
#' own box.
#' @param get Function(name) returning the setting (or NA / NULL / "").
#' @keywords internal
#' @noRd
plotutil_text_theme <- function(get) {
  val <- function(p) { v <- tryCatch(get(p), error = function(e) NULL)
    if (is.null(v) || !length(v) || is.na(v[1]) || !nzchar(trimws(as.character(v[1]))) || toupper(trimws(v[1])) == "NA") NULL else trimws(as.character(v[1])) }
  numv <- function(p) { v <- val(p); if (is.null(v)) return(NULL); n <- suppressWarnings(as.numeric(v))
    if (is.na(n)) { cat(sprintf("NOTE: %s '%s' is not a number - not used.\n", p, v)); NULL } else n }
  ## one element: its own rows, after the shared rows (shared = e.g. "axis.title" for axis.title.x)
  el <- function(e, shared = NULL) {
    a <- list(size = numv(paste0(e, ".size")), face = val(paste0(e, ".face")), colour = val(paste0(e, ".color")),
              angle = numv(paste0(e, ".angle")), hjust = numv(paste0(e, ".hjust")), vjust = numv(paste0(e, ".vjust")))
    if (!is.null(shared)) {
      if (is.null(a$size)) a$size <- numv(paste0(shared, ".size"))
      if (is.null(a$face) && shared == "axis.title") a$face <- val("axis.title.face")
    }
    if (!is.null(a$face)) a$face <- plotutil_face(a$face, default = NULL)
    a <- a[!vapply(a, is.null, logical(1))]
    if (!length(a)) NULL else do.call(ggplot2::element_text, a)
  }
  ## facet panel title box: strip.text.box "AUTO" (fits the text), a height in ggsave.units, or blank (R's own)
  strip.el <- function() {
    e <- el("strip.text")
    b <- val("strip.text.box")
    if (is.null(b)) return(e)
    s <- suppressWarnings(as.numeric(val("strip.text.size"))); if (!length(s) || is.na(s)) s <- 8.8   # ggplot2's own strip size
    pad <- if (toupper(b) == "AUTO") s * 0.25 else {
      h <- suppressWarnings(as.numeric(b))
      if (is.na(h)) { cat(sprintf("NOTE: strip.text.box '%s' is not AUTO or a number - R's own box used.\n", b)); return(e) }
      u <- val("ggsave.units"); if (is.null(u)) u <- "in"
      hin <- plotutil_to_inch(h, u)
      if (hin > 1) {                                                  # a title box over 1 inch hides the panels (e.g. a text size typed here)
        cat(sprintf("WARNING: strip.text.box = %s %s is the height of the panel title box (over 1 inch, so the panels would not fit) - AUTO used. For the text size use strip.text.size.\n", b, u))
        s * 0.25
      } else max(0, (hin * 72 - s) / 2)                               # box height in pt, less the text
    }
    m <- ggplot2::margin(t = pad, b = pad, unit = "pt")
    if (is.null(e)) ggplot2::element_text(margin = m) else { e$margin <- m; e }
  }
  fam <- val("font.family")
  els <- list(text = if (!is.null(fam)) ggplot2::element_text(family = fam),
              plot.title = el("plot.title"), plot.caption = el("plot.caption"),
              axis.title = el("axis.title"),
              axis.title.x = el("axis.title.x", "axis.title"), axis.title.y = el("axis.title.y", "axis.title"),
              axis.title.y.right = el("axis.title.y.right", "axis.title"),
              axis.text = el("axis.text"),
              axis.text.x = el("axis.text.x", "axis.text"), axis.text.y = el("axis.text.y", "axis.text"),
              axis.text.y.right = el("axis.text.y.right", "axis.text"),
              legend.title = el("legend.title"), legend.text = el("legend.text"),
              strip.text = strip.el())
  els <- els[!vapply(els, is.null, logical(1))]
  if (!length(els)) return(NULL)
  do.call(ggplot2::theme, els)
}

#' The text settings plotutil_text_theme() reads (internal)
#' @keywords internal
#' @noRd
PLOTUTIL_TEXT_ELEMENTS <- c("plot.title", "plot.caption", "axis.title.x", "axis.title.y", "axis.title.y.right",
                            "axis.text.x", "axis.text.y", "axis.text.y.right", "legend.title", "legend.text", "strip.text")
PLOTUTIL_TEXT_SETTINGS <- c(as.vector(outer(PLOTUTIL_TEXT_ELEMENTS, c("size", "face", "color", "angle", "hjust", "vjust"), paste, sep = ".")),
                            "axis.title.size", "axis.title.face", "axis.text.size", "font.family", "strip.text.box")

#' A drawing setting (colour, fill, linetype, linewidth, shape, size, alpha) or its default (internal)
#'
#' Reads \code{name} with \code{get} (call > fig.list > plotopts); blank
#' gives \code{default}. Numbers for names ending in linewidth, size, alpha
#' or width; a shape is a number (0-25) or a name ("circle", "triangle",
#' ...); a colour "none" / "NA" is no colour (\code{NA}).
#' @keywords internal
#' @noRd
plotutil_style <- function(get, name, default) {
  v <- tryCatch(get(name), error = function(e) NULL)
  if (is.null(v) || !length(v) || is.na(v[1]) || !nzchar(trimws(as.character(v[1])))) return(default)
  v <- trimws(as.character(v[1]))
  if (grepl("(linewidth|size|alpha|width)$", name)) {
    n <- suppressWarnings(as.numeric(v))
    if (is.na(n)) { cat(sprintf("NOTE: %s '%s' is not a number - %s used.\n", name, v, format(default))); return(default) }
    return(n)
  }
  if (grepl("shape$", name)) { n <- suppressWarnings(as.numeric(v)); return(if (!is.na(n)) n else v) }
  if (grepl("(color|colour|fill)$", name) && toupper(v) %in% c("NA", "NONE")) return(NA)
  v
}

#' A legend / axis title setting: blank, NA or "NA" gives no title (internal)
#' @keywords internal
#' @noRd
plotutil_title <- function(v) {
  if (is.null(v) || !length(v) || is.na(v[1])) return(NULL)
  v <- gsub("\r\n?", "\n", as.character(v[1]))
  if (!nzchar(trimws(v)) || toupper(trimws(v)) == "NA") NULL else v
}


#' One plotopts value: the aes.style column, else $default.value (internal)
#' @keywords internal
#' @noRd
plotutil_po_value <- function(po, aes.style, p) {
  if (is.null(po) || !is.data.frame(po) || !"parameter" %in% names(po)) return(NULL)
  i <- which(plotutil_param_key(po$parameter) == plotutil_param_key(p))[1]
  if (is.na(i)) return(NULL)
  col <- plotutil_aes_style_col(po, aes.style)
  v <- if (!is.na(col)) as.character(po[[col]][i]) else NA
  if (is.na(v) || !nzchar(trimws(v))) v <- if ("default.value" %in% names(po)) as.character(po$default.value[i]) else NA
  v
}


#' Length in ggsave.units (in, cm, mm, px) to inches (internal)
#' @keywords internal
#' @noRd
plotutil_to_inch <- function(x, units = "in") {
  u <- tolower(trimws(as.character(units)[1])); if (is.na(u) || !nzchar(u)) u <- "in"
  x * switch(u, "in" = 1, "inch" = 1, "inches" = 1, "cm" = 1 / 2.54, "mm" = 1 / 25.4, "px" = 1 / 96, 1)
}


#' Match Batz plot function names, "batz." / "batz.plot." optional (internal)
#'
#' Each name in \code{x} is matched to one of \code{known} (full function
#' names), ignoring case and spaces: as given, with \code{"batz."} added, or
#' with \code{"batz.plot."} added (e.g. \code{"plot.bar_activity.site"} and
#' \code{"bar_activity.site"} both give \code{"batz.plot.bar_activity.site"}).
#' Otherwise a name that is part of exactly one known name is used (NOTE).
#' A name matching none, or part of several, stops \code{FN} with the
#' known names. \code{NULL}, \code{""} or \code{NA} only: \code{known}.
#' Returns the full names, without repeats, in the order given.
#' @keywords internal
#' @noRd
plotutil_match_functions <- function(x, known, FN, what = "plot function") {
  x <- if (is.null(x)) character(0) else trimws(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(known)
  k <- tolower(gsub("\\s+", "", known))
  out <- vapply(x, function(v) {
    v0 <- tolower(gsub("\\s+", "", v))
    for (cand in c(v0, paste0("batz.", v0), paste0("batz.plot.", v0))) if (cand %in% k) return(known[match(cand, k)])
    part <- known[grepl(v0, k, fixed = TRUE)]
    if (length(part) == 1) {
      cat(sprintf("NOTE: %s - \"%s\" read as %s.\n", FN, v, part)); return(part)
    }
    stop(FN, ": ", if (length(part) > 1) sprintf("\"%s\" matches several %ss: %s", v, what, paste(part, collapse = ", ")) else
      sprintf("not a %s: \"%s\"", what, v), ". Use any of: ", paste(known, collapse = ", "),
      " (\"batz.\" / \"batz.plot.\" may be left out).", call. = FALSE)
  }, character(1), USE.NAMES = FALSE)
  unique(out)
}

#' Every Batz plot function (internal)
#' @noRd
plotutil_all_plots <- function() {
  f <- grep("^batz\\.plot\\.", getNamespaceExports("Batz"), value = TRUE)
  sort(f[!grepl("\\.defaults$", f)])                     # batz.plot.*.defaults are settings lists, not plots
}


#' The ARU list of a plot: $aru.name, $aru.label and the dates of each deployment (internal)
#'
#' @param aru.list \code{NULL}, a data frame or the path to a \code{.csv}
#'   (e.g. an \verb{*arulist.csv}) with \code{$aru.name} and
#'   \code{$aru.label}, and optionally \code{$date.start} / \code{$date.end}
#'   (m/d/Y, Y-m-d, m/d/y or YYYYMMDD; headers matched ignoring case and
#'   "." / "_" / space). A blank \code{$aru.label} is the \code{$aru.name}.
#'   An ARU moved during the season has one row per location, each with its
#'   own dates and label.
#' @param header The column read as the label (default \code{"aru.label"},
#'   e.g. \code{"aru.site"}); returned as \code{$aru.label}.
#' @return \code{NULL}, or a data frame \code{$aru.name}, \code{$aru.label},
#'   \code{$d0}, \code{$d1} (Date, \code{NA} = no limit on that side); rows
#'   without \code{$aru.name} and exact repeats dropped.
#' @keywords internal
#' @noRd
plotutil_aru_labels <- function(aru.list, strip.special = TRUE, FN = "batz", header = "aru.label") {
  if (is.null(aru.list)) return(NULL)
  if (is.character(aru.list) && length(aru.list) == 1) {
    if (!file.exists(aru.list)) stop(FN, ": aru.list file not found: ", aru.list, call. = FALSE)
    aru.list <- util_headers.std(special.read.csv(aru.list, stringsAsFactors = FALSE, colClasses = "character"))
  }
  if (!is.data.frame(aru.list)) stop(FN, ": aru.list must be a data frame (or a .csv path) with $aru.name and $aru.label.", call. = FALSE)
  a <- special.strip(as.data.frame(aru.list, stringsAsFactors = FALSE), strip.special)$df
  if (header != "aru.label") {
    ch <- canonicalize.headers(a, header); a <- ch$df
    if (length(ch$missing)) stop(FN, ": aru.list is missing these headers: ", header, call. = FALSE)
    a$aru.label <- a[[header]]
  }
  ch <- canonicalize.headers(a, c("aru.name", "aru.label"))
  if (length(ch$missing)) stop(FN, ": aru.list is missing these headers: ", paste(ch$missing, collapse = ", "), call. = FALSE)
  a <- canonicalize.headers(ch$df, c("date.start", "date.end"))$df
  rd <- function(x) {
    if (is.null(x)) return(as.Date(rep(NA_character_, nrow(a))))
    if (inherits(x, "Date")) return(x)
    x <- trimws(as.character(x)); x[is.na(x)] <- ""
    out <- as.Date(rep(NA_character_, length(x)))
    n <- suppressWarnings(as.numeric(x)); i <- !is.na(n) & n > 20000 & n < 80000          # Excel serial
    out[i] <- as.Date(n[i], origin = "1899-12-30")
    for (f in c("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y", "%Y%m%d")) { j <- is.na(out) & nzchar(x); if (any(j)) out[j] <- as.Date(x[j], format = f) }
    out
  }
  out <- data.frame(aru.name = trimws(as.character(a$aru.name)), aru.label = trimws(as.character(a$aru.label)),
                    d0 = rd(a$date.start), d1 = rd(a$date.end), stringsAsFactors = FALSE)
  bl <- is.na(out$aru.label) | !nzchar(out$aru.label)
  out$aru.label[bl] <- out$aru.name[bl]
  out <- out[!is.na(out$aru.name) & nzchar(out$aru.name), , drop = FALSE]
  out <- out[!duplicated(out), , drop = FALSE]; rownames(out) <- NULL
  out
}

#' $aru.label of each plot-data row (internal)
#'
#' From \code{aru.list} (same \code{$aru.name}, case and outer spaces
#' ignored, and a \code{$date.start} - \code{$date.end} holding the row's
#' night; rows without dates match any night), else the data's own
#' \code{$aru.label} column, else \code{NA}.
#' @noRd
plotutil_label_of <- function(aru, date, data.label, aru.list) {
  k <- function(x) tolower(trimws(as.character(x)))
  out <- rep(NA_character_, length(aru))
  if (!is.null(aru.list) && nrow(aru.list)) {
    ak <- k(aru.list$aru.name)
    lo <- ifelse(is.na(aru.list$d0), -Inf, as.numeric(aru.list$d0)); hi <- ifelse(is.na(aru.list$d1), Inf, as.numeric(aru.list$d1))
    dn <- as.numeric(date)
    for (i in seq_along(aru)) {
      r <- which(ak == k(aru[i]))
      if (length(r) && !is.na(dn[i])) r <- r[lo[r] <= dn[i] & dn[i] <= hi[r]]
      if (length(r)) out[i] <- aru.list$aru.label[r[1]]
    }
  }
  if (!is.null(data.label)) {
    dl <- trimws(as.character(data.label)); use <- is.na(out) & !is.na(dl) & nzchar(dl) & toupper(dl) != "NA"
    out[use] <- dl[use]
  }
  out
}

#' The label column of one fig.list row (internal)
#'
#' Reads \code{$plot.set_label.header} / \code{$plot.set_border.header}: the
#' heading of \code{aru.list} (else of the plot data) that holds the labels.
#' Blank = \code{"aru.label"}. A heading in neither gives a NOTE and
#' \code{"aru.label"} is used.
#' @param pd Plot data of the row.
#' @param job The fig.list row.
#' @param heading \code{"plot.set_label.header"} or \code{"plot.set_border.header"}.
#' @param aru.raw \code{aru.list} as given (all columns), or \code{NULL}.
#' @param aru.list \code{plotutil_aru_labels(aru.raw)}.
#' @return list(aru.list (labels as \code{$aru.label}), data.label (the data's
#'   own labels or \code{NULL}), header).
#' @keywords internal
#' @noRd
plotutil_label_header <- function(pd, job, heading, aru.raw, aru.list, strip.special, job.label, FN) {
  own <- list(aru.list = aru.list, data.label = if ("aru.label" %in% names(pd)) pd$aru.label else NULL, header = "aru.label")
  h <- trimws(gsub("^[$]", "", gsub('"', "", plotutil_job_text(job, heading), fixed = TRUE)))
  same <- function(a, b) gsub("[._ ]", "", tolower(a)) == gsub("[._ ]", "", tolower(b))
  if (!nzchar(h) || same(h, "aru.label")) return(own)
  if (is.character(aru.raw) && length(aru.raw) == 1 && file.exists(aru.raw))
    aru.raw <- util_headers.std(special.read.csv(aru.raw, stringsAsFactors = FALSE, colClasses = "character"))
  i <- if (is.data.frame(aru.raw)) which(same(names(aru.raw), h)) else integer(0)
  j <- which(same(names(pd), h))
  if (!length(i) && !length(j)) {
    cat(sprintf("NOTE: '%s' - $%s '%s' is not a heading of aru.list or data - $aru.label is used.\n", job.label, heading, h))
    return(own)
  }
  list(aru.list = if (length(i)) plotutil_aru_labels(aru.raw, strip.special, FN, header = names(aru.raw)[i[1]]) else NULL,
       data.label = if (length(j)) pd[[j[1]]] else NULL, header = h)
}

#' $plot.set_border of one fig.list row (internal)
#'
#' \code{$plot.set_border}: a ";" list of the labels whose bars get a border
#' (double quotes and case ignored), each on its own (colour
#' \code{bar.border.color}) or as \code{label=colour}. Labels are looked up
#' for every bar as in \code{plotutil_label_set()}.
#' @param labels The border label of each row of the plot data.
#' @param color Default border colour.
#' @return \code{NULL} (no borders), or a data frame with one row per label
#'   that gets a border: \code{$label}, \code{$color}.
#' @keywords internal
#' @noRd
plotutil_border_set <- function(job, labels, job.label, color = "black") {
  unq <- function(x) trimws(gsub('"', "", x, fixed = TRUE)); k <- function(x) tolower(trimws(as.character(x)))
  raw <- unq(plotutil_job_text(job, "plot.set_border"))
  if (!nzchar(raw) || toupper(raw) == "FALSE") return(NULL)
  v <- unq(strsplit(raw, ";", fixed = TRUE)[[1]]); v <- v[nzchar(v)]
  eq <- grepl("=", v, fixed = TRUE)
  out <- data.frame(label = trimws(sub("=.*$", "", v)), color = ifelse(eq, trimws(sub("^[^=]*=", "", v)), color), stringsAsFactors = FALSE)
  out <- out[!duplicated(k(out$label)), , drop = FALSE]
  bad <- !vapply(out$color, function(x) nzchar(x) && !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error"), logical(1))
  if (any(bad)) { cat(sprintf("NOTE: '%s' - $plot.set_border value(s) not a colour: %s - replaced.\n", job.label, paste(out$color[bad], collapse = ", "))); out$color[bad] <- color }
  hit <- match(k(out$label), k(labels))
  if (anyNA(hit)) cat(sprintf("NOTE: '%s' - $plot.set_border label(s) not in the plot: %s\n", job.label, paste(out$label[is.na(hit)], collapse = ", ")))
  out <- out[!is.na(hit), , drop = FALSE]; if (!nrow(out)) return(NULL)
  out$label <- as.character(labels)[hit[!is.na(hit)]]; rownames(out) <- NULL
  out
}

#' $plot.set_label / $plot.set_color of one fig.list row (internal)
#'
#' When \code{$plot.set_label} is blank (or FALSE): \code{list(on = FALSE)}.
#' Otherwise bars stay by \code{$aru.name} (the \code{$aru.name} column of
#' the plot data, else the \code{$plot.group} column) and are coloured by
#' each row's \code{$aru.label} (\code{plotutil_label_of()}: \code{aru.list}
#' by name and date, else the data's \code{$aru.label}, else the
#' \code{$aru.name}), so an ARU moved during the season gets one colour per
#' location.
#' \itemize{
#'   \item \code{"TRUE"}: every label in the plot's data (after
#'     \code{$plot.set} and the dates), in the order of \code{aru.list}
#'     (labels not in it after, by first night).
#'   \item a ";" list of labels (double quotes ignored): only rows with those
#'     labels are plotted (case and outer spaces ignored); a label in the data
#'     range but not in the list gives "WARNING: <label> was not in the fig
#'     list but was in the data range so was not plotted, if wanted add to
#'     figlist".
#' }
#' \code{$plot.set_color}: colours separated by ";" (double quotes ignored),
#' one per label in the label order above, or \code{label=colour} pairs.
#' Labels without a colour take the next colour of \code{palette}
#' (plotopts \code{legend.groupval.colors}, else a built-in 8-colour palette).
#' @return list(on, skip, pd (filtered, with $aru.label), group.col, levels
#'   (labels, legend order), colors (named by label)).
#' @keywords internal
#' @noRd
plotutil_label_set <- function(pd, job, aru.list, group.col, job.label, FN, palette = "") {
  unq <- function(x) trimws(gsub('"', "", x, fixed = TRUE))
  raw <- unq(plotutil_job_text(job, "plot.set_label"))
  if (!nzchar(raw) || toupper(raw) == "FALSE") return(list(on = FALSE, skip = FALSE))
  has.lab <- "aru.label" %in% names(pd)
  if (is.null(aru.list) && !has.lab) {
    cat(sprintf("NOTE: fig.list row for '%s' has $plot.set_label but no aru.list was given and data has no $aru.label - skipped (give aru.list = the ARU list with $aru.name and $aru.label).\n", job.label))
    return(list(on = FALSE, skip = TRUE))
  }
  k <- function(x) tolower(trimws(as.character(x)))
  aru.col <- if ("aru.name" %in% names(pd)) "aru.name" else group.col
  if (aru.col != group.col && nzchar(plotutil_job_text(job, "plot.group")) &&
      any(k(pd[[group.col]]) != k(pd[[aru.col]]), na.rm = TRUE))
    cat(sprintf("NOTE: '%s' - $plot.set_label: bars are by $aru.name ($plot.group '%s' is used only to pick the $plot.set values).\n",
                job.label, group.col))
  k <- function(x) tolower(trimws(as.character(x)))
  dt <- if ("date.parsed" %in% names(pd)) pd$date.parsed else as.Date(rep(NA_character_, nrow(pd)))
  lab <- plotutil_label_of(pd[[aru.col]], dt, if (has.lab) pd$aru.label else NULL, aru.list)
  no.lab <- is.na(lab)
  if (any(no.lab)) {
    cat(sprintf("NOTE: '%s' - no $aru.label for %s on %d night(s) - their $aru.name is used as the label.\n",
                job.label, paste(unique(pd[[aru.col]][no.lab]), collapse = ", "), length(unique(dt[no.lab]))))
    lab[no.lab] <- as.character(pd[[aru.col]][no.lab])
  }
  pd$aru.label <- lab
  ## label order: aru.list order, then labels only in the data by first night
  in.data <- unique(lab[order(dt)])
  ord <- c(if (!is.null(aru.list)) aru.list$aru.label[k(aru.list$aru.label) %in% k(in.data)], in.data)
  ord <- ord[!duplicated(k(ord))]
  if (toupper(raw) == "TRUE") {
    want <- ord
  } else {
    want <- unq(strsplit(raw, ";", fixed = TRUE)[[1]]); want <- want[nzchar(want)]
    known <- c(if (!is.null(aru.list)) aru.list$aru.label, in.data)
    hit <- known[match(k(want), k(known))]
    unk <- want[is.na(hit)]
    if (length(unk)) cat(sprintf("NOTE: '%s' - $plot.set_label value(s) not an $aru.label of aru.list or data: %s\n", job.label, paste(unk, collapse = ", ")))
    want <- ifelse(is.na(hit), want, hit)
    miss <- unique(lab[!k(lab) %in% k(want)])
    if (length(miss)) cat(sprintf("WARNING: %s was not in the fig list but was in the data range so was not plotted, if wanted add to figlist\n",
                                  paste(miss, collapse = ", ")))
  }
  want <- unique(want)
  pd <- pd[k(pd$aru.label) %in% k(want), , drop = FALSE]
  pd$aru.label <- want[match(k(pd$aru.label), k(want))]          # spelled as in $plot.set_label / aru.list
  ## colours
  cr <- plotutil_job_text(job, "plot.set_color")
  cv <- if (nzchar(cr)) unq(strsplit(cr, ";", fixed = TRUE)[[1]]) else character(0)
  cv <- cv[nzchar(cv)]
  cols <- stats::setNames(rep(NA_character_, length(want)), want)
  if (length(cv) && all(grepl("=", cv, fixed = TRUE))) {         # label=colour pairs
    nm <- trimws(sub("=.*$", "", cv)); vl <- trimws(sub("^[^=]*=", "", cv))
    hit <- match(k(nm), k(want))
    if (any(is.na(hit))) cat(sprintf("NOTE: '%s' - $plot.set_color label(s) not in $plot.set_label: %s\n", job.label, paste(nm[is.na(hit)], collapse = ", ")))
    cols[hit[!is.na(hit)]] <- vl[!is.na(hit)]
  } else if (length(cv)) {
    n <- min(length(cv), length(want)); cols[seq_len(n)] <- cv[seq_len(n)]
    if (length(cv) != length(want)) cat(sprintf("NOTE: '%s' - $plot.set_color has %d colour(s) for %d label(s) (%s)%s.\n", job.label,
                                                length(cv), length(want), paste(want, collapse = ", "),
                                                if (length(cv) < length(want)) " - the rest from legend.groupval.colors" else " - extra colours not used"))
  }
  bad <- !is.na(cols) & !vapply(cols, function(x) !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error"), logical(1))
  if (any(bad)) { cat(sprintf("NOTE: '%s' - $plot.set_color value(s) not a colour: %s - replaced.\n", job.label, paste(cols[bad], collapse = ", "))); cols[bad] <- NA }
  pal <- trimws(strsplit(as.character(palette), ";", fixed = TRUE)[[1]]); pal <- pal[!is.na(pal) & nzchar(pal)]
  if (!length(pal)) pal <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02", "#a6761d", "#666666")
  pal <- setdiff(pal, cols[!is.na(cols)]); if (!length(pal)) pal <- "#666666"
  na <- which(is.na(cols)); if (length(na)) cols[na] <- pal[((seq_along(na) - 1) %% length(pal)) + 1]
  list(on = TRUE, skip = FALSE, pd = pd, group.col = aru.col, levels = want, colors = cols)
}


#' Drop axis labels that would overlap (internal)
#'
#' Adds \code{ggplot2::guide_axis(check.overlap = TRUE)} to the X and Y axes
#' of a plot, and to its secondary (top / right) axes when the plot has one.
#' Where two axis labels would overlap, ggplot2 leaves one of them out: the
#' first and last labels are kept first, then the middle one, then the
#' labels between them. Plots that are not cartesian (\code{coord_polar()},
#' \code{coord_radial()}) and patchwork layouts are returned unchanged
#' (apply it to the panels before they are combined).
#' @param g A ggplot.
#' @return \code{g} with the axis guides set.
#' @keywords internal
#' @noRd
plotutil_check_overlap <- function(g) {
  if (!inherits(g, "ggplot") || inherits(g, "patchwork")) return(g)
  if (inherits(g$coordinates, c("CoordPolar", "CoordRadial"))) return(g)
  ga <- function() ggplot2::guide_axis(check.overlap = TRUE)
  has.sec <- function(aes) {                     # a sec.axis set in the scale (not a waiver)
    sc <- tryCatch(g$scales$get_scales(aes), error = function(e) NULL)
    s <- if (is.null(sc)) NULL else tryCatch(sc$secondary.axis, error = function(e) NULL)
    !is.null(s) && !inherits(s, "waiver") && inherits(s, "AxisSecondary")
  }
  gl <- list(x = ga(), y = ga())
  if (has.sec("x")) gl$x.sec <- ga()                # x.sec / y.sec only when there is one:
  if (has.sec("y")) gl$y.sec <- ga()                # otherwise ggplot2 would draw an extra axis
  g + do.call(ggplot2::guides, gl)
}


#' Old count headers to $observation.count (internal)
#'
#' The count column of the plot frames is \code{$observation.count}. A
#' \code{data} that has it spelled another way with the same letters (e.g.
#' \code{$observation_count}, \code{$Observation Count}) gets the dot
#' spelling, no message. Old headers \code{$observations.count} (any
#' spelling) and \code{$obs} are renamed to \code{$observation.count} with a
#' WARNING, when \code{data} has no \code{$observation.count}. Only the
#' calling function's local copy changes.
#' @param data A data frame (anything else is returned unchanged).
#' @param FN Name of the calling function, for the WARNING.
#' @return \code{data}.
#' @keywords internal
#' @noRd
util_count.header <- function(data, FN = "") {
  if (!is.data.frame(data) || !ncol(data)) return(data)
  std <- standardize.headers(names(data))
  i <- which(std == "observation_count")
  if (length(i)) { names(data)[i[1]] <- "observation.count"; return(data) }
  for (old in c("observations_count", "obs")) {
    i <- which(std == old)
    if (length(i)) {
      cat(sprintf("WARNING: %s - `data` has the old header $%s - used as $observation.count. Re-run the function that made it to update the file.\n",
                  FN, names(data)[i[1]]))
      names(data)[i[1]] <- "observation.count"
      return(data)
    }
  }
  data
}


#' Read a batz.generate.pltfr_bat.calls() frame in the plot functions (internal)
#'
#' The plot functions work on \code{$spp.id}, \code{$group},
#' \code{$observation.count} and (pools under a day) \code{$pool.start}.
#' In the function's local copy only, a
#' \code{batz.generate.pltfr_bat.calls()} frame gets: \code{$spp.id} =
#' \code{$species}, \code{$group} = \code{$aru.label},
#' \code{$observation.count} = \code{$passes.total}, \code{$pool.start} /
#' \code{$pool.end} = \code{$period.start} (the \code{$period.start} column is
#' then dropped) and \code{$groupby.date = "date.monitoringnight"}. A
#' column that is already there is not replaced. Then
#' \code{util_count.header()} (old \code{$observations.count} /
#' \code{$obs}, WARNING).
#' @keywords internal
#' @noRd
util_pltfr.calls_in <- function(data, FN = "") {
  if (!is.data.frame(data) || !ncol(data)) return(data)
  k <- function() gsub("[^a-z0-9]", "", tolower(names(data)))
  has <- function(x) any(k() == x)
  col <- function(x) names(data)[k() == x][1]
  if (has("passestotal") && !any(k() %in% c("observationcount", "observationscount", "obs")))
    data$observation.count <- data[[col("passestotal")]]
  if (has("species") && !has("sppid")) data$spp.id <- data[[col("species")]]
  if (has("arulabel") && !has("group")) data$group <- data[[col("arulabel")]]
  if (has("periodstart") && !has("poolstart")) {
    data$pool.start <- as.character(data[[col("periodstart")]]); data$pool.end <- data$pool.start
    data[[col("periodstart")]] <- NULL
  }
  if (has("passestotal") && has("date") && !has("groupbydate")) data$groupby.date <- "date.monitoringnight"
  util_count.header(data, FN)
}

#' The plot spacing settings (space.yaxe.left, space.yaxe.right, space.legend) for plotutil_space() (internal)
#' @param get Function(name) returning the setting (or NULL).
#' @keywords internal
#' @noRd
plotutil_space_settings <- function(get) {
  v <- function(k) { x <- get(k); if (is.null(x) || !length(x)) NA_character_ else as.character(x[1]) }
  list(left = v("space.yaxe.left"), right = v("space.yaxe.right"), bottom = v("space.legend"))
}

#' $plot.set values that are an $aru.name, not a value of the grouping column (internal)
#'
#' batz.generate.pltfr_bat.calls output is grouped by $aru.label. A fig.list
#' $plot.set value that is an $aru.name (whether or not it is also a value
#' of \code{group.col}) also selects the rows recorded by that ARU alone (rows whose $aru.name is that
#' one ARU): their \code{group.col} is set to the $aru.name (local copy),
#' so the function's own $plot.set filter keeps them. NOTE lists the labels.
#' @param data Data frame with \code{group.col} and (optionally) $aru.name.
#' @param sets Character vector of $plot.set values.
#' @return \code{data}, changed only for the matched rows.
#' @keywords internal
#' @noRd
plotutil_set_by_aruname <- function(data, sets, group.col = "group", job.label = "", FN = "") {
  sets <- trimws(as.character(sets)); sets <- sets[!is.na(sets) & nzchar(sets)]
  if (!length(sets) || !is.data.frame(data) || !group.col %in% names(data)) return(data)
  an <- names(data)[gsub("[^a-z0-9]", "", tolower(names(data))) == "aruname"][1]
  if (is.na(an)) return(data)
  g <- tolower(trimws(as.character(data[[group.col]])))
  a <- tolower(trimws(as.character(data[[an]])))
  for (s in sets) {                                             # also when s is a $group too (an unmatched record keeps its $aru.name as label)
    hit <- a == tolower(s) & g != tolower(s)
    if (!any(hit)) next
    cat(sprintf("NOTE: %s - '%s': $plot.set '%s' is an $aru.name - the rows recorded by that ARU alone are used ($%s: %s).\n",
                FN, job.label, s, group.col, paste(unique(as.character(data[[group.col]][hit])), collapse = ", ")))
    data[[group.col]][hit] <- s
  }
  data
}
