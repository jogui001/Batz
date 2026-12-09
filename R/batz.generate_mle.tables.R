#' Merge Kaleidoscope MLE summary tables and write the standard MLE tables
#'
#' Reads every Kaleidoscope Pro "by site, by night" summary (MLE presence
#' test) file in a folder, merges them into one table
#' (\code{mle.merged}), and writes an Excel workbook of the standard MLE
#' tables: \code{Raw} (every column as read), \code{P-values} (passes and
#' species p-values), \code{Numbers} (number of files and species
#' passes) and \code{function.setting} (one row per argument:
#' \code{$setting}, \code{$value.entered}, \code{$value.used}).
#'
#' @param dir.load Character, default \code{getwd()}. Folder(s) to search.
#' @param load.pattern Character vector, default
#'   \code{c("*Site_byNight*.csv")}. Wildcard (glob) file-name pattern(s) of
#'   the files to load; matching is case-insensitive.
#' @param dir.sub Logical, default \code{TRUE}. Also search subfolders.
#' @param duplicates.remove Logical, default \code{TRUE}. Remove repeated
#'   rows (same site, date and values) from \code{mle.merged}.
#' @param log.file Logical, default \code{TRUE}. Create
#'   \code{mle.merged_log.file} (skipped files) when a file was skipped.
#' @param bat.names.out Character, default \code{"code4"}. Species name
#'   format of the table headers, passed as \code{batname.format.out} to
#'   \code{\link{batz.batusa_recode.names}} (e.g. \code{"code4"},
#'   \code{"code6"}, \code{"common_name"}, \code{"scientific_name"}). Codes
#'   (\code{code4}, \code{code6}) are written in capitals (\code{MYLE}). A
#'   name that does not match is kept as it is.
#' @param strip.special Logical, default \code{TRUE}. Simplify or remove
#'   non-ASCII characters in each loaded file.
#' @param project.name Character, default \code{""}. First part of the
#'   workbook name: \verb{<project.name>_mle.tables_<YYYYMMDDHHMMSS>.xlsx}
#'   (blank: no prefix).
#' @param table.style Character, default \code{"table1"}: the layout of the
#'   \code{P-values} and \code{Numbers} sheets. \code{"table1"}: one table,
#'   each site's nights followed by its "All <n> Nights" row.
#'   \code{"table2"}: one table per site, each with its own header, one
#'   empty row between sites. \code{"table3"}: one table of the "All <n>
#'   Nights" rows only, one row per site. \code{"table4"}: as
#'   \code{"table3"}, with the Date column replaced by \code{Date Start}
#'   (first night of the detector), \code{Date End} (last night) and
#'   \code{Total Nights} (number of nights).
#' @param pvalue.dp Integer, default \code{3}. Largest number of decimal
#'   places of a p-value shown on the \code{P-values} sheet (trailing zeros
#'   dropped: \code{1}, not \code{1.000}; \code{0.98}, not \code{0.980}).
#' @param pvalue.cuts Numeric, default \code{c(0.05, 0.01)}. Significance
#'   levels. A p-value above the highest is shown as a number; one at or
#'   below the highest and at or above the next is replaced by the first
#'   symbol (\code{*}); one below the lowest by the last (\code{**}).
#' @param pvalue.symbol Character, default \code{"*"}. One symbol, repeated
#'   for each level (\code{*}, \code{**}, ...), or one symbol per level
#'   (e.g. \code{c("*", "**")}, the same length as \code{pvalue.cuts}).
#' @param zero.symbol Character, default \code{"0"}: how a count of 0 is
#'   shown on the \code{P-values} (passes) and \code{Numbers} sheets.
#'   \code{"0"}: unchanged; \code{""}: blank; \code{"-"} (or any other text):
#'   that text. Only a value of exactly 0 is replaced (10 stays 10).
#' @param date.format Character, default \code{"\%Y-\%m-\%d"}. Display
#'   format of the dates in the workbook (\code{strptime} codes; the cells
#'   stay Excel dates). \code{\%Y} = 4-digit year, \code{\%y} = 2-digit year,
#'   \code{\%m} = month number, \code{\%b} / \code{\%B} = month name,
#'   \code{\%d} = day.
#' @param dir.save Character, default \code{getwd()}. Folder the workbook is
#'   saved in (created if needed).
#' @param save.auto Default \code{TRUE}: the workbook is saved in
#'   \code{dir.save}. \code{FALSE}: nothing is saved. \code{"BOTH"}: saved
#'   and printed. \code{"print"}: nothing is saved; the tables are printed
#'   instead. \code{"generate <number>"} (e.g. \code{"generate 5"}): nothing
#'   is saved; the tables are created as objects in the R global environment,
#'   named after the file without the extension and the time stamp.
#' @param beep.finished Logical, default \code{FALSE}. If \code{TRUE}, a sound
#'   is played when the function finishes: \code{beep.success},
#'   \code{beep.failure} or \code{beep.mixed} (needs the beepr package).
#' @param beep.success Sound played when everything was loaded / merged /
#'   processed with no problems. beepr sound number (1-11) or name, or the
#'   path to a .wav file. Default \code{4} ("complete").
#' @param beep.failure Sound played when the function stops with an error
#'   (for the plot functions, also when no plot is made). Default \code{9}
#'   ("wilhelm").
#' @param beep.mixed Sound played when the function finishes but some files,
#'   rows or plots had problems: an R warning, a \code{WARNING} line, or a
#'   \code{NOTE} that something was skipped, dropped, not read, not found,
#'   not made or missing. Default \code{6} ("ready").
#'
#' @details
#' \strong{Input files.} Kaleidoscope's \verb{*_bySite_byNight*.csv}
#' summaries: \code{Site}, \code{Date}, \code{HiF passes}, \code{LoF passes},
#' \code{total passes}, then one p-value column per species (e.g.
#' \code{Myle}), then one pass-count column per species with a \code{#} in
#' front (\code{#Myle}), then \code{#Files}, \code{#IDs}, \code{#wBats},
#' \code{#noIDs}; empty \code{__} columns are separators and are not kept.
#' A file without \code{Site}, \code{Date}, \code{total passes} and at least
#' one species p-value column is skipped (\code{$reason}
#' \code{"mismatched headers"}), as is one that cannot be read or has no
#' nights. Dates are read as \code{m/d/Y} or \code{YYYYMMDD}.
#'
#' \strong{Rows.} The night rows and each site's \code{all nights} row are
#' kept; the \code{all sites and nights} row and empty rows are not. The
#' summary row is labelled \verb{All <n> Nights}, \code{n} = the site's
#' number of night rows. Sites are in the order of the files (sorted by
#' path), nights by date. A site found in more than one file is listed
#' once per file (NOTE).
#'
#' \strong{mle.merged} has one row per night and per site summary:
#' \code{$aru.name} (the file's Site), \code{$date} (Date; \code{NA} on the
#' summary row), \code{$row.type} (\code{"night"} / \code{"all nights"}),
#' \code{$passes.hif}, \code{$passes.lof}, \code{$passes.total},
#' \code{$pvalue.<species>}, \code{$passes.<species>}, \code{$files.n},
#' \code{$files.id}, \code{$files.bats}, \code{$files.noid} and
#' \code{$file} (source file). Species names are in \code{bat.names.out}
#' format (lower case).
#'
#' \strong{Workbook}
#' \verb{[<project.name>_]mle.tables_<YYYYMMDDHHMMSS>.xlsx}, as the BRI MLE
#' output tables (Aptos Narrow 11 pt, centred, two header rows with merged
#' group titles, a box round the first column group, a line above and below
#' each "All <n> Nights" row):
#' \itemize{
#'   \item \code{Raw}: Site, Date, Passes (HiF, LoF, Total), Species
#'     P-values, Species Passes, Number of Files (Files, ID, Bats, NoID), as
#'     read (no symbols); every night and summary row whatever the
#'     \code{table.style}.
#'   \item \code{P-values}: Site, Date, Passes, Species P-values; p-values
#'     formatted with \code{pvalue.dp}, \code{pvalue.cuts},
#'     \code{pvalue.symbol}; passes with \code{zero.symbol}.
#'   \item \code{Numbers}: Site, Date, Number of Files, Species Passes; with
#'     \code{zero.symbol}.
#' }
#'
#' @return Invisibly, a list: \code{$mle.merged}, \code{$tables} (the three
#'   sheets as data frames, formatted as written), \code{$file} (workbook
#'   path or \code{NA}) and, when \code{log.file = TRUE} and a file was
#'   skipped, \code{$mle.merged_log.file}. \code{mle.merged} (and the log)
#'   are also assigned in the calling environment.
#'
#' @seealso \code{\link{batz.batusa_recode.names}}
#'
#' @examples
#' \dontrun{
#' batz.generate_mle.tables(dir.load = "path/to/MLE", dir.save = "path/to/out",
#'                          project.name = "Norcross", table.style = "table2",
#'                          zero.symbol = "-", date.format = "%m/%d/%Y")
#' head(mle.merged)
#' }
#'
#' @export
batz.generate_mle.tables <- function(dir.load = getwd(),
                                     load.pattern = c("*Site_byNight*.csv"),
                                     dir.sub = TRUE,
                                     duplicates.remove = TRUE,
                                     log.file = TRUE,
                                     bat.names.out = "code4",
                                     strip.special = TRUE,
                                     project.name = "",
                                     table.style = c("table1", "table2", "table3", "table4"),
                                     pvalue.dp = 3,
                                     pvalue.cuts = c(0.05, 0.01),
                                     pvalue.symbol = "*",
                                     zero.symbol = "0",
                                     date.format = "%Y-%m-%d",
                                     dir.save = getwd(),
                                     save.auto = TRUE,
                                     beep.finished = FALSE,
                                     beep.success = 4,
                                     beep.failure = 9,
                                     beep.mixed = 6) {
  util_beep_run(beep.finished, beep.success, beep.failure, beep.mixed, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.generate_mle.tables"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"
  table.style <- match.arg(table.style)
  pvalue.dp <- suppressWarnings(as.integer(pvalue.dp)[1])
  if (is.na(pvalue.dp) || pvalue.dp < 0) stop(FN, ": pvalue.dp must be a whole number >= 0.", call. = FALSE)
  pvalue.cuts <- sort(unique(suppressWarnings(as.numeric(pvalue.cuts))), decreasing = TRUE)
  if (!length(pvalue.cuts) || anyNA(pvalue.cuts) || any(pvalue.cuts <= 0 | pvalue.cuts >= 1))
    stop(FN, ": pvalue.cuts must be numbers between 0 and 1, e.g. c(0.05, 0.01).", call. = FALSE)
  pvalue.symbol <- as.character(pvalue.symbol)
  if (!(length(pvalue.symbol) %in% c(1, length(pvalue.cuts))))
    stop(FN, ": pvalue.symbol must be one symbol or one per pvalue.cuts (", length(pvalue.cuts), ").", call. = FALSE)
  zero.symbol <- if (is.null(zero.symbol) || !length(zero.symbol) || is.na(zero.symbol[1])) "" else as.character(zero.symbol[1])
  key <- function(x) tolower(gsub("[^A-Za-z0-9#]+", "", as.character(x)))

  ## --- 1. load and merge ---------------------------------------------------------
  files <- sort(util_files.list(dir.load, pattern = paste(utils::glob2rx(load.pattern), collapse = "|"),
                                dir.sub = dir.sub, FN = FN))
  log.rows <- list()
  add.log <- function(f, reason, missing = "none")
    log.rows[[length(log.rows) + 1]] <<- data.frame(filepath = f, reason = reason, headers.missing = missing, stringsAsFactors = FALSE)
  parse.date <- function(x) {
    x <- trimws(as.character(x))
    d <- as.Date(x, format = "%m/%d/%Y")
    i <- is.na(d) & grepl("^[0-9]{8}$", x); d[i] <- as.Date(x[i], format = "%Y%m%d")
    i <- is.na(d); d[i] <- suppressWarnings(as.Date(x[i], optional = TRUE))
    d
  }
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  rows <- list(); species.all <- character(0); site.files <- list()
  for (f in files) {
    tmp <- tryCatch(special.read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character"),
                    error = function(e) NULL)
    if (is.null(tmp)) { add.log(f, "could not read file"); next }
    tmp <- special.strip(tmp, strip.special)$df
    h <- names(tmp); k <- key(h)
    i.site <- match("site", k); i.date <- match("date", k); i.tot <- match("totalpasses", k)
    i.hif <- match("hifpasses", k); i.lof <- match("lofpasses", k)
    i.hash <- which(startsWith(k, "#"))
    first.hash <- if (length(i.hash)) min(i.hash) else length(h) + 1
    i.pv <- if (!is.na(i.tot)) setdiff(seq.int(i.tot + 1, length.out = max(0, first.hash - i.tot - 1)),
                                       which(!nzchar(gsub("_", "", k)))) else integer(0)
    miss <- c(if (is.na(i.site)) "Site", if (is.na(i.date)) "Date", if (is.na(i.tot)) "total passes",
              if (!length(i.pv)) "species p-value columns")
    if (length(miss)) { add.log(f, "mismatched headers", paste(miss, collapse = ", ")); next }
    sp.in <- trimws(h[i.pv])
    ## species names in bat.names.out format (lower case); unmatched kept
    sp <- NULL
    utils::capture.output(sp <- tryCatch(as.character(batz.batusa_recode.names(sp.in, batname.format.out = bat.names.out)),
                                         error = function(e) NULL))
    if (length(sp) != length(sp.in)) sp <- sp.in
    sp[is.na(sp) | !nzchar(sp)] <- sp.in[is.na(sp) | !nzchar(sp)]
    sp <- tolower(sp)
    species.all <- unique(c(species.all, sp))
    site <- trimws(tmp[[i.site]]); dt <- trimws(tmp[[i.date]])
    is.all <- grepl("^all\\s*nights$", tolower(dt)) & nzchar(site)
    is.night <- nzchar(site) & !is.all & !is.na(parse.date(dt))
    keep <- is.night | is.all
    if (!any(is.night)) { add.log(f, "no records"); next }
    hash.col <- function(name) { j <- match(key(paste0("#", name)), k); if (is.na(j)) rep(NA_real_, sum(keep)) else num(tmp[[j]][keep]) }
    d <- data.frame(aru.name = site[keep], date = parse.date(ifelse(is.all, NA, dt))[keep],
                    row.type = ifelse(is.all[keep], "all nights", "night"),
                    passes.hif = if (is.na(i.hif)) NA_real_ else num(tmp[[i.hif]][keep]),
                    passes.lof = if (is.na(i.lof)) NA_real_ else num(tmp[[i.lof]][keep]),
                    passes.total = num(tmp[[i.tot]][keep]), stringsAsFactors = FALSE)
    for (j in seq_along(i.pv)) d[[paste0("pvalue.", sp[j])]] <- num(tmp[[i.pv[j]]][keep])
    for (j in seq_along(i.pv)) d[[paste0("passes.", sp[j])]] <- hash.col(sp.in[j])
    d$files.n <- hash.col("Files"); d$files.id <- hash.col("IDs"); d$files.bats <- hash.col("wBats"); d$files.noid <- hash.col("noIDs")
    d$file <- f
    for (s in unique(d$aru.name)) site.files[[s]] <- unique(c(site.files[[s]], f))
    rows[[length(rows) + 1]] <- d
  }
  multi <- names(site.files)[lengths(site.files) > 1]
  if (length(multi)) cat("NOTE: ", FN, " - site(s) found in more than one file, listed once per file: ",
                         paste(multi, collapse = ", "), "\n", sep = "")
  if (!length(rows)) {
    cat(if (!length(files)) "No files matching load.pattern found.\n" else "No file could be merged.\n")
    mle.merged <- data.frame()
  } else {
    cols <- unique(unlist(lapply(rows, names)))
    ## species in the order first found; pvalue.* block then passes.* block
    cols <- c("aru.name", "date", "row.type", "passes.hif", "passes.lof", "passes.total",
              paste0("pvalue.", species.all), paste0("passes.", species.all),
              "files.n", "files.id", "files.bats", "files.noid", "file")
    mle.merged <- do.call(rbind, lapply(rows, function(d) { for (cl in setdiff(cols, names(d))) d[[cl]] <- NA; d[, cols] }))
    if (isTRUE(duplicates.remove)) {
      dup <- duplicated(mle.merged[, setdiff(cols, "file")])
      if (any(dup)) cat("NOTE: ", FN, " - ", sum(dup), " repeated row(s) removed (duplicates.remove).\n", sep = "")
      mle.merged <- mle.merged[!dup, , drop = FALSE]
    }
    ## nights by date within each file block; the summary row last
    blk <- match(paste(mle.merged$file, mle.merged$aru.name), unique(paste(mle.merged$file, mle.merged$aru.name)))
    mle.merged <- mle.merged[order(blk, mle.merged$row.type == "all nights", mle.merged$date), , drop = FALSE]
    rownames(mle.merged) <- NULL
  }

  ## --- 2. tables -----------------------------------------------------------------
  fmt.p <- function(p) {
    r <- round(p, pvalue.dp)
    out <- ifelse(is.na(p), "", formatC(r, format = "f", digits = pvalue.dp))
    if (pvalue.dp > 0) out <- sub("\\.$", "", sub("0+$", "", out))   # 1 not 1.000; 0.98 not 0.980
    sym <- if (length(pvalue.symbol) == 1) strrep(pvalue.symbol, seq_along(pvalue.cuts)) else pvalue.symbol
    ## at or below the highest cut: level 1, plus one for each lower cut the value is below
    lev <- ifelse(!is.na(p) & p <= pvalue.cuts[1],
                  1L + vapply(p, function(v) sum(!is.na(v) & v < pvalue.cuts[-1]), integer(1)), 0L)
    out[lev > 0] <- sym[lev[lev > 0]]
    out
  }
  fmt.n <- function(x) {
    if (zero.symbol == "0") return(x)
    out <- ifelse(is.na(x), "", as.character(x)); out[!is.na(x) & x == 0] <- zero.symbol; out
  }
  sp <- species.all
  spu <- if (tolower(bat.names.out) %in% c("code4", "code6")) toupper(sp) else sp
  n.nights <- if (nrow(mle.merged)) stats::ave(mle.merged$row.type == "night", mle.merged$file, mle.merged$aru.name, FUN = sum) else integer(0)
  date.col <- if (nrow(mle.merged)) ifelse(mle.merged$row.type == "all nights", paste0("All ", n.nights, " Nights"), NA_character_) else character(0)
  base <- function() data.frame(Site = mle.merged$aru.name, Date = date.col, stringsAsFactors = FALSE, check.names = FALSE)
  col.of <- function(pre) mle.merged[paste0(pre, sp)]
  passes <- if (nrow(mle.merged)) mle.merged[c("passes.hif", "passes.lof", "passes.total")] else NULL
  files.df <- if (nrow(mle.merged)) mle.merged[c("files.n", "files.id", "files.bats", "files.noid")] else NULL
  groups <- list()
  if (nrow(mle.merged)) {
    gap <- function(i) stats::setNames(data.frame(rep(NA, nrow(mle.merged))), paste0(".gap", i))
    raw <- cbind(base(), passes, col.of("pvalue."), gap(1), col.of("passes."), gap(2), files.df)
    pv  <- cbind(base(), lapply(passes, fmt.n), lapply(col.of("pvalue."), fmt.p))
    nb  <- cbind(base(), lapply(files.df, fmt.n), lapply(col.of("passes."), fmt.n))
    sub.files <- c("Files", "ID", "Bats", "NoID"); sub.pass <- c("HiF", "LoF", "Total")
    names(raw) <- c("Site", "Date", sub.pass, paste0("p.", spu), ".gap1", paste0("n.", spu), ".gap2", sub.files)
    names(pv)  <- c("Site", "Date", sub.pass, spu)
    names(nb)  <- c("Site", "Date", sub.files, spu)
    all.rows <- seq_len(nrow(mle.merged))
    tab.rows <- if (table.style %in% c("table3", "table4")) which(mle.merged$row.type == "all nights") else all.rows
    pv <- pv[tab.rows, , drop = FALSE]; nb <- nb[tab.rows, , drop = FALSE]
    rownames(pv) <- NULL; rownames(nb) <- NULL
    if (table.style == "table4") {
      ## Date -> Date Start / Date End / Total Nights of each detector (site in its file)
      blk.key <- paste(mle.merged$file, mle.merged$aru.name)
      night <- mle.merged$row.type == "night"
      d.rng <- function(fun) { v <- tapply(as.numeric(mle.merged$date[night]), blk.key[night], fun)
                               as.Date(unname(v[blk.key[tab.rows]]), origin = "1970-01-01") }
      span <- data.frame(`Date Start` = d.rng(min), `Date End` = d.rng(max),
                         `Total Nights` = as.integer(unname(table(blk.key[night])[blk.key[tab.rows]])), check.names = FALSE)
      pv <- cbind(pv[1], span, pv[-(1:2)]); nb <- cbind(nb[1], span, nb[-(1:2)])
    }
    groups <- list(
      Raw = list(df = raw, rows = all.rows, groups = list(c("Passes", 3), c("Species P-values", length(sp)), c("", 1),
                                         c("Species Passes", length(sp)), c("", 1), c("Number of Files", 4))),
      `P-values` = list(df = pv, rows = tab.rows, groups = list(c("Passes", 3), c("Species P-values", length(sp)))),
      Numbers = list(df = nb, rows = tab.rows, groups = list(c("Number of Files", 4), c("Species Passes", length(sp)))))
  }

  ## --- 3. workbook -----------------------------------------------------------------
  xl.date <- function(f) {
    f <- gsub("%Y", "yyyy", f, fixed = TRUE); f <- gsub("%y", "yy", f, fixed = TRUE)
    f <- gsub("%B", "mmmm", f, fixed = TRUE); f <- gsub("%b", "mmm", f, fixed = TRUE)
    f <- gsub("%m", "mm", f, fixed = TRUE); f <- gsub("%d", "dd", f, fixed = TRUE)
    f <- gsub("%e", "d", f, fixed = TRUE); f
  }
  write.sheet <- function(wb, name, g, style) {
    df <- g$df; gr <- g$groups; idx <- g$rows   # idx: mle.merged row of each df row
    openxlsx::addWorksheet(wb, name, gridLines = TRUE)
    font <- function(...) openxlsx::createStyle(fontName = "Aptos Narrow", fontSize = 11, halign = "center", valign = "center", ...)
    s.body <- font(); s.date <- font(numFmt = xl.date(date.format))
    nc <- ncol(df)
    nid <- if (style == "table4" && name != "Raw") 4L else 2L   # leading id columns (Site, Date / Site, Date Start, Date End, Total Nights)
    ## the body column index of each group (first group boxed)
    starts <- nid + 1 + cumsum(c(0, vapply(gr, function(x) as.integer(x[2]), 1L)))[seq_along(gr)]
    ends <- starts + vapply(gr, function(x) as.integer(x[2]), 1L) - 1
    site.key <- paste(mle.merged$file, mle.merged$aru.name)[idx]
    blocks <- if (style == "table2" && name != "Raw") split(seq_len(nrow(df)), factor(site.key, levels = unique(site.key)))
              else list(seq_len(nrow(df)))
    r0 <- 1
    for (b in seq_along(blocks)) {
      rr <- blocks[[b]]
      ## header rows: Site / Date merged over two rows; group titles merged over their columns
      openxlsx::writeData(wb, name, data.frame(t(c(names(df)[1:nid], rep("", nc - nid)))), startRow = r0, colNames = FALSE)
      for (i in seq_along(gr)) {
        openxlsx::writeData(wb, name, gr[[i]][1], startCol = starts[i], startRow = r0)
        if (ends[i] > starts[i]) openxlsx::mergeCells(wb, name, cols = starts[i]:ends[i], rows = r0)
      }
      sub.names <- sub("^[pn]\\.", "", names(df)); sub.names[1:nid] <- ""; sub.names[startsWith(names(df), ".gap")] <- ""
      openxlsx::writeData(wb, name, data.frame(t(sub.names)), startRow = r0 + 1, colNames = FALSE)
      for (cc in seq_len(nid)) openxlsx::mergeCells(wb, name, cols = cc, rows = r0:(r0 + 1))
      openxlsx::addStyle(wb, name, font(border = "Top", borderStyle = "thin"), rows = r0, cols = 1:nc, gridExpand = TRUE)
      openxlsx::addStyle(wb, name, font(border = "Bottom", borderStyle = "thin"), rows = r0 + 1, cols = 1:nc, gridExpand = TRUE)
      openxlsx::addStyle(wb, name, font(border = "TopBottom", borderStyle = "thin", wrapText = TRUE), rows = r0:(r0 + 1), cols = seq_len(nid), gridExpand = TRUE)
      ## body: dates as Excel dates on night rows, "All <n> Nights" on summary rows
      body <- df[rr, , drop = FALSE]
      b.start <- r0 + 2
      openxlsx::writeData(wb, name, body[, if (nid == 4) 1:4 else 1, drop = FALSE], startCol = 1, startRow = b.start, colNames = FALSE)
      for (cc in (nid + 1):nc) {
        v <- body[[cc]]
        if (is.numeric(v) || is.logical(v)) { openxlsx::writeData(wb, name, v, startCol = cc, startRow = b.start); next }
        vn <- suppressWarnings(as.numeric(v))
        for (j in seq_along(v)) if (!is.na(v[j]) && nzchar(v[j]))
          openxlsx::writeData(wb, name, if (is.na(vn[j])) v[j] else vn[j], startCol = cc, startRow = b.start + j - 1)
      }
      if (nid == 2) for (j in seq_along(rr)) {
        v <- if (is.na(body$Date[j])) mle.merged$date[idx[rr[j]]] else body$Date[j]
        openxlsx::writeData(wb, name, v, startCol = 2, startRow = b.start + j - 1)
      }
      rows.b <- b.start + seq_along(rr) - 1
      openxlsx::addStyle(wb, name, s.body, rows = rows.b, cols = 1:nc, gridExpand = TRUE)
      if (nid == 4) openxlsx::addStyle(wb, name, s.date, rows = rows.b, cols = 2:3, gridExpand = TRUE)
      else openxlsx::addStyle(wb, name, s.date, rows = rows.b[!is.na(mle.merged$date[idx[rr]])], cols = 2, gridExpand = TRUE)
      ## box round the first group; lines above and below each summary row
      first <- starts[1]:ends[1]
      openxlsx::addStyle(wb, name, font(border = c("left"), borderStyle = "thin"), rows = rows.b, cols = first[1], gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, name, font(border = c("right"), borderStyle = "thin"), rows = rows.b, cols = utils::tail(first, 1), gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, name, font(border = c("left"), borderStyle = "thin"), rows = r0:(r0 + 1), cols = first[1], gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, name, font(border = c("right"), borderStyle = "thin"), rows = r0:(r0 + 1), cols = utils::tail(first, 1), gridExpand = TRUE, stack = TRUE)
      ## (table3 / table4: every row is a summary row - no extra lines)
      sum.rows <- if (style %in% c("table3", "table4") && name != "Raw") integer(0) else rows.b[mle.merged$row.type[idx[rr]] == "all nights"]
      if (style %in% c("table3", "table4") && name != "Raw")
        openxlsx::addStyle(wb, name, font(border = "Bottom", borderStyle = "thin"), rows = utils::tail(rows.b, 1), cols = 1:nc, gridExpand = TRUE, stack = TRUE)
      if (length(sum.rows)) openxlsx::addStyle(wb, name, font(border = "TopBottom", borderStyle = "thin"), rows = sum.rows,
                                               cols = 1:nc, gridExpand = TRUE, stack = TRUE)
      r0 <- utils::tail(rows.b, 1) + 2
    }
    openxlsx::setColWidths(wb, name, cols = 1:nc, widths = c(16, if (nid == 4) c(12, 12, 8.7) else 17, rep(8.7, nc - nid)))
    invisible(wb)
  }
  pj <- if (is.null(project.name) || !length(project.name) || is.na(project.name[1]) || !nzchar(trimws(project.name[1]))) "" else
    paste0(gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(project.name[1]))), "_")
  out.file <- NA_character_
  if (length(groups)) {
    if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)
    wb <- openxlsx::createWorkbook()
    for (nm in names(groups)) write.sheet(wb, nm, groups[[nm]], table.style)
    f.out <- file.path(dir.save, paste0(pj, "mle.tables_", format(Sys.time(), "%Y%m%d%H%M%S"), ".xlsx"))
    tbls <- lapply(groups, function(g) g$df[!startsWith(names(g$df), ".gap")])
    tbls$function.setting <- sv$setting()
    util_save_setting_tab(wb, tbls$function.setting)
    res <- sv$out(tbls, f.out, function(.f) openxlsx::saveWorkbook(wb, .f, overwrite = TRUE))
    if (sv$save && file.exists(f.out)) out.file <- f.out
  }

  result <- list(mle.merged = mle.merged, tables = lapply(groups, function(g) g$df[!startsWith(names(g$df), ".gap")]),
                 file = out.file)
  if (isTRUE(log.file)) {
    if (length(log.rows)) {
      result$mle.merged_log.file <- do.call(rbind, log.rows)
      cat("NOTE: ", FN, " - ", length(log.rows), " file(s) skipped - see mle.merged_log.file.\n", sep = "")
    } else if (length(files)) cat(sprintf("All %d files successfully merged, no log file created\n", length(files)))
  }
  for (nm in intersect(c("mle.merged", "mle.merged_log.file"), names(result))) assign(nm, result[[nm]], envir = parent.frame())
  invisible(result)
  })
}
