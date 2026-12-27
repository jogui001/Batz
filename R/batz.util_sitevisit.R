## Survey123 ARU site-visit forms: reading, merging and the rules for their records (internal helpers of
## batz.prep_survey123.aru.list(); sitevisit.to.date() and the date helpers are also used by other functions).

#' Merge the Survey123 site-visit forms (internal)
#'
#' Reads every file of \code{load.pattern}, identifies the form version of
#' each sheet, gives it the Batz headers and applies the site-form rules
#' (project name, deployment date, consolidated GlobalID, DBH, "_other"
#' headers, deployment history). See \code{batz.prep_survey123.aru.list()},
#' "Survey123 forms". Returns \code{NULL} when no file matches, else
#' \code{list(out, tabs, log, db, n.unknown)}.
#' @keywords internal
#' @noRd
sitevisit.forms.merge <- function(project.name, dir.load, dir.sub, load.pattern, header.combo, header.dates, header.uniqueid,
                                  survey123.forms_new.headers, FN) {
  key <- function(x) tolower(gsub("[^A-Za-z0-9]", "", x))
  is.blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x))) | tolower(trimws(as.character(x))) %in% c("na", "n/a")

  ## --- 1. header database (+ survey123.forms_new.headers) ----------------------------------
  db <- survey123.forms()                     # Batz_reference_db tabs DB_s123.forms.*
  ch <- db$Choices
  tab.col <- function(d) grep("^aru\\..*_Batz\\.headers", names(d), ignore.case = TRUE)[1]
  ## the database's tabs as one long table: tab, row, batz.header, version,
  ## survey123.header
  to.long <- function(db) {
    out <- list()
    for (t in setdiff(names(db), "Choices")) {
      d <- db[[t]]; th <- tab.col(d); bh <- which(tolower(names(d)) == "batz.headers")[1]
      for (v in setdiff(seq_along(d), c(th, bh))) {
        out[[length(out) + 1]] <- data.frame(tab = t, row = seq_len(nrow(d)), batz.header = trimws(d[[bh]]),
                                             version = names(d)[v], survey123.header = trimws(d[[v]]),
                                             stringsAsFactors = FALSE)
      }
    }
    do.call(rbind, out)
  }

  ## 2026-10-30, per Josh: a workbook that can't be opened gets a plain
  ## message instead of readxl's "zip file ... cannot be opened"
  xl.check <- function(f) {
    nm <- basename(f)
    lock <- file.path(dirname(f), c(paste0("~$", nm), paste0("~$", substring(nm, 3))))
    if (any(file.exists(lock))) {
      stop(nm, " is open in another program and cannot be loaded. Close it and re-run code.", call. = FALSE)
    }
    sz <- file.size(f)
    if (is.na(sz) || sz == 0) {
      stop(nm, " is empty (0 bytes) - if it is in OneDrive, it may not have finished downloading. ",
           "Open the folder, wait for the file to sync, and re-run code.", call. = FALSE)
    }
    head4 <- tryCatch(readBin(f, "raw", 4), error = function(e) NULL)
    if (is.null(head4)) {
      stop(nm, " is open in another program and cannot be loaded. Close it and re-run code.", call. = FALSE)
    }
    if (grepl("\\.xlsx$", nm, ignore.case = TRUE) && !identical(head4[1:2], as.raw(c(0x50, 0x4b)))) {
      if (identical(head4, as.raw(c(0xd0, 0xcf, 0x11, 0xe0)))) {
        stop(nm, " is password-protected (or an old .xls saved as .xlsx) and cannot be loaded. ",
             "Remove the password / save it as .xlsx in Excel and re-run code.", call. = FALSE)
      }
      stop(nm, " is not a readable .xlsx file (it may be damaged or another file type renamed .xlsx).", call. = FALSE)
    }
    invisible(TRUE)
  }
  xl.sheets <- function(f) {
    xl.check(f)
    tryCatch(readxl::excel_sheets(f), error = function(e) {
      if (grepl("cannot be opened|zip file", conditionMessage(e))) {
        stop(basename(f), " is open in another program and cannot be loaded. Close it and re-run code.",
             "\n  (If it is not open, the file may be damaged - open it in Excel, save it, and re-run code.)", call. = FALSE)
      }
      stop(basename(f), " could not be read: ", conditionMessage(e), call. = FALSE)
    })
  }

  read.tab.list <- function(x) {
    if (is.null(x) || (length(x) == 1 && is.atomic(x) && is.na(x))) return(list())
    if (is.character(x)) {
      out <- list()
      for (f in x) {
        if (!file.exists(f)) stop("survey123.forms_new.headers file not found: ", f, call. = FALSE)
        for (s in xl.sheets(f)) {
          out[[s]] <- as.data.frame(readxl::read_excel(f, s, col_types = "text", .name_repair = "minimal"),
                                    check.names = FALSE, stringsAsFactors = FALSE)
        }
      }
      return(out)
    }
    if (is.data.frame(x)) return(list(x))
    if (is.list(x)) return(x)
    stop("survey123.forms_new.headers must be NA, a workbook path, a data frame or a named list of data frames.", call. = FALSE)
  }
  add <- read.tab.list(survey123.forms_new.headers)
  for (i in seq_along(add)) {
    d <- as.data.frame(add[[i]], check.names = FALSE, stringsAsFactors = FALSE)
    d <- d[, nzchar(names(d)), drop = FALSE]
    nm <- if (!is.null(names(add)) && nzchar(names(add)[i])) names(add)[i] else ""
    if (tolower(nm) == "choices" || all(c("list_name", "name", "label") %in% names(d))) {
      if (!all(c("list_name", "name", "label") %in% names(d))) stop("survey123.forms_new.headers Choices tab needs list_name, name and label columns.", call. = FALSE)
      d <- d[, c("list_name", "name", "label")]
      d[] <- lapply(d, function(v) trimws(as.character(v)))
      d <- d[!is.blank(d$list_name), , drop = FALSE]
      new.ch <- rbind(ch, d)
      ch <- new.ch[!duplicated(new.ch[, c("list_name", "name")]), , drop = FALSE]
      next
    }
    th <- tab.col(d)
    bh <- which(tolower(names(d)) == "batz.headers")[1]
    if (ncol(d) < 3 || is.na(th) || is.na(bh)) {
      stop("survey123.forms_new.headers tab '", nm, "' needs at least three columns: batz.headers, aru.<tabname>_batz.headers ",
           "and one or more form-version columns.", call. = FALSE)
    }
    if (!nzchar(nm)) {                        # tab name from aru.<tab>$...
      pre <- sub("^aru\\.([^$]+)\\$.*$", "\\1", d[[th]][grepl("^aru\\.[^$]+\\$", d[[th]])])
      nm <- if (length(pre) > 0) names(sort(table(pre), decreasing = TRUE))[1] else
        sub("^aru\\.(.+?)_Batz\\.headers.*$", "\\1", names(d)[th], ignore.case = TRUE)
    }
    d[] <- lapply(d, function(v) trimws(as.character(v)))
    d <- d[!is.blank(d[[bh]]), , drop = FALSE]
    names(d)[th] <- paste0("aru.", nm, "_batz.headers"); names(d)[bh] <- "batz.headers"
    vers <- names(d)[-c(th, bh)]
    if (!(nm %in% names(db))) {
      db[[nm]] <- d[, c(th, bh, setdiff(seq_along(d), c(th, bh))), drop = FALSE]
    } else {
      ## rows matched on the tab header + Batz header (+ how many times that
      ## pair has come up, for headers listed twice); a version already in
      ## the database is replaced
      old <- db[[nm]]; names(old)[tab.col(old)] <- names(d)[th]
      kc <- c(names(d)[th], "batz.headers")
      old$.k <- paste(old[[kc[1]]], old[[kc[2]]], stats::ave(seq_len(nrow(old)), old[[kc[1]]], old[[kc[2]]], FUN = seq_along))
      d$.k   <- paste(d[[kc[1]]], d[[kc[2]]], stats::ave(seq_len(nrow(d)), d[[kc[1]]], d[[kc[2]]], FUN = seq_along))
      old <- old[, setdiff(names(old), vers), drop = FALSE]
      newrows <- d[!(d$.k %in% old$.k), c(".k", kc), drop = FALSE]
      if (nrow(newrows) > 0) old <- merge(old, newrows, all = TRUE, sort = FALSE)
      old <- old[order(match(old$.k, unique(c(old$.k[!(old$.k %in% newrows$.k)], newrows$.k)))), , drop = FALSE]
      for (v in vers) old[[v]] <- d[[v]][match(old$.k, d$.k)]
      old$.k <- NULL; rownames(old) <- NULL
      db[[nm]] <- old[, c(kc, setdiff(names(old), kc)), drop = FALSE]
    }
    cat("NOTE: survey123.forms_new.headers - tab '", nm, "' added/updated: ", paste(vers, collapse = ", "), "\n", sep = "")
  }
  db$Choices <- ch
  hdr <- to.long(db)
  hdr <- hdr[!is.blank(hdr$batz.header), , drop = FALSE]
  tabs <- unique(hdr$tab)
  ## earlier spellings of Batz headers, read as the corrected ones
  renamed <- if (exists("survey123.ref.renamed", mode = "function")) survey123.ref.renamed() else
    data.frame(header.old = character(0), header.new = character(0))

  ## --- 2. one empty data frame per form type -------------------------------
  batz.cols <- lapply(setNames(tabs, tabs), function(t) {
    h <- hdr[hdr$tab == t, , drop = FALSE]
    unique(h$batz.header[order(h$row)])
  })
  out <- lapply(batz.cols, function(cols) {
    df <- as.data.frame(setNames(replicate(length(cols) + 1, character(0), simplify = FALSE),
                                 c("form.version", cols)), check.names = FALSE, stringsAsFactors = FALSE)
    df
  })
  parts <- lapply(setNames(tabs, tabs), function(t) list())
  parts.file <- lapply(setNames(tabs, tabs), function(t) character(0))   # input file of each part (2026-10-30)

  ## --- 3. find the files ---------------------------------------------------
  all.f <- util_files.list(dir.load, dir.sub = dir.sub, FN = FN)   # every folder checked
  rx <- vapply(load.pattern, utils::glob2rx, character(1))
  files <- all.f[vapply(basename(all.f), function(b) any(grepl(paste(rx, collapse = "|"), b, ignore.case = TRUE)), logical(1))]
  files <- files[!grepl("^~\\$", basename(files)) & grepl("\\.(xlsx?|csv)$", files, ignore.case = TRUE)]
  if (length(files) == 0) return(NULL)

  ## --- 4. read, identify, rename, append ----------------------------------
  log <- list()
  site.tabs <- character(0)                  # tabs given $site (input had $aru.name and $site)
  versions <- unique(hdr[, c("tab", "version")])
  for (f in files) {
    is.csv <- grepl("\\.csv$", f, ignore.case = TRUE)
    for (s in if (is.csv) sitevisit.csv.name(f) else xl.sheets(f)) {
      d <- if (is.csv) sitevisit.read.csv(f) else
        as.data.frame(readxl::read_excel(f, s, .name_repair = "minimal"), check.names = FALSE, stringsAsFactors = FALSE)
      if (ncol(d) == 0) next
      src <- key(names(d))
      ## Survey123's own system fields (ObjectID, GlobalID, Creator, x, y ...)
      ## are in every form, so they don't count when identifying the form
      sys.keys <- c("objectid", "globalid", "parentglobalid", "creationdate", "creator", "editdate", "editor", "x", "y")
      score.src <- setdiff(unique(src[nzchar(src)]), sys.keys)
      ## score every version, plus each tab's own Batz headers
      cand <- rbind(versions, data.frame(tab = tabs, version = "batz.headers", stringsAsFactors = FALSE))
      cand$matched <- vapply(seq_len(nrow(cand)), function(k) {
        h <- hdr[hdr$tab == cand$tab[k], , drop = FALSE]
        ref <- if (cand$version[k] == "batz.headers") c(h$batz.header, renamed$header.old[renamed$header.new %in% h$batz.header]) else
          h$survey123.header[h$version == cand$version[k]]
        sum(score.src %in% key(ref[!is.blank(ref)]))
      }, numeric(1))
      best <- cand[order(-cand$matched), , drop = FALSE][1, ]
      n.src <- max(1, length(score.src))
      if (best$matched < 3 || best$matched / n.src < 0.5) {
        cat("NOTE: skipped ", basename(f), " [", s, "] - its headers don't match a form in the database\n", sep = "")
        log[[length(log) + 1]] <- data.frame(file = basename(f), sheet = s, tab = NA, form.version = NA, rows = nrow(d),
                                             headers.matched = best$matched, headers.not.used = "", stringsAsFactors = FALSE)
        next
      }
      t <- best$tab
      h <- hdr[hdr$tab == t, , drop = FALSE]
      if (best$version == "batz.headers") {
        map <- data.frame(from = h$batz.header, to = h$batz.header, stringsAsFactors = FALSE)
        old <- renamed[renamed$header.new %in% h$batz.header, , drop = FALSE]
        map <- unique(rbind(map, data.frame(from = old$header.old, to = old$header.new, stringsAsFactors = FALSE)))
        ## an already-standardized sheet keeps its own form.version if it has one
        fv <- if ("form.version" %in% names(d)) as.character(d$form.version) else "batz.headers"
      } else {
        h <- h[h$version == best$version & !is.blank(h$survey123.header), , drop = FALSE]
        map <- data.frame(from = h$survey123.header, to = h$batz.header, stringsAsFactors = FALSE)
        fv <- best$version
      }
      target <- map$to[match(src, key(map$from))]
      ## input headers with both $aru.name and $site: both are kept in the output
      if (any(src == "aruname") && any(src == "site")) {
        target[src == "aruname"] <- "aru.name"
        target[src == "site"] <- "site"
        site.tabs <- union(site.tabs, t)
      }
      unused <-names(d)[is.na(target) & key(names(d)) != "formversion"]
      if (length(unused) > 0) {
        cat("NOTE: ", basename(f), " [", s, "] - ", length(unused), " column(s) not in the ", t,
            " database, not carried over: ", paste(utils::head(unused, 10), collapse = ", "),
            if (length(unused) > 10) " ..." else "", "\n", sep = "")
      }
      new <- out[[t]][rep(NA_integer_, nrow(d)), , drop = FALSE]
      rownames(new) <- NULL
      new$form.version <- rep(fv, length.out = nrow(d))
      for (tg in unique(target[!is.na(target)])) {
        idx <- which(target == tg)
        if (tg == "aru.name") idx <- idx[order(src[idx] != "aruname")]   # the $aru.name column first
        v <- d[[idx[1]]]
        for (j in idx[-1]) {                 # same Batz header twice: first non-blank
          w <- d[[j]]
          if (inherits(v, "POSIXct") || inherits(w, "POSIXct")) {
            fill <- is.na(v) & !is.na(w); if (any(fill)) v[fill] <- w[fill]
          } else {
            vc <- as.character(v); wc <- as.character(w)
            use <- (is.blank(vc) | tolower(trimws(vc)) == "other") & !is.blank(wc)
            vc[use] <- wc[use]; v <- vc
          }
        }
        new[[tg]] <- v
      }
      parts[[t]][[length(parts[[t]]) + 1]] <- new
      ## CSV exports have one table per file: the CSV files of one folder count as one file
      parts.file[[t]] <- c(parts.file[[t]], if (is.csv) file.path(dirname(f), "*.csv") else f)
      log[[length(log) + 1]] <- data.frame(file = basename(f), sheet = s, tab = t, form.version = fv[1], rows = nrow(d),
                                           headers.matched = best$matched, headers.not.used = paste(unused, collapse = "; "),
                                           stringsAsFactors = FALSE)
    }
  }

  ## --- 4a. $site column (just after $aru.name) in the tabs whose input had both
  for (t in site.tabs) {
    if (!"site" %in% names(out[[t]])) {
      at <- match("aru.name", names(out[[t]])); if (is.na(at)) at <- ncol(out[[t]])
      out[[t]]$site <- character(0)
      out[[t]] <- out[[t]][, append(setdiff(names(out[[t]]), "site"), "site", after = at), drop = FALSE]
    }
    parts[[t]] <- lapply(parts[[t]], function(x) {
      if (!"site" %in% names(x)) x$site <- rep(NA_character_, nrow(x))
      x[, names(out[[t]]), drop = FALSE]
    })
  }

  ## --- 4b. project.name from the other tabs of the same file (2026-10-30, per Josh)
  ## Every tab gets $project.name. A record without one takes it from a record
  ## in another tab of the same input file with the same GlobalID /
  ## ParentGlobalID (any *globalid* header), else the same site (site /
  ## site.name), else the same aru.name; if none is found: "unknown.check".
  pj <- "project.name"
  for (t in tabs) {
    if (pj %in% names(out[[t]])) next
    at <- match("aru.name", names(out[[t]]))
    at <- if (is.na(at)) match("form.version", names(out[[t]])) else at - 1
    add.pj <- function(x) {
      x[[pj]] <- if (nrow(x) > 0) NA_character_ else character(0)
      x[, append(setdiff(names(x), pj), pj, after = at), drop = FALSE]
    }
    out[[t]] <- add.pj(out[[t]])
    parts[[t]] <- lapply(parts[[t]], add.pj)
  }
  gid.cols <- function(x) grep("globalid", names(x), ignore.case = TRUE, value = TRUE)
  site.cols <- function(x) names(x)[key(names(x)) %in% c("site", "sitename")]
  key.vals <- function(x, cols) {           # one character vector of values per row, over several columns
    if (length(cols) == 0) return(rep(list(character(0)), nrow(x)))
    m <- vapply(cols, function(cl) tolower(trimws(as.character(x[[cl]]))), character(nrow(x)))
    m <- matrix(m, nrow = nrow(x))
    lapply(seq_len(nrow(x)), function(r) { v <- m[r, ]; v[!is.na(v) & nzchar(v) & v != "na"] })
  }
  n.unknown <- 0
  pieces <- do.call(rbind, lapply(tabs, function(t) if (length(parts[[t]]) > 0)
    data.frame(tab = t, k = seq_along(parts[[t]]), file = parts.file[[t]], stringsAsFactors = FALSE)))
  if (!is.null(pieces)) for (i in seq_len(nrow(pieces))) {
    x <- parts[[pieces$tab[i]]][[pieces$k[i]]]
    need <- which(is.blank(x[[pj]]))
    if (length(need) == 0) next
    others <- pieces[pieces$file == pieces$file[i] & !(pieces$tab == pieces$tab[i] & pieces$k == pieces$k[i]), , drop = FALSE]
    donors <- lapply(seq_len(nrow(others)), function(j) parts[[others$tab[j]]][[others$k[j]]])
    donors <- Filter(function(y) any(!is.blank(y[[pj]])), donors)
    for (getcols in list(gid.cols, site.cols, function(y) intersect("aru.name", names(y)))) {
      if (length(need) == 0 || length(donors) == 0) break
      lookup <- do.call(rbind, lapply(donors, function(y) {
        y <- y[!is.blank(y[[pj]]), , drop = FALSE]
        kv <- key.vals(y, getcols(y))
        if (length(unlist(kv)) == 0) return(NULL)
        data.frame(val = unlist(kv), proj = rep(as.character(y[[pj]]), lengths(kv)), stringsAsFactors = FALSE)
      }))
      if (is.null(lookup)) next
      kv <- key.vals(x[need, , drop = FALSE], getcols(x))
      found <- vapply(kv, function(v) {
        p <- lookup$proj[lookup$val %in% v]
        if (length(p) == 0) NA_character_ else names(sort(table(p), decreasing = TRUE))[1]
      }, character(1))
      x[[pj]][need[!is.na(found)]] <- found[!is.na(found)]
      need <- need[is.na(found)]
    }
    if (length(need) > 0) { x[[pj]][need] <- "unknown.check"; n.unknown <- n.unknown + length(need) }
    parts[[pieces$tab[i]]][[pieces$k[i]]] <- x
  }

  ## --- 5. stack (a column whose type differs between files becomes text) ---
  as.text <- function(v) if (inherits(v, "POSIXct")) format(v, "%Y-%m-%d %H:%M:%S") else as.character(v)
  for (t in tabs) {
    p <- parts[[t]]
    if (length(p) == 0) next
    for (cl in names(out[[t]])) {
      cls <- unique(vapply(p, function(x) if (all(is.na(x[[cl]]))) NA_character_ else class(x[[cl]])[1], character(1)))
      cls <- cls[!is.na(cls)]
      if (length(cls) > 1) p <- lapply(p, function(x) { x[[cl]] <- as.text(x[[cl]]); x })
      else if (length(cls) == 1 && cls == "POSIXct") p <- lapply(p, function(x) {
        if (!inherits(x[[cl]], "POSIXct")) x[[cl]] <- as.POSIXct(x[[cl]], tz = "UTC"); x })
    }
    out[[t]] <- do.call(rbind, p)
    rownames(out[[t]]) <- NULL
  }
  log <- if (length(log) > 0) do.call(rbind, log) else
    data.frame(file = character(0), sheet = character(0), tab = character(0), form.version = character(0),
               rows = integer(0), headers.matched = integer(0), headers.not.used = character(0))

  ## --- 5-. keep only the projects in project.name ---------------------------
  pk <- function(x) gsub("\\s+", "", tolower(as.character(x)))
  pj.want <- if (is.null(project.name)) character(0) else trimws(unlist(strsplit(as.character(project.name), ";")))
  pj.want <- pj.want[!is.na(pj.want) & nzchar(pj.want)]
  if (length(pj.want) > 0) {
    found <- unique(unlist(lapply(tabs, function(t) if ("project.name" %in% names(out[[t]])) out[[t]]$project.name)))
    found <- sort(unique(found[!is.na(found) & nzchar(found)]))
    miss <- pj.want[!pk(pj.want) %in% pk(found)]
    if (length(miss) > 0)
      stop('project.name "', paste(miss, collapse = '", "'), '" not in the files. Projects found: ',
           paste(found, collapse = ", "), call. = FALSE)
    for (t in tabs) {
      d <- out[[t]]
      if (!"project.name" %in% names(d) || nrow(d) == 0) next
      keep <- pk(d$project.name) %in% pk(pj.want)
      if (any(!keep)) cat(t, ": ", sum(!keep), " record(s) of other projects left out\n", sep = "")
      out[[t]] <- d[keep, , drop = FALSE]; rownames(out[[t]]) <- NULL
    }
    n.unknown <- sum(vapply(tabs, function(t) sum(out[[t]]$project.name %in% "unknown.check"), numeric(1)))
  }

  ## --- 5a. deployment date from the habitat assessment date -----------------
  out[tabs] <- sitevisit.deploy.date(out[tabs], header.combo = header.combo, header.dates = header.dates)

  ## --- 5a2. habitat $date = the earlier of the two dates, as YYYY-MM-DD ------
  if ("habitat" %in% tabs) out$habitat <- sitevisit.habitat.date(out$habitat)

  ## --- 5b. consolidated GlobalID (2026-10-30, per Josh) ---------------------
  has.rows <- tabs[vapply(tabs, function(t) nrow(out[[t]]) > 0, logical(1))]
  if (length(has.rows) > 0) {
    out[has.rows] <- batz.prep_consolidate.globalID(out[has.rows], header.combo = header.combo,
                                                            header.uniqueid = header.uniqueid, header.dates = header.dates)
  }

  ## --- 5c. DBH: extra trunks merged into one column + overall DBH -----------
  for (t in tabs) out[[t]] <- sitevisit.dbh.merge(out[[t]])

  ## --- 5d. "_other" values into their base header (2026-11-07, per Josh) ---
  for (t in tabs) out[[t]] <- sitevisit.other.merge(out[[t]], t)

  ## --- 5e. deployment history + recording schedules (2026-11-07, per Josh) --
  sch <- sitevisit.schedules()
  out[["deployment.history"]] <- sitevisit.deployment.history(out[tabs], sch)
  used <- unique(c(out$deployment.history$aru.schedule, out$deployment.history$aru.schedule_new))
  out[["aru.scheduals"]] <- sch[sch$aru.schedule %in% used, , drop = FALSE]
  rownames(out$aru.scheduals) <- NULL
  list(out = out, tabs = tabs, log = log, db = db, n.unknown = n.unknown)
}


#' Merge extra-trunk DBH columns and add the overall DBH (internal)
#'
#' For each of \code{vegetation.tree_tree1.dbh} ... \code{tree3.dbh} and
#' \code{vegetation.snag_snag1.dbh} ... \code{snag3.dbh}: columns with the
#' same name plus a number (\code{...dbh2}, \code{...dbh3}) or
#' \code{_other} (\code{...dbh_other}) are merged into it, values separated
#' by ";", and removed. \code{<column>.overall} = square root of the sum of
#' the squared DBH values, placed right after the column. \code{<column>_average}
#' (Survey123's average) is removed.
#' @keywords internal
#' @noRd
sitevisit.dbh.merge <- function(d) {
  if (is.null(d) || ncol(d) == 0) return(d)
  bases <- c(paste0("vegetation.tree_tree", 1:3, ".dbh"), paste0("vegetation.snag_snag", 1:3, ".dbh"))
  txt <- function(v) { v <- if (inherits(v, "POSIXct")) format(v) else as.character(v); v <- trimws(v); v[is.na(v)] <- ""; v }
  d <- d[, setdiff(names(d), paste0(bases, "_average")), drop = FALSE]   # Survey123's own averages
  for (b in bases) {
    if (!b %in% names(d)) next
    rx <- paste0("^", gsub(".", "\\.", b, fixed = TRUE), "(\\d+|_other)$")
    extra <- grep(rx, names(d), value = TRUE)
    ## order: dbh, dbh2, dbh3, ..., dbh_other
    num <- suppressWarnings(as.integer(sub(".*dbh", "", extra)))
    extra <- extra[order(is.na(num), num)]
    if (length(extra)) {
      vals <- lapply(c(b, extra), function(cl) txt(d[[cl]]))
      d[[b]] <- vapply(seq_len(nrow(d)), function(i) {
        v <- vapply(vals, `[`, character(1), i); v <- v[nzchar(v)]
        if (length(v)) paste(v, collapse = ";") else NA_character_
      }, character(1))
      d <- d[, setdiff(names(d), extra), drop = FALSE]
    }
    ov <- vapply(txt(d[[b]]), function(x) {
      v <- suppressWarnings(as.numeric(trimws(strsplit(x, ";", fixed = TRUE)[[1]])))
      v <- v[!is.na(v)]
      if (length(v)) round(sqrt(sum(v^2)), 3) else NA_real_
    }, numeric(1), USE.NAMES = FALSE)
    nm <- paste0(b, ".overall")
    d[[nm]] <- NULL
    at <- match(b, names(d))
    d <- cbind(d[seq_len(at)], stats::setNames(data.frame(ov), nm), d[-seq_len(at)])
  }
  d
}


#' Fill a blank deployment date from the habitat assessment date (internal)
#'
#' A record with \code{$date.habitat.assessment} but no
#' \code{$date.deployment} gets \code{$date.deployment} =
#' \code{$date.habitat.assessment} when no other record of the same site
#' (\code{header.combo}, any tab) has an earlier date (first non-blank of
#' \code{header.dates}). \code{tabs} is a named list of data frames.
#' @keywords internal
#' @noRd
sitevisit.deploy.date <- function(tabs, header.combo = c("project.name", "aru.name"),
                                  header.dates = c("date.habitat.assessment", "date.deployment", "date")) {
  ha <- "date.habitat.assessment"; dp <- "date.deployment"
  to.date <- sitevisit.to.date
  blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  key <- function(d) {
    if (!all(header.combo %in% names(d))) return(rep(NA_character_, nrow(d)))
    k <- do.call(paste, c(lapply(header.combo, function(h) tolower(trimws(as.character(d[[h]])))), sep = "\r"))
    k[Reduce(`|`, lapply(header.combo, function(h) blank(d[[h]])))] <- NA
    k
  }
  ## every record's date (first non-blank of header.dates) and site, across tabs
  recs <- do.call(rbind, lapply(names(tabs), function(t) {
    d <- tabs[[t]]
    if (!is.data.frame(d) || nrow(d) == 0) return(NULL)
    dt <- rep(as.Date(NA), nrow(d))
    for (h in intersect(header.dates, names(d))) { f <- is.na(dt); dt[f] <- to.date(d[[h]])[f] }
    data.frame(tab = t, row = seq_len(nrow(d)), key = key(d), date = dt, stringsAsFactors = FALSE)
  }))
  if (is.null(recs)) return(tabs)
  recs <- recs[!is.na(recs$key) & !is.na(recs$date), , drop = FALSE]
  n <- 0
  for (t in names(tabs)) {
    d <- tabs[[t]]
    if (!is.data.frame(d) || nrow(d) == 0 || !all(c(ha, dp) %in% names(d))) next
    k <- key(d); hd <- to.date(d[[ha]])
    cand <- which(!blank(d[[ha]]) & !is.na(hd) & blank(d[[dp]]) & !is.na(k))
    for (i in cand) {
      other <- recs[recs$key == k[i] & !(recs$tab == t & recs$row == i), , drop = FALSE]
      if (any(other$date < hd[i])) next                              # an earlier record of this site
      v <- d[[ha]][i]
      if (inherits(d[[dp]], "POSIXct") && !inherits(v, "POSIXct")) v <- as.POSIXct(format(hd[i]), tz = "UTC")
      else if (!inherits(d[[dp]], "POSIXct") && inherits(v, "POSIXct")) {
        if (is.logical(d[[dp]]) && all(is.na(d[[dp]]))) d[[dp]] <- as.POSIXct(d[[dp]], tz = "UTC")
        else v <- format(v, "%Y-%m-%d %H:%M:%S")
      }
      if (inherits(d[[dp]], "POSIXct") && inherits(v, "POSIXct")) attr(d[[dp]], "tzone") <- attr(v, "tzone")   # same clock time
      d[[dp]][i] <- v; n <- n + 1
    }
    tabs[[t]] <- d
  }
  if (n > 0) cat("NOTE: batz.prep_survey123.aru.list - ", n, " record(s) had no date.deployment and no earlier record ",
                 "for that site: date.habitat.assessment copied to date.deployment.\n", sep = "")
  tabs
}


#' Date (no time) from a date / date-time / text / Excel-serial column (internal)
#' @keywords internal
#' @noRd
sitevisit.to.date <- function(v) {
  if (inherits(v, "Date")) return(v)
  if (inherits(v, "POSIXt")) return(as.Date(format(v, "%Y-%m-%d")))
  v <- trimws(as.character(v)); out <- rep(as.Date(NA), length(v))
  ## each format only for values shaped like it (a 4-digit year where %Y is), so 7/1/2026 is never year 7
  fmts <- c("%Y-%m-%d" = "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", "%Y/%m/%d" = "^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}",
            "%m/%d/%Y" = "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}", "%m-%d-%Y" = "^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}",
            "%Y%m%d" = "^[0-9]{8}($|[^0-9])")
  for (fm in names(fmts)) {
    todo <- is.na(out) & !is.na(v) & grepl(fmts[[fm]], v)
    if (any(todo)) out[todo] <- as.Date(regmatches(v[todo], regexpr(sub("\\(\\$\\|\\[\\^0-9\\]\\)$", "", fmts[[fm]]), v[todo])),
                                        format = fm, optional = TRUE)
  }
  todo <- is.na(out) & grepl("^[0-9]{5}(\\.[0-9]+)?$", v)               # Excel serial number
  if (any(todo)) out[todo] <- as.Date(floor(as.numeric(v[todo])), origin = "1899-12-30")
  out
}


#' Habitat tab $date from the habitat assessment and deployment dates (internal)
#'
#' \code{$date} = the earlier of \code{$date.habitat.assessment} and
#' \code{$date.deployment} (time removed), as text \code{"YYYY-MM-DD"};
#' blank when both are blank. Always replaces the existing value.
#' @keywords internal
#' @noRd
sitevisit.habitat.date <- function(d) {
  if (!is.data.frame(d) || nrow(d) == 0) return(d)
  src <- intersect(c("date.habitat.assessment", "date.deployment"), names(d))
  if (!length(src)) return(d)
  dts <- lapply(src, function(h) sitevisit.to.date(d[[h]]))
  dt <- do.call(pmin, c(dts, na.rm = TRUE))
  val <- ifelse(is.na(dt), NA_character_, format(dt, "%Y-%m-%d"))
  if ("date" %in% names(d)) d$date <- val
  else {                                                     # add it after the last source column
    at <- max(match(src, names(d)))
    d <- cbind(d[seq_len(at)], data.frame(date = val, stringsAsFactors = FALSE), d[-seq_len(at)])
  }
  d
}


#' Table name of a CSV file: the file name without .csv (internal)
#' @keywords internal
#' @noRd
sitevisit.csv.name <- function(f) sub("\\.csv$", "", basename(f), ignore.case = TRUE)


#' Read one Survey123 CSV export like a workbook sheet (internal)
#'
#' Text read with special.read.csv() (UTF-8, Latin-1 fallback); blanks as
#' NA; a column whose non-blank values are all dates or date-times becomes
#' POSIXct (UTC clock time, as readxl reads Excel dates); a column of
#' numbers becomes numeric.
#' @keywords internal
#' @noRd
sitevisit.read.csv <- function(f) {
  nm <- basename(f)
  sz <- file.size(f)
  if (is.na(sz) || sz == 0) {
    stop(nm, " is empty (0 bytes) - if it is in OneDrive, it may not have finished downloading. ",
         "Open the folder, wait for the file to sync, and re-run code.", call. = FALSE)
  }
  d <- tryCatch(special.read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character",
                                 na.strings = c("", "NA")),
                error = function(e) stop(nm, " could not be read: ", conditionMessage(e), call. = FALSE))
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  rx.date <- "^[0-9]{1,4}[/-][0-9]{1,2}[/-][0-9]{1,4}([ T][0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]+)?)?( ?[AaPp][Mm])?)?$"
  fmts <- c("%m/%d/%Y %I:%M:%S %p", "%m/%d/%Y %I:%M %p", "%m/%d/%Y %H:%M:%S", "%m/%d/%Y %H:%M", "%m/%d/%Y",
            "%Y-%m-%d %H:%M:%S", "%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d", "%Y/%m/%d %H:%M:%S", "%Y/%m/%d")
  for (j in seq_along(d)) {
    v <- trimws(d[[j]]); v[!is.na(v) & !nzchar(v)] <- NA
    ok <- !is.na(v)
    if (!any(ok)) { d[[j]] <- v; next }
    if (all(grepl(rx.date, v[ok]))) {
      out <- as.POSIXct(rep(NA_real_, length(v)), origin = "1970-01-01", tz = "UTC")
      for (fm in fmts) {
        todo <- ok & is.na(out)
        if (!any(todo)) break
        p <- as.POSIXct(strptime(v[todo], fm, tz = "UTC"))
        good <- !is.na(p)
        out[which(todo)[good]] <- p[good]
      }
      if (!any(ok & is.na(out))) { d[[j]] <- out; next }
    }
    num <- suppressWarnings(as.numeric(v[ok]))
    d[[j]] <- if (all(!is.na(num)) && !any(grepl("^0[0-9]", v[ok]))) suppressWarnings(as.numeric(v)) else v
  }
  d
}


#' date.buffer as months (internal): 0 = "none", N = "N month", -1 = "year"
#' @keywords internal
#' @noRd
sitevisit.date.buffer <- function(date.buffer) {
  b <- tolower(trimws(as.character(date.buffer[1])))
  if (is.na(b)) b <- ""
  if (b == "none") return(0)
  if (b == "year") return(-1)
  if (grepl("^([0-9]+)?\\s*months?$", b)) {
    n <- suppressWarnings(as.integer(sub("^([0-9]*).*$", "\\1", b)))
    if (is.na(n)) n <- 1L
    if (n >= 1) return(n)
  }
  stop('date.buffer must be "none", "1 month" (or "<N> month", e.g. "2 month") or "year" - got "',
       date.buffer[1], '".', call. = FALSE)
}


#' Sun region and sun-region dates of an ARU list (internal)
#'
#' Used by \code{batz.prep_survey123.aru.list()}. \code{al} has
#' \code{$project.name}, \code{$aru.name}, \code{$longitude},
#' \code{$latitude}, \code{$date.start} and \code{$date.end} (Dates);
#' \code{nb} is \code{sitevisit.date.buffer(date.buffer)}. Adds
#' \code{$sunregion}, \code{$sunregion.longitude},
#' \code{$sunregion.latitude}, \code{$sunregion_date.start} and
#' \code{$sunregion_date.end}; all dates are returned as m/d/Y text.
#' @keywords internal
#' @noRd
sitevisit.arulist.region <- function(al, sunregion, nb) {
  mdy <- function(d) ifelse(is.na(d), "", sprintf("%d/%d/%s", as.integer(format(d, "%m")), as.integer(format(d, "%d")), format(d, "%Y")))
  ## sun region
  if (sunregion == "pooled") {
    al$sunregion <- al$project.name
    al$sunregion.longitude <- stats::ave(al$longitude, al$project.name, FUN = function(v) mean(v, na.rm = TRUE))
    al$sunregion.latitude  <- stats::ave(al$latitude,  al$project.name, FUN = function(v) mean(v, na.rm = TRUE))
    al$sunregion.longitude[is.nan(al$sunregion.longitude)] <- NA
    al$sunregion.latitude[is.nan(al$sunregion.latitude)] <- NA
    al$sunregion.longitude <- round(al$sunregion.longitude, 8); al$sunregion.latitude <- round(al$sunregion.latitude, 8)
  } else {
    al$sunregion <- al$aru.name; al$sunregion.longitude <- al$longitude; al$sunregion.latitude <- al$latitude
  }
  ## sun-region dates
  mfirst <- function(d) as.Date(format(d, "%Y-%m-01"))
  madd <- function(d, n) { if (is.na(d) || n == 0) return(d); seq(d, by = paste(n, "months"), length.out = 2)[2] }
  sds <- rep(as.Date(NA), nrow(al)); sde <- rep(as.Date(NA), nrow(al))
  if (nb == 0) { sds <- al$date.start; sde <- al$date.end }
  else for (p in unique(al$project.name)) {
    i <- al$project.name == p
    a <- suppressWarnings(min(al$date.start[i], na.rm = TRUE)); b <- suppressWarnings(max(al$date.end[i], na.rm = TRUE))
    if (!is.finite(a)) a <- as.Date(NA); if (!is.finite(b)) b <- as.Date(NA)
    if (nb == -1) {
      if (!is.na(a)) a <- as.Date(paste0(format(a, "%Y"), "-01-01"))
      if (!is.na(b)) b <- as.Date(paste0(format(b, "%Y"), "-12-31"))
    } else {
      if (!is.na(a)) a <- madd(mfirst(a), -(nb - 1))
      if (!is.na(b)) b <- madd(mfirst(b), nb) - 1                 # last day of the month, + (N - 1) months
    }
    sds[i] <- a; sde[i] <- b
  }
  al$sunregion_date.start <- mdy(sds); al$sunregion_date.end <- mdy(sde)
  al$date.start <- mdy(al$date.start); al$date.end <- mdy(al$date.end)
  al
}


#' "_other" values into their base header (internal)
#'
#' For every header ending in "_other" whose base header (the name without
#' "_other", or one differing only by a plural "s") is in the same tab: an "other" entry in the base value is
#' replaced by the "_other" value; a blank base takes the "_other" value;
#' otherwise the "_other" value is added after "; " (unless already there).
#' The "_other" column is then removed. A NOTE names the headers merged.
#' @keywords internal
#' @noRd
sitevisit.other.merge <- function(d, tab = "") {
  if (is.null(d) || !ncol(d)) return(d)
  ## base header: the name without "_other"; when that isn't a header, one that
  ## differs only by a plural "s" (e.g. action.performed_other -> actions.performed)
  sing <- function(x) gsub("s(?=[._]|$)", "", x, perl = TRUE)
  base.of <- function(o) {
    b <- sub("_other$", "", o)
    if (b %in% names(d)) return(b)
    c2 <- setdiff(names(d)[sing(names(d)) == sing(b)], o)
    if (length(c2)) c2[1] else NA_character_
  }
  oth <- grep("_other$", names(d), value = TRUE)
  bases <- vapply(oth, base.of, character(1))
  oth <- oth[!is.na(bases)]; bases <- bases[!is.na(bases)]
  if (!length(oth)) return(d)
  blank <- function(x) is.na(x) | !nzchar(trimws(x)) | tolower(trimws(x)) %in% c("na", "n/a")
  for (q in seq_along(oth)) {
    o <- oth[q]; b <- bases[[q]]
    bv <- as.character(d[[b]]); ov <- trimws(as.character(d[[o]]))
    for (i in which(!blank(ov))) {
      if (blank(bv[i])) { bv[i] <- ov[i]; next }
      sep <- if (grepl(";", bv[i])) ";" else if (grepl(",", bv[i])) "," else ";"
      tok <- trimws(strsplit(bv[i], "[,;]")[[1]])
      if (any(tolower(tok) == "other")) tok[tolower(tok) == "other"] <- ov[i]
      else if (!tolower(ov[i]) %in% tolower(tok)) tok <- c(tok, ov[i])
      bv[i] <- paste(unique(tok[nzchar(tok)]), collapse = paste0(sep, if (sep == ";") " " else ""))
    }
    d[[b]] <- bv
    d[[o]] <- NULL
  }
  cat("NOTE: ", tab, " - \"_other\" values merged into ", paste(unname(bases), collapse = ", "),
      " (columns ", paste(oth, collapse = ", "), " removed).\n", sep = "")
  d
}


#' Recording schedules from Batz_reference_db (internal)
#'
#' The aru.scheduals table: $survey123.name, $header.name, $header.value,
#' $aru.schedule, $aru.schedule_divisions, $frequencey, $time.on,
#' $time.off, $recording.type, $recording.interval. Empty (with a NOTE) when
#' the installed package has no such table.
#' @keywords internal
#' @noRd
sitevisit.schedules <- function() {
  hd <- c("survey123.name", "header.name", "header.value", "aru.schedule", "aru.schedule_divisions",
          "frequencey", "time.on", "time.off", "recording.type", "recording.interval")
  d <- tryCatch(batz.db("aru.scheduals"), error = function(e) NULL)
  if (is.null(d)) {
    cat("NOTE: Batz has no aru.scheduals table - run batz.util_refdb.sync() and reinstall; $aru.schedule left blank.\n")
    return(as.data.frame(setNames(replicate(length(hd), character(0), simplify = FALSE), hd), stringsAsFactors = FALSE))
  }
  if (!"frequencey" %in% names(d) && "frequency" %in% names(d)) names(d)[names(d) == "frequency"] <- "frequencey"
  for (h in names(d)) { v <- trimws(as.character(d[[h]])); v[is.na(v)] <- ""; d[[h]] <- v }
  for (h in setdiff(hd, names(d))) d[[h]] <- rep("", nrow(d))
  d <- d[, c(hd, setdiff(names(d), hd)), drop = FALSE]
  d[!is.na(d$aru.schedule) & nzchar(trimws(d$aru.schedule)), , drop = FALSE]
}


#' $aru.schedule of each record of a tab, from the aru.scheduals table (internal)
#'
#' A schedule row applies to the tab when its $survey123.name, without the
#' "survey123." / "survey123_" start, is blank, the tab name or the
#' record's $form.version; its $header.name is a header of the tab; and its
#' $header.value matches the record's value (or one entry of a ","/";" list)
#' ignoring case, spaces and dash type. A record's own $aru.schedule naming a
#' schedule is used when nothing else matches. NA when nothing matches.
#' @keywords internal
#' @noRd
sitevisit.schedule.of <- function(d, tab, sch) {
  n <- if (is.null(d)) 0 else nrow(d)
  out <- rep(NA_character_, n)
  if (!n || !nrow(sch)) return(out)
  norm <- function(x) {                                     # case, spaces and dash type ignored
    x <- enc2utf8(as.character(x))
    for (ch in intToUtf8(c(0x2012, 0x2013, 0x2014, 0x2212), multiple = TRUE))   # figure/en/em dash, minus
      x <- gsub(ch, "-", x, fixed = TRUE, useBytes = TRUE)
    gsub("\\s+", "", tolower(x))
  }
  key <- function(x) tolower(gsub("[^A-Za-z0-9]", "", x))
  fv <- if ("form.version" %in% names(d)) norm(d$form.version) else rep("", n)
  m <- unique(sch[, c("survey123.name", "header.name", "header.value", "aru.schedule")])
  scope <- sub("^survey123[._]?", "", norm(m$survey123.name))
  hits <- vector("list", n)
  for (k in seq_len(nrow(m))) {
    j <- match(key(m$header.name[k]), key(names(d)))
    if (is.na(j)) next
    ok.scope <- scope[k] %in% c("", norm(tab)) | fv == scope[k]
    if (!any(ok.scope)) next
    v <- norm(d[[j]])
    hit <- ok.scope & !is.na(v) & (v == norm(m$header.value[k]) |
             vapply(strsplit(ifelse(is.na(v), "", v), "[,;]"), function(t) norm(m$header.value[k]) %in% trimws(t), logical(1)))
    for (i in which(hit)) hits[[i]] <- c(hits[[i]], m$aru.schedule[k])
  }
  if ("aru.schedule" %in% names(d)) {                       # a record's own schedule name
    own <- trimws(as.character(d$aru.schedule))
    known <- unique(sch$aru.schedule)
    for (i in which(vapply(hits, length, 1L) == 0 & norm(own) %in% norm(known)))
      hits[[i]] <- known[match(norm(own[i]), norm(known))]
  }
  for (i in seq_len(n)) if (length(hits[[i]])) out[i] <- paste(unique(hits[[i]]), collapse = ";")
  many <- grepl(";", out)
  if (any(many)) cat("NOTE: ", tab, " - ", sum(many), " record(s) match more than one aru.schedule: ",
                     paste(unique(out[many]), collapse = " | "), "\n", sep = "")
  out
}


#' Deployment history: one row per deployment (habitat) and site visit (service) (internal)
#'
#' Headers as the "deployment history" tab: form.version ... editor (34).
#' Habitat records give a "deployment" row (date = $date.deployment,
#' actions.performed "Deployment; Habitat Assessment"); service records give
#' one row each (blank $actions.performed takes $visit.reason). $aru.schedule
#' is the schedule in effect at the site; a service visit whose own schedule
#' differs gives it in $aru.schedule_new. Ordered by project, site and date.
#' @keywords internal
#' @noRd
sitevisit.deployment.history <- function(tabs, sch) {
  cols <- c("form.version", "objectid", "globalid", "globalid_consolidate", "date", "time", "project.name",
            "aru.name", "site", "longitude", "latitude", "state", "visit.reason", "personnel.bri", "notes",
            "aru.serial", "microphone.serial", "aru.schedule", "power.serial", "hobo.serial", "actions.performed",
            "equipment.replace", "aru.serial_new", "microphone.serial_new", "aru.schedule_new", "aru.moved",
            "hobo.serial_new", "microphone.calibration_value", "power.serial_new", "personnel.other",
            "creationdate", "creator", "editdate", "editor")
  txt <- function(v) { v <- if (inherits(v, "POSIXt")) format(v, "%Y-%m-%d %H:%M:%S") else as.character(v); v[is.na(v)] <- ""; trimws(v) }
  to.time <- function(v) {                                  # POSIXct, whatever arrives
    if (inherits(v, "POSIXct")) return(v)
    v <- txt(v); out <- as.POSIXct(rep(NA_real_, length(v)), origin = "1970-01-01", tz = "UTC")
    for (fm in c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d", "%m/%d/%Y %I:%M:%S %p", "%m/%d/%Y %H:%M:%S",
                 "%m/%d/%Y %H:%M", "%m/%d/%Y")) {
      todo <- is.na(out) & nzchar(v)
      if (any(todo)) out[todo] <- as.POSIXct(strptime(v[todo], fm, tz = "UTC"))
    }
    ser <- is.na(out) & grepl("^[0-9]{5}(\\.[0-9]+)?$", v)  # Excel serial number
    if (any(ser)) out[ser] <- as.POSIXct((as.numeric(v[ser]) - 25569) * 86400, origin = "1970-01-01", tz = "UTC")
    out
  }
  get <- function(d, h) if (h %in% names(d)) d[[h]] else rep(NA, nrow(d))
  build <- function(d, tab, kind) {
    if (is.null(d) || !nrow(d)) return(NULL)
    r <- as.data.frame(setNames(lapply(cols, function(h) txt(get(d, h))), cols), stringsAsFactors = FALSE)
    r$site <- ifelse(nzchar(r$site), r$site, txt(get(d, "aru.name")))
    r$aru.schedule <- txt(sitevisit.schedule.of(d, tab, sch))
    r$aru.schedule_new <- ""
    if (kind == "deployment") {
      dd <- to.time(get(d, "date.deployment"))
      alt <- to.time(get(d, "date.habitat.assessment")); dd[is.na(dd)] <- alt[is.na(dd)]
      r$visit.reason <- "deployment"
      r$actions.performed <- "Deployment; Habitat Assessment"
      r$time <- ifelse(is.na(dd), "", format(dd, "%H:%M"))
    } else {
      dd <- to.time(get(d, "date"))
      r$actions.performed <- ifelse(nzchar(r$actions.performed), r$actions.performed, r$visit.reason)
      r$time <- ifelse(nzchar(r$time), r$time, ifelse(is.na(dd), "", format(dd, "%H:%M")))
    }
    r$.dt <- dd; r$.kind <- kind
    r
  }
  dh <- rbind(build(tabs$habitat, "habitat", "deployment"), build(tabs$service, "service", "visit"))
  if (is.null(dh) || !nrow(dh)) {
    e <- as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)
    e$date <- as.POSIXct(character(0), tz = "UTC")
    return(e)
  }
  pk <- function(x) gsub("\\s+", "", tolower(x))
  dh <- dh[order(pk(dh$project.name), pk(dh$site), dh$.dt, dh$.kind != "deployment"), , drop = FALSE]
  ## schedule in effect at each site, in date order
  site.k <- paste(pk(dh$project.name), pk(dh$site))
  for (s in unique(site.k)) {
    i <- which(site.k == s); cur <- ""
    for (k in i) {
      own <- dh$aru.schedule[k]
      if (dh$.kind[k] == "deployment") { if (nzchar(own)) cur <- own; dh$aru.schedule[k] <- cur; next }
      if (nzchar(own) && nzchar(cur) && own != cur) dh$aru.schedule_new[k] <- own
      dh$aru.schedule[k] <- if (nzchar(cur)) cur else own
      if (nzchar(own)) cur <- own
    }
  }
  dh$date <- dh$.dt
  dh <- dh[, cols, drop = FALSE]
  rownames(dh) <- NULL
  miss <- !nzchar(dh$aru.schedule)
  if (any(miss)) cat("NOTE: deployment history - no aru.schedule found for ", sum(miss), " row(s): ",
                     paste(unique(paste(dh$project.name[miss], "/", dh$site[miss])), collapse = "; "),
                     " (add the form value to the aru.scheduals tab of Batz_reference_db).\n", sep = "")
  dh
}
