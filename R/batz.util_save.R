#' How a Batz function hands over its output files: save.auto (internal)
#'
#' Every Batz function with a \code{dir.save} argument also has
#' \code{save.auto}:
#' \describe{
#'   \item{\code{TRUE} (default)}{The files are saved in \code{dir.save} as
#'     usual.}
#'   \item{\code{FALSE}}{No files are saved (and \code{dir.save} is not
#'     created). The plot functions print (draw) each plot instead.}
#'   \item{\code{"BOTH"}}{The files are saved as usual and each output
#'     (plot or table) is also printed.}
#'   \item{\code{"print"}}{No files are saved; each output (plot, table,
#'     document) is printed instead, under its file name.}
#'   \item{\code{"generate <number>"}}{No files are saved; up to
#'     \code{<number>} outputs (e.g. \code{"generate 5"}) are created as
#'     objects in the R global environment, each named after the file it
#'     would have been saved as, without the extension and the
#'     \code{YYYYMMDDHHMMSS} time stamp and made a valid R name (spaces and
#'     other symbols become "."), e.g. \code{acme_vegetation.dbh}. A name
#'     used twice in one call gets \code{.2}, \code{.3}, ... \code{"generate"}
#'     alone creates every output. Objects: a plot is the ggplot (or
#'     patchwork) object, a table is the data frame, a workbook is a list of
#'     its tabs' data frames, a Word file is the officer document.}
#' }
#' \code{util_saver()} checks \code{save.auto} and returns a list:
#' \code{$mode} (\code{"save"}, \code{"none"}, \code{"print"} or
#' \code{"generate"}), \code{$save} (\code{TRUE} only when files are saved)
#' and \code{$out(obj, file, write)}, which saves (calls \code{write(file)},
#' then prints \code{Saved: <file>}), skips, prints or creates the object,
#' and returns \code{file} when it was saved, otherwise \code{NA};
#' \code{$xlsx(tabs, file, extra, before, main)}, which does the same for
#' an Excel workbook of the named list \code{tabs} laid out the Batz way
#' (\code{$std()}); \code{$std(tabs, extra, main)}, the tabs of a saved
#' workbook: the main table renamed \code{data} (tab \code{main}: a number
#' or name, default 1; \code{NA} keeps every name), the other tables, then
#' \code{function.inputs} (\code{util_function_setting()}), \code{log}
#' (\code{util_log_table()}: everything printed so far, plus a \code{log}
#' table given in \code{tabs}) and, for a function with an \code{aru.list}
#' input that was given, or an \code{aru.list} table given in \code{tabs},
#' \code{aru.list} (a copy of it); and
#' \code{$setting(extra)}, the function.inputs data frame itself.
#' @param save.auto The \code{save.auto} argument.
#' @param fn Name of the calling function (for messages).
#' @param envir Environment the generated objects are created in, default
#'   the global environment.
#' @param plot Logical, default \code{FALSE}. \code{TRUE} (the plot
#'   functions): with \code{save.auto = FALSE} each plot is printed (drawn)
#'   instead of saved; tables are not printed.
#' @keywords internal
#' @noRd
util_saver <- function(save.auto, fn, envir = globalenv(), plot = FALSE) {
  m <- util_save_mode(save.auto, fn)
  caller <- util_setting_caller(parent.frame())            # the Batz function's call, for the function.setting tab
  st <- new.env(parent = emptyenv())
  st$made <- character(0); st$skipped <- 0L; st$noted <- FALSE
  out <- function(obj, file, write = NULL) {
    file <- as.character(file)[1]
    if (m$mode %in% c("save", "both")) {
      if (is.function(write)) write(file)
      cat("Saved:", file, "\n")
      if (m$mode == "both") util_save_print(obj)               # BOTH: saved and printed
      return(invisible(file))
    }
    if (m$mode == "none") {
      if (!st$noted) { cat(sprintf("NOTE: %s - save.auto = FALSE: no files saved%s.\n", fn,
                                   if (isTRUE(plot)) " - the plots are printed instead" else "")); st$noted <- TRUE }
      if (isTRUE(plot) && inherits(obj, c("ggplot", "patchwork", "gtable", "grob"))) util_save_print(obj)   # plot functions: shown
      return(invisible(NA_character_))
    }
    if (m$mode == "print") {
      cat(sprintf("---- %s ----\n", basename(file)))
      util_save_print(obj)
      return(invisible(NA_character_))
    }
    ## generate
    if (length(st$made) >= m$n) {
      st$skipped <- st$skipped + 1L
      if (st$skipped == 1L) cat(sprintf("NOTE: %s - save.auto = \"generate %d\": %d object(s) made - further outputs not created (%s ...).\n",
                                        fn, m$n, length(st$made), basename(file)))
      return(invisible(NA_character_))
    }
    nm <- util_save_objname(file)
    base <- nm; k <- 1L
    while (nm %in% st$made) { k <- k + 1L; nm <- paste0(base, ".", k) }
    assign(nm, obj, envir = envir)
    st$made <- c(st$made, nm)
    cat(sprintf("Created object: %s (instead of %s)\n", nm, basename(file)))
    invisible(NA_character_)
  }
  setting <- function(extra = NULL) util_function_setting(fn, caller, extra)
  std <- function(tabs, extra = NULL, main = 1, inputs = NULL) {
    if (is.data.frame(tabs)) tabs <- list(data = tabs)
    own.log <- tabs[["log"]]
    al.tab <- tabs[["aru.list"]]                                  # an aru.list the function read itself (e.g. from files)
    tabs <- tabs[!names(tabs) %in% c("log", "function.setting", "function.inputs", "aru.list")]
    if (length(tabs) && !(length(main) == 1 && is.na(main))) {
      k <- if (is.numeric(main)) main else match(main, names(tabs))
      if (!is.na(k) && k <= length(tabs)) { names(tabs)[k] <- "data"; tabs <- c(tabs[k], tabs[-k]) }
    }
    al <- if (is.data.frame(al.tab)) al.tab else util_saver_arulist(caller, fn)
    c(tabs, list(function.inputs = if (is.data.frame(inputs)) inputs else setting(extra), log = util_log_table(own.log)), if (!is.null(al)) list(aru.list = al))
  }
  xlsx <- function(tabs, file, extra = NULL, before = NULL, main = 1, inputs = NULL) {
    if (is.data.frame(tabs)) stop("util_saver()$xlsx: tabs must be a named list of data frames", call. = FALSE)
    tabs <- std(tabs, extra, main, inputs)
    out(tabs, file, function(.f) util_save_xlsx(tabs, .f, before = before))
  }
  list(mode = m$mode, save = m$mode %in% c("save", "both"), n = m$n, out = out, made = function() st$made,
       setting = setting, xlsx = xlsx, std = std)
}


#' The calling Batz function's call and environment (internal)
#'
#' \code{env} is the environment of the Batz function (the
#' \code{parent.frame()} of \code{util_saver()}). Returns
#' \code{list(env, call, fun)}; \code{call} is the call as matched to the
#' function's arguments, \code{NULL} when it cannot be found.
#' @keywords internal
#' @noRd
util_setting_caller <- function(env) {
  fr <- sys.frames()
  i <- which(vapply(fr, identical, logical(1), env))
  if (!length(i)) return(list(env = env, call = NULL, fun = NULL))
  i <- i[length(i)]
  fun <- sys.function(i)
  call <- tryCatch(match.call(fun, sys.call(i), expand.dots = FALSE), error = function(e) sys.call(i))
  list(env = env, call = call, fun = fun)
}


#' The function.inputs tab (internal)
#'
#' One row per argument of the Batz function, after the rows
#' \code{function}, \code{date.run} and \code{Batz.version}:
#' \describe{
#'   \item{\code{$input}}{The argument name.}
#'   \item{\code{$value.entered}}{What was typed in the call (the object
#'     name for an object, e.g. \code{vetted.merged}); blank when the
#'     argument was not given (its default was used).}
#'   \item{\code{$value.used}}{The value the function used: the value of the
#'     argument when the output was saved (after the function filled in
#'     defaults), a data frame as \code{"data frame, <n> row(s) x <m>
#'     column(s)"}, a vector with its values separated by \code{"; "}.}
#' }
#' \code{extra}: a data frame with the same three columns (rows added at
#' the end), or a named character vector (names = setting, values =
#' value.used). An argument whose name contains key, password, token or
#' secret (e.g. \code{api.key}) is written as \code{"(not written)"}.
#' @keywords internal
#' @noRd
util_function_setting <- function(fn, caller, extra = NULL) {
  show <- function(v) {
    if (is.null(v)) return("NULL")
    if (is.data.frame(v)) return(sprintf("data frame, %d row(s) x %d column(s)", nrow(v), ncol(v)))
    if (is.function(v)) return("function")
    if (is.environment(v)) return("environment")
    if (is.list(v)) return(if (!is.null(names(v)) && all(nzchar(names(v))))
      paste(sprintf("%s = %s", names(v), vapply(v, function(x) if (is.data.frame(x) || is.list(x)) show(x) else
        paste(format(x), collapse = ", "), character(1))), collapse = "; ") else sprintf("list of %d", length(v)))
    if (inherits(v, c("Date", "POSIXt"))) v <- format(v)
    x <- paste(as.character(v), collapse = "; ")
    if (nchar(x) > 1000) x <- paste0(substr(x, 1, 1000), " ...")
    x
  }
  dep <- function(e) { x <- paste(trimws(deparse(e, width.cutoff = 200L)), collapse = " ")
                       if (nchar(x) > 1000) paste0(substr(x, 1, 1000), " ...") else x }
  args <- if (is.function(caller$fun)) names(formals(caller$fun)) else character(0)
  args <- setdiff(args, "...")
  given <- if (is.null(caller$call)) list() else as.list(caller$call)[-1]
  entered <- vapply(args, function(a) if (a %in% names(given)) dep(given[[a]]) else "", character(1))
  secret <- grepl("key|password|token|secret", args, ignore.case = TRUE)   # e.g. api.key: never written
  used <- vapply(args, function(a) {
    v <- tryCatch(get(a, envir = caller$env, inherits = FALSE), error = function(e) NULL)
    if (!exists(a, envir = caller$env, inherits = FALSE)) return("")
    tryCatch(show(v), error = function(e) "")
  }, character(1))
  entered[secret & nzchar(entered)] <- "(not written)"
  used[secret & nzchar(used)] <- "(not written)"
  dots <- given[["..."]]
  out <- data.frame(
    input = c("function", "date.run", "Batz.version", args),
    value.entered = c(fn, "", "", unname(entered)),
    value.used = c(fn, format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                   as.character(tryCatch(utils::packageVersion("Batz"), error = function(e) "")), unname(used)),
    stringsAsFactors = FALSE)
  if (length(dots)) {
    nm <- names(dots); if (is.null(nm)) nm <- rep("", length(dots))
    nm[!nzchar(nm)] <- "..."
    out <- rbind(out, data.frame(input = nm, value.entered = vapply(dots, dep, character(1)), value.used = "",
                                 stringsAsFactors = FALSE))
  }
  if (!is.null(extra)) {
    if (!is.data.frame(extra)) extra <- data.frame(input = names(extra), value.entered = "", value.used = unname(as.character(extra)),
                                                   stringsAsFactors = FALSE)
    names(extra)[names(extra) == "setting"] <- "input"
    for (h in setdiff(names(out), names(extra))) extra[[h]] <- ""
    out <- rbind(out, extra[names(out)])
  }
  rownames(out) <- NULL
  out
}


#' Add the standard tabs to an openxlsx workbook (internal)
#'
#' For functions that build their own styled workbook: adds the
#' \code{function.inputs}, \code{log} and (when there is one)
#' \code{aru.list} tabs of \code{tabs} (\code{util_saver()$std()}), in
#' that order, as plain tabs (bold header, first row frozen).
#' @keywords internal
#' @noRd
util_save_setting_tab <- function(wb, tabs) {
  if (is.data.frame(tabs)) tabs <- list(function.inputs = tabs)
  hs <- openxlsx::createStyle(textDecoration = "bold")
  for (tb in intersect(c("function.inputs", "log", "aru.list"), names(tabs))) {
    x <- tabs[[tb]]
    openxlsx::addWorksheet(wb, tb)
    openxlsx::writeData(wb, tb, x, headerStyle = hs)
    openxlsx::freezePane(wb, tb, firstRow = TRUE)
    if (ncol(x)) openxlsx::setColWidths(wb, tb, seq_along(x), widths = if (tb == "function.inputs") c(28, 40, 60)[seq_along(x)] else
      pmin(80, pmax(8, nchar(names(x)) + 2, vapply(x, function(v) if (!length(v)) 0 else max(nchar(as.character(utils::head(v, 2000))), 0, na.rm = TRUE), numeric(1)) + 1)))
  }
  invisible(wb)
}


#' The aru.list given to the calling Batz function, for its aru.list tab (internal)
#'
#' \code{NULL} when the function has no \code{aru.list} input or it was not
#' given; a data frame as it is; a list: its comparable table; a .csv /
#' .xlsx path: the file read as text.
#' @keywords internal
#' @noRd
util_saver_arulist <- function(caller, fn) {
  if (!is.function(caller$fun) || !"aru.list" %in% names(formals(caller$fun))) return(NULL)
  v <- tryCatch(get("aru.list", envir = caller$env, inherits = FALSE), error = function(e) NULL)
  if (is.null(v)) return(NULL)
  if (util_is.layered(v)) utils::capture.output(v <- tryCatch(util_df.layer(v, "aru.list", fn), error = function(e) NULL))
  if (is.character(v) && length(v) == 1 && file.exists(v))
    v <- tryCatch(special.read.csv(v, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character"), error = function(e) NULL)
  if (!is.data.frame(v)) return(NULL)
  v
}


#' Write a named list of data frames as an Excel workbook (internal)
#'
#' One tab per data frame (tab names cut to 31 characters), headers bold,
#' first row frozen, column widths fitted. Date and date-time columns are
#' written as text (\code{YYYY-MM-DD}, \code{YYYY-MM-DD HH:MM:SS}), so the
#' file reads back like the CSV it replaces. \code{before(wb)}, if given,
#' is called after the tabs are written (extra styling).
#' @keywords internal
#' @noRd
util_save_xlsx <- function(tabs, file, before = NULL) {
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold")
  for (tb in names(tabs)) {
    x <- tabs[[tb]]
    if (!is.data.frame(x)) x <- as.data.frame(x, stringsAsFactors = FALSE)
    for (h in names(x)) {
      if (inherits(x[[h]], "POSIXt")) x[[h]] <- format(x[[h]], "%Y-%m-%d %H:%M:%S")
      else if (inherits(x[[h]], "Date")) x[[h]] <- format(x[[h]])
      else if (is.factor(x[[h]])) x[[h]] <- as.character(x[[h]])
    }
    sh <- substr(tb, 1, 31)
    openxlsx::addWorksheet(wb, sh)
    openxlsx::writeData(wb, sh, x, headerStyle = hs)
    openxlsx::freezePane(wb, sh, firstRow = TRUE)
    if (ncol(x)) openxlsx::setColWidths(wb, sh, cols = seq_along(x),
                                        widths = pmin(60, pmax(8, nchar(names(x)) + 2,
                                          vapply(x, function(v) if (!length(v)) 0 else max(nchar(as.character(utils::head(v, 2000))), 0, na.rm = TRUE), numeric(1)) + 1)))
  }
  if (is.function(before)) before(wb)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}


#' Read save.auto (internal)
#'
#' TRUE / "TRUE" = "save", FALSE / "FALSE" = "none", "print",
#' "generate <number>" (or "generate" = every output). Anything else stops
#' with an error naming the accepted values.
#' @keywords internal
#' @noRd
util_save_mode <- function(save.auto, fn) {
  bad <- function() stop(fn, ': save.auto must be TRUE, FALSE, "BOTH", "print" or "generate <number>" (e.g. "generate 5") - not: ',
                         paste(format(save.auto), collapse = " "), call. = FALSE)
  if (is.null(save.auto) || length(save.auto) != 1 || is.na(save.auto)) bad()
  if (is.logical(save.auto)) return(list(mode = if (save.auto) "save" else "none", n = Inf))
  v <- tolower(trimws(as.character(save.auto)))
  if (v %in% c("true", "t")) return(list(mode = "save", n = Inf))
  if (v %in% c("false", "f")) return(list(mode = "none", n = Inf))
  if (v == "print") return(list(mode = "print", n = Inf))
  if (v == "both") return(list(mode = "both", n = Inf))
  m <- regmatches(v, regexec("^generate\\s*([0-9]+)?$", v))[[1]]
  if (length(m)) {
    n <- if (nzchar(m[2])) as.numeric(m[2]) else Inf
    if (n < 1) bad()
    return(list(mode = "generate", n = n))
  }
  bad()
}


#' Object name from a would-be file name (internal)
#'
#' Folder, extension and the YYYYMMDDHHMMSS time stamp removed, then made a
#' valid R name: "acme_Test AYERS_20260626to20260629_20261117104914.png" ->
#' "acme_Test.AYERS_20260626to20260629".
#' @keywords internal
#' @noRd
util_save_objname <- function(file) {
  x <- basename(as.character(file))
  x <- sub("\\.(png|csv|xlsx|xls|docx|pdf|txt|jpg|jpeg|tif|tiff|svg)$", "", x, ignore.case = TRUE)
  x <- gsub("_?[0-9]{14}", "", x)
  x <- gsub("_+$", "", x)
  if (!nzchar(x)) x <- "batz.output"
  make.names(x)
}


#' Print one output for save.auto = "print" (internal)
#' @keywords internal
#' @noRd
util_save_print <- function(obj) {
  if (inherits(obj, c("ggplot", "patchwork"))) {
    ## a font the open graphics device cannot use (e.g. Arial on a pdf device): drawn with the device's own font
    tryCatch(print(obj), error = function(e) {
      if (!grepl("font", conditionMessage(e), ignore.case = TRUE)) stop(e)
      cat("NOTE: this graphics device cannot use the plot's font - drawn with its default font.\n")
      fix <- ggplot2::theme(text = ggplot2::element_text(family = ""))
      print(if (inherits(obj, "patchwork")) obj & fix else obj + fix)
    })
  } else if (inherits(obj, c("gtable", "grob"))) {
    grid::grid.newpage(); grid::grid.draw(obj)
  } else if (is.data.frame(obj)) {
    print(obj, row.names = FALSE)
  } else if (is.list(obj) && !inherits(obj, "rdocx") && length(obj) && all(vapply(obj, is.data.frame, logical(1)))) {
    for (nm in names(obj)) { cat(sprintf("[%s]\n", nm)); print(obj[[nm]], row.names = FALSE) }
  } else {
    print(obj)
  }
  invisible(obj)
}
