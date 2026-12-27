## batz.util_argument.order.dev.R
## Checks the argument order and argument help of every exported Batz function.
## Run from the Batz repo root (the folder with DESCRIPTION, R/ and man/).
##
## Argument order rule (2026-12-14, per Josh's input list):
##   group 1  data inputs - data frames and objects the function works on:
##            data, aru.list, suntimes, fig.list, aes.plotopts, weather (in this order),
##            then the other data inputs (required before optional, each alphabetical)
##   group 2  project name and folders: project.name, dir.load, dir.sub, load.pattern, save.auto, dir.save
##            (kept in this listed order)
##   group 3  everything else (required before optional, each alphabetical), then ..., then beep.finished (last)
## Help rule: every argument's text in man/*.Rd starts with "(required)" or "(optional, default = ...)".

G1N <- c("data", "aru.list", "suntimes", "fig.list", "aes.plotopts", "weather")   # numbered, in this order
G1 <- c("data", "date", "time", "weather", "aru.list", "fig.list", "aes.plotopts", "suntimes", "sm.logs", "mic",
        "recode.table", "aru.combo", "aru.recode", "community.recode", "headers.table", "equipment.inventory",
        "site.metadata", "aru.scheduals_new", "family.ref", "sunregion.list", "mobile.nights", "refdb")
G2 <- c("project.name", "dir.load", "dir.sub", "load.pattern", "save.auto", "dir.save")
G5 <- c("beep.finished")

expected.order <- function(fm) {
  an <- names(fm)
  req <- vapply(an, function(a) identical(fm[[a]], quote(expr = )), TRUE)
  grp <- ifelse(an %in% G1, 1, ifelse(an %in% G2, 2, ifelse(an %in% G5, 5, ifelse(an == "...", 4.5, 4))))
  out <- character(0)
  for (g in c(1, 2, 4, 4.5, 5)) {
    m <- an[grp == g]
    if (g == 1) {
      num <- G1N[G1N %in% m]; m <- setdiff(m, G1N)
      r <- m[req[m]]; o <- m[!req[m]]
      m <- c(num, r[order(tolower(r), method = "radix")], o[order(tolower(o), method = "radix")])
    } else if (g == 2) m <- G2[G2 %in% m] else if (g == 5) m <- G5[G5 %in% m] else {
      r <- m[req[m]]; o <- m[!req[m]]
      m <- c(r[order(tolower(r), method = "radix")], o[order(tolower(o), method = "radix")])
    }
    out <- c(out, m)
  }
  out
}

ns <- readLines("NAMESPACE")
exported <- sub("export\\((.*)\\)", "\\1", grep("^export\\(", ns, value = TRUE))
exported <- exported[!grepl("^batz\\.datawrangler_|^batz\\.generate_(aru|capture)\\.appendix$|^batz\\.merge_sitevisit\\.acoustics$|^batz\\.generate\\.aru\\.list_log\\.vettsheets$", exported)]   # old names of batz.prep_*: they only pass their inputs on
env <- new.env()
for (f in list.files("R", "\\.R$", full.names = TRUE)) sys.source(f, envir = env, keep.source = FALSE)

results <- data.frame(fn = exported, order.ok = NA, help.ok = NA, note = "", stringsAsFactors = FALSE)
for (i in seq_along(exported)) {
  fn <- exported[i]
  fm <- formals(get(fn, envir = env))
  exp <- expected.order(fm)
  results$order.ok[i] <- identical(names(fm), exp)
  if (!results$order.ok[i]) results$note[i] <- paste("expected:", paste(exp, collapse = ", "))
  rd <- file.path("man", paste0(fn, ".Rd"))
  if (!file.exists(rd)) { results$help.ok[i] <- FALSE; results$note[i] <- paste(results$note[i], "no Rd"); next }
  txt <- paste(readLines(rd, warn = FALSE), collapse = "\n")
  items <- regmatches(txt, gregexpr("\\\\item\\{[^}]*\\}\\{\\((required|optional)", txt))[[1]]
  tagged <- trimws(unlist(strsplit(sub("\\\\item\\{([^}]*)\\}.*", "\\1", items), ",")))
  miss <- setdiff(setdiff(names(fm), "..."), tagged)
  results$help.ok[i] <- !length(miss)
  if (length(miss)) results$note[i] <- paste(results$note[i], "untagged/undocumented:", paste(miss, collapse = ", "))
}

## TEST 1: every exported function follows the order rule
stopifnot(all(results$order.ok))
## TEST 2: every argument (except ...) is documented and starts with (required)/(optional ...)
stopifnot(all(results$help.ok))
## TEST 3: required arguments are tagged (required); optional ones (optional, default = ...)
txt <- paste(readLines("man/batz.plot.barline_meancalls.weather.Rd"), collapse = "\n")
stopifnot(grepl("\\\\item\\{aru.list\\}\\{\\(required\\)", txt),
          grepl("\\\\item\\{fig.list\\}\\{\\(optional, default = \\\\code\\{fig.list\\} if that object is in your R session, else \\\\code\\{NULL\\}\\)", txt))
## TEST 3b: the numbered group 1 inputs come first, in order (data, aru.list, suntimes, fig.list, aes.plotopts, weather)
stopifnot(identical(names(formals(get("batz.plot.bar_activity.site", envir = env)))[1:5], c("data", "aru.list", "suntimes", "fig.list", "aes.plotopts")),
          identical(names(formals(get("batz.plot.barline_meancalls.weather", envir = env)))[1:5], c("data", "aru.list", "fig.list", "aes.plotopts", "weather")),
          !any(vapply(exported, function(f) "arulist" %in% names(formals(get(f, envir = env))), TRUE)))
## TEST 4: named calls still reach the same arguments (order changes never affect named calls)
f <- get("batz.prep_rename.arulist", envir = env)
mc <- match.call(f, quote(batz.prep_rename.arulist(data = d, aru.list = a)))
stopifnot(identical(as.character(mc$data), "d"), identical(as.character(mc$aru.list), "a"))

## TEST 5: session defaults - project.name, api.key (api.weather), suntimes, fig.list, aes.plotopts (pltop)
##   given in the call > object of that name in the R session > the function's own default
f <- function(project.name = env$batz.util_session.default("project.name", "new.project"),
              fig.list = env$batz.util_session.default("fig.list")) list(project.name, fig.list)
if (exists("project.name", envir = globalenv())) rm(project.name, envir = globalenv())
if (exists("fig.list", envir = globalenv())) rm(fig.list, envir = globalenv())
stopifnot(identical(f(fig.list = 1)[[1]], "new.project"))                       # no session object: own default
e <- try(f(), silent = TRUE)
stopifnot(inherits(e, "try-error"), grepl("'fig.list' is required", e))        # required and not in the session
assign("project.name", "acme", envir = globalenv()); assign("fig.list", "fl.session", envir = globalenv())
stopifnot(identical(f(), list("acme", "fl.session")))                          # session objects used
stopifnot(identical(f(project.name = "given")[[1]], "given"))                   # the call wins
rm(project.name, fig.list, envir = globalenv())
fm <- formals(get("batz.generate_weatherstation.list", envir = env))
stopifnot(identical(deparse(fm$api.key), 'batz.util_session.default("api.weather", Sys.getenv("WU_API_KEY"))'))

print(results[, c("fn", "order.ok", "help.ok")], row.names = FALSE)
cat("batz.util_argument.order.dev.R: all tests passed\n")
