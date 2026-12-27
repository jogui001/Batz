## batz.util_renamed.functions.dev.R
## The old batz.datawrangler_ names: WARNING, then the same result as the batz.prep_ function (2026-12-26, per Josh).
## KEEP THIS FILE OUTSIDE THE PACKAGE'S R/ FOLDER. Needs Batz installed.
library(Batz)
ok <- function(x, what) { if (!isTRUE(x)) stop("FAILED: ", what); cat("ok -", what, "\n") }
q <- function(expr) { out <- utils::capture.output(r <- expr); list(r = r, out = out) }
old <- grep("^batz\\.datawrangler_", getNamespaceExports("Batz"), value = TRUE)
new <- sub("rename_arulist$", "rename.arulist", sub("datawrangler_", "prep_", old))
ok(length(old) == 7 && all(new %in% getNamespaceExports("Batz")), "7 old names, each with its batz.prep_ function")
key <- data.frame(a = c("x", "y"), b = c("X1", "Y1"))
args.rename <- names(formals(batz.prep_rename)); print(args.rename)
d <- data.frame(aru.name = c("A1", "B1"), date = c("7/21/2026", "7/22/2026")); al <- data.frame(aru.name = c("A1", "B1"), aru.label = c("L1", "L2"))
n <- q(batz.prep_rename.arulist(al, data = d)); o <- q(batz.datawrangler_rename_arulist(al, data = d))
ok(identical(n$r, o$r) && identical(o$out[1], "WARNING: batz.datawrangler_rename_arulist() was renamed batz.prep_rename.arulist() - please use the new name.") &&
     identical(o$out[-1], n$out), "rename_arulist: WARNING, then the same output and result")
n <- q(batz.prep_call.datetime("7/21/2026", "21:05:00")); o <- q(batz.datawrangler_call.datetime("7/21/2026", "21:05:00")); ok(identical(n$r, o$r), "call.datetime: same result")
## load.files puts its objects where it was called from - through the old name too, also inside a function
dr <- file.path(tempdir(), "ld"); dir.create(dr, showWarnings = FALSE); utils::write.csv(d, file.path(dr, "zz.csv"), row.names = FALSE)
f <- function() { utils::capture.output(batz.datawrangler_load.files(dir.load = dr, log.file = FALSE)); ls() }
g <- function() { utils::capture.output(batz.prep_load.files(dir.load = dr, log.file = FALSE)); ls() }
ok(identical(f(), g()) && "zz" %in% f() && !exists("zz", envir = globalenv(), inherits = FALSE), "load.files: objects appear where the old name was called")
e <- tryCatch(q(batz.datawrangler_rename_arulist(al, data = d, not.an.input = 1)), error = conditionMessage); ok(grepl("unused argument", e[1]), "a wrong input still stops")
## the appendix functions, renamed 2026-12-27
for (k in c("aru", "capture")) {
  o <- paste0("batz.generate_", k, ".appendix"); n <- paste0("batz.generate_appendix.", k)
  ok(all(c(o, n) %in% getNamespaceExports("Batz")) && length(help(n, package = "Batz")) == 1 && length(help(o, package = "Batz")) == 0, paste(n, "exported and in the help files; old name exported only"))
  x <- utils::capture.output(e <- tryCatch(eval(call(o, tempfile("none"))), error = conditionMessage)); y <- utils::capture.output(e2 <- tryCatch(eval(call(n, tempfile("none"))), error = conditionMessage))
  ok(grepl(paste0("^WARNING: ", o, "\\(\\) was renamed ", n), x[1]) && gsub("none[0-9a-f]+", "", paste(e)) == gsub("none[0-9a-f]+", "", paste(e2)), paste(o, "gives a WARNING and runs the new function"))
  ## settings files made before the rename: the old tab name is still read
  tab <- paste0("pltop.generate_appendix.", k); old <- stats::setNames(list(data.frame(parameter = "p", default.value = "7")), paste0("pltop.generate_", k, ".appendix"))
  f <- tempfile(fileext = ".xlsx"); openxlsx::write.xlsx(c(old, list(other = data.frame(a = 1))), f)
  utils::capture.output({ a <- Batz:::plotutil_read_plotopts(old, n); b <- Batz:::plotutil_read_plotopts(f, n) })
  ok(a$default.value == "7" && b$default.value == "7", paste("old settings tab read for", tab))
  dp <- file.path(tempdir(), paste0("po", k)); x <- utils::capture.output(r <- batz.generate_plotopts(functions = paste0("generate_", k, ".appendix"), project.name = "", dir.save = dp, file.format = "csv"))
  ok(identical(as.character(r), paste0(tab, ".csv")) && any(grepl("^WARNING", x)), paste("batz.generate_plotopts takes the old name and writes", tab))
}
cat("renamed functions: all passed\n")
