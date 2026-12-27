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
cat("renamed functions: all passed\n")
