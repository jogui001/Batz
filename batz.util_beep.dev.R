# =============================================================================
# batz.util_beep.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for beep.finished (Batz package): every exported function
# ends its inputs with beep.finished = FALSE, beep.success = 4,
# beep.failure = 9, beep.mixed = 6. With beep.finished = TRUE a beepr sound is
# played when the function finishes:
#   beep.success - no problems
#   beep.failure - stopped with an error (plot functions: no plot made)
#   beep.mixed   - finished, but a warning / WARNING / problem NOTE was given
# Made-up data only; run the whole script. Section 6 plays the sounds.
# install.packages("beepr") for the sounds (DESCRIPTION Suggests).
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
last <- function() Batz:::util_beep_last()$status
BEEP <- c("beep.finished", "beep.success", "beep.failure", "beep.mixed")

## ---- 1. every exported function ends with the four beep inputs ----------------
fns <- getNamespaceExports("Batz")
fns <- fns[vapply(fns, function(f) is.function(get(f, envir = asNamespace("Batz"))), logical(1))]
ends <- vapply(fns, function(f) identical(tail(names(formals(get(f))), 4), BEEP), logical(1))
print(fns[!ends])                                                              # expect character(0)
ok(all(ends), paste(length(fns), "exported functions end with", paste(BEEP, collapse = ", ")))
defs <- vapply(fns, function(f) { a <- formals(get(f))
  identical(a$beep.finished, FALSE) && identical(a$beep.success, 4) && identical(a$beep.failure, 9) && identical(a$beep.mixed, 6) }, logical(1))
ok(all(defs), "defaults FALSE / 4 / 9 / 6")

## ---- 2. which sound: success / failure / mixed --------------------------------
st <- function(lines, warn = 0L, error = FALSE) Batz:::util_beep_status(error, warn, lines)
ok(st(c("Saved: x.csv", "NOTE: groupby = \"site\" matched to the column $site.")) == "success", "no problem lines: success")
ok(st("anything", error = TRUE) == "failure", "error: failure")
ok(st("No plots were generated - see NOTE messages above.") == "failure", "\"No plots were generated\": failure")
ok(st("No plots were made - see NOTE messages above.") == "failure", "\"No plots were made\": failure")
ok(st("Saved: x.csv", warn = 1L) == "mixed", "R warning: mixed")
ok(st("WARNING: 3 inputs did not match: a, b, c") == "mixed", "WARNING line: mixed")
ok(st("  [skipped] could not read 'x.csv': bad") == "mixed", "[skipped] file: mixed")
ok(st("These SM4 files failed to merge as they lacked enough matching headers: a.txt") == "mixed", "failed files: mixed")
ok(st("NOTE: batz.generate_plotframe.sm4 - 2 check(s) with an unreadable date/time or no aru.name dropped.") == "mixed", "problem NOTE: mixed")
ok(st("NOTE: fig.list row 'A' matched 0 records of data - no plot made.") == "mixed", "NOTE no plot made: mixed")

## ---- 3. beep.finished = FALSE: nothing played, same result --------------------
assign("last", NULL, envir = Batz:::BEEP_STATE)
a <- batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", dir.save = NULL)
ok(is.null(Batz:::util_beep_last()), "FALSE (default): no sound")
b <- batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", dir.save = NULL, beep.finished = TRUE)
ok(identical(a, b), "TRUE: same result as FALSE")

## ---- 4. real calls ---------------------------------------------------------------
## success
batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", dir.save = NULL, beep.finished = TRUE)
ok(last() == "success", "batz.generate_figlist: success")
## mixed - one SM4 check with an unreadable date is dropped
t <- as.POSIXct("2026-06-26 20:02:59", tz = "UTC") + 60 * 0:200
sm4 <- data.frame(aru.name = "AYERS", date = format(t, "%Y-%m-%d"), time = format(t, "%H:%M:%S"),
                  mic0.type = "U2", power.v = 6.4, temperature.c = 21.5, files = 1, scrubbed = 0)
sm4$date[5] <- "not a date"
pf <- batz.generate_plotframe.sm4(sm4, dir.save = NULL, beep.finished = TRUE)
ok(last() == "mixed", "batz.generate_plotframe.sm4 with a bad date row: mixed")
## failure - error
e <- try(batz.plot.heatmap_activity.species(data.frame(), beep.finished = TRUE), silent = TRUE)
ok(inherits(e, "try-error") && last() == "failure", "batz.plot.heatmap_activity.species with no data: failure")
## an error still names the Batz function (not the beep wrapper)
ok(grepl("batz.plot.heatmap_activity.species", conditionCall(attr(e, "condition"))[[1]]) ||
     is.null(conditionCall(attr(e, "condition"))), "error message keeps the function's call")
## choose the sounds
batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", dir.save = NULL, beep.finished = TRUE, beep.success = 3)
ok(identical(Batz:::util_beep_last()$sound, 3), "beep.success = 3 used")
batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", dir.save = NULL, beep.finished = "TRUE")
ok(last() == "success", "beep.finished = \"TRUE\" (text, as from a csv) also works")

## ---- 5. no beepr: a NOTE, no error ------------------------------------------------
if (!requireNamespace("beepr", quietly = TRUE))
  cat("beepr is not installed - every beep above printed a NOTE instead of a sound. install.packages(\"beepr\")\n")

## ---- 6. listen: success, failure, mixed -------------------------------------------
if (requireNamespace("beepr", quietly = TRUE) && interactive()) {
  batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", dir.save = NULL, beep.finished = TRUE); Sys.sleep(2)   # 4 "complete"
  try(batz.plot.heatmap_activity.species(data.frame(), beep.finished = TRUE), silent = TRUE); Sys.sleep(2)           # 9 "wilhelm"
  pf <- batz.generate_plotframe.sm4(sm4, dir.save = NULL, beep.finished = TRUE)                                    # 6 "ready"
}
