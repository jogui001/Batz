# =============================================================================
# batz.util_beep.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for beep.finished (Batz package): every exported function
# ends its inputs with beep.finished = "FALSE". beep.finished is a vector of
# 1 or 3 elements, each "TRUE"/"T", "FALSE"/"F" or a number 0 to 11:
#   position 1 - success: no problems                          (default sound 4)
#   position 2 - mixed:   finished, but a warning / WARNING /
#                         problem NOTE was given                (default sound 6)
#   position 3 - failure: stopped with an error (plot functions:
#                         no plot made)                         (default sound 9)
# "TRUE" = default sound, "FALSE" or 0 = no sound, 1-11 = that beepr sound.
# One element sets all three. Anything else stops the function.
# Made-up data only; run the whole script. Section 7 plays the sounds.
# install.packages("beepr") for the sounds (DESCRIPTION Suggests).
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
last <- function() Batz:::util_beep_last()
MSG <- "beep.finished requires a vector with either 1 element or 3 elements made up of \"T\"/\"F\" and/or \"TRUE\"/\"FALSE\" and/or numbers between 0 to 11"

## ---- 1. every exported function ends with beep.finished = "FALSE" -------------
fns <- getNamespaceExports("Batz")
fns <- fns[vapply(fns, function(f) is.function(get(f, envir = asNamespace("Batz"))), logical(1))]
ends <- vapply(fns, function(f) identical(tail(names(formals(get(f))), 1), "beep.finished"), logical(1))
print(fns[!ends])                                                              # expect character(0)
ok(all(ends), paste(length(fns), "exported functions end with beep.finished"))
old <- vapply(fns, function(f) any(c("beep.success", "beep.failure", "beep.mixed") %in% names(formals(get(f)))), logical(1))
ok(!any(old), "no function has beep.success / beep.failure / beep.mixed")
defs <- vapply(fns, function(f) identical(formals(get(f))$beep.finished, "FALSE"), logical(1))
ok(all(defs), "default beep.finished = \"FALSE\"")

## ---- 2. reading beep.finished ---------------------------------------------------
p <- function(x) Batz:::util_beep_parse(x)
same <- function(x, on, sound) { r <- p(x); !is.null(r) && identical(unname(r$on), on) && identical(unname(r$sound), sound) }
ok(same("FALSE", c(FALSE, FALSE, FALSE), c(NA_real_, NA_real_, NA_real_)), "\"FALSE\": no beeps")
ok(same(FALSE, c(FALSE, FALSE, FALSE), c(NA_real_, NA_real_, NA_real_)), "FALSE (logical): no beeps")
ok(same("F", c(FALSE, FALSE, FALSE), c(NA_real_, NA_real_, NA_real_)), "\"F\": no beeps")
ok(same(0, c(FALSE, FALSE, FALSE), c(NA_real_, NA_real_, NA_real_)), "0: no beeps")
ok(same("TRUE", c(TRUE, TRUE, TRUE), c(4, 6, 9)), "\"TRUE\": all beeps, 4 / 6 / 9")
ok(same("t", c(TRUE, TRUE, TRUE), c(4, 6, 9)), "\"t\" (case ignored): all beeps")
ok(same(7, c(TRUE, TRUE, TRUE), c(7, 7, 7)), "7: all beeps, sound 7")
ok(same(c("FALSE", "TRUE ", "TRUE "), c(FALSE, TRUE, TRUE), c(NA, 6, 9)), "c(\"FALSE\",\"TRUE \",\"TRUE \"): mixed and failure only")
ok(same(c("TRUE", 7, "F"), c(TRUE, TRUE, FALSE), c(4, 7, NA)), "c(\"TRUE\", 7, \"F\"): 4 / 7 / none")
ok(same(c(0, 6, 11), c(FALSE, TRUE, TRUE), c(NA, 6, 11)), "c(0, 6, 11): 0 is FALSE")
ok(same(c("2", "0", "T"), c(TRUE, FALSE, TRUE), c(2, NA, 9)), "numbers as text")
bad <- list(c("TRUE", "FALSE"), c(1, 2, 3, 4), 12, -1, 4.5, NA, "", "yes", NULL, character(0), c("T", "", 7))
ok(all(vapply(bad, function(x) is.null(p(x)), logical(1))), "2 or 4+ elements, 12, -1, 4.5, NA, blank, text: not read")

## ---- 3. a value that can't be read stops the function with the message ---------
e <- try(batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = c("TRUE", "FALSE")), silent = TRUE)
ok(inherits(e, "try-error") && grepl(MSG, e, fixed = TRUE), "2 elements: stops with the beep.finished message")
e <- try(batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = 12), silent = TRUE)
ok(inherits(e, "try-error") && grepl(MSG, e, fixed = TRUE), "12: stops with the beep.finished message")
e <- try(batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.success = 4), silent = TRUE)
ok(inherits(e, "try-error") && grepl("unused argument", e), "old beep.success input: unused argument")

## ---- 4. which status: success / failure / mixed ---------------------------------
st <- function(lines, warn = 0L, error = FALSE) Batz:::util_beep_status(error, warn, lines)
ok(st(c("Saved: x.csv", "NOTE: groupby = \"site\" matched to the column $site.")) == "success", "no problem lines: success")
ok(st("anything", error = TRUE) == "failure", "error: failure")
ok(st("No plots were generated - see NOTE messages above.") == "failure", "\"No plots were generated\": failure")
ok(st("Saved: x.csv", warn = 1L) == "mixed", "R warning: mixed")
ok(st("WARNING: 3 inputs did not match: a, b, c") == "mixed", "WARNING line: mixed")
ok(st("  [skipped] could not read 'x.csv': bad") == "mixed", "[skipped] file: mixed")
ok(st("NOTE: fig.list row 'A' matched 0 records of data - no plot made.") == "mixed", "NOTE no plot made: mixed")

## ---- 5. real calls ----------------------------------------------------------------
assign("last", NULL, envir = Batz:::BEEP_STATE)
a <- batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE)
ok(is.null(last()), "\"FALSE\" (default): nothing watched, no sound")
b <- batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = "TRUE")
ok(identical(a, b), "\"TRUE\": same result as \"FALSE\"")
ok(last()$status == "success" && identical(last()$sound, 4), "success: sound 4")
batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = c(3, "T", "T"))
ok(identical(last()$sound, 3), "c(3, \"T\", \"T\"): success sound 3")
batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = c("FALSE", "TRUE", "TRUE"))
ok(last()$status == "success" && is.na(last()$sound), "c(\"FALSE\",\"TRUE\",\"TRUE\") on success: no sound")
## mixed - one SM4 check with an unreadable date is dropped
t <- as.POSIXct("2026-06-26 20:02:59", tz = "UTC") + 60 * 0:200
sm4 <- data.frame(aru.name = "AYERS", date = format(t, "%Y-%m-%d"), time = format(t, "%H:%M:%S"),
                  mic0.type = "U2", power.v = 6.4, temperature.c = 21.5, files = 1, scrubbed = 0)
sm4$date[5] <- "not a date"
pf <- batz.generate.pltfr_sm4(sm4, save.auto = FALSE, beep.finished = c("FALSE", "TRUE", "TRUE"))
ok(last()$status == "mixed" && identical(last()$sound, 6), "plotframe.sm4 with a bad date row: mixed, sound 6")
## failure - error
e <- try(batz.plot.heatmap_activity.species(data.frame(), beep.finished = c("F", "F", 8)), silent = TRUE)
ok(inherits(e, "try-error") && last()$status == "failure" && identical(last()$sound, 8), "error: failure, sound 8")
ok(grepl("batz.plot.heatmap_activity.species", deparse(conditionCall(attr(e, "condition")))[1]) ||
     is.null(conditionCall(attr(e, "condition"))), "error message keeps the function's call")

## ---- 6. no beepr: a NOTE, no error ------------------------------------------------
if (!requireNamespace("beepr", quietly = TRUE))
  cat("beepr is not installed - every beep above printed a NOTE instead of a sound. install.packages(\"beepr\")\n")

## ---- 7. listen: success, mixed, failure -------------------------------------------
if (requireNamespace("beepr", quietly = TRUE) && interactive()) {
  batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = "TRUE"); Sys.sleep(2)  # 4 "complete"
  pf <- batz.generate.pltfr_sm4(sm4, save.auto = FALSE, beep.finished = "TRUE"); Sys.sleep(2)                          # 6 "ready"
  try(batz.plot.heatmap_activity.species(data.frame(), beep.finished = "TRUE"), silent = TRUE); Sys.sleep(2)               # 9 "wilhelm"
  batz.generate_figlist(functions = "batz.plot.heatmap_aru.time", save.auto = FALSE, beep.finished = 2)                    # 2 "coin"
}
