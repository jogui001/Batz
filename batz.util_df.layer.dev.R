# =============================================================================
# batz.util_df.layer.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for util_df.layer() (internal, batz.util_df.layer.R): a
# data-frame input given as a list (or list of lists) is searched for its
# comparable table. Run the whole script.
# =============================================================================

library(Batz)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
L <- Batz:::util_df.layer

fl <- data.frame(plot = TRUE, plot.type = "bar_activity.site", plot.set = "A")
ds <- data.frame(heading = "plot", description = "x")
ok(identical(L(fl, "fig.list", "test"), fl), "a data frame is passed on unchanged")
ok(identical(L("x.csv", "fig.list", "test"), "x.csv") && is.null(L(NULL, "fig.list", "test")), "a path or NULL is passed on unchanged")
ok(identical(L(list(descriptions = ds, fig.list = fl), "fig.list", "test"), fl), "1. the table named like the input")
ok(identical(L(list(descriptions = ds, Fig_List = fl), "fig.list", "test"), fl), "1. name matched ignoring case and . / _")
ok(identical(L(list(a = ds, b = list(c = list(fig.list = fl))), "fig.list", "test"), fl), "any depth (list of lists)")
ok(identical(L(list(x = ds, my.fig.list.2026 = fl), "fig.list", "test"), fl), "2. the table whose name contains the input's name")
ok(identical(L(list(x = ds, y = fl), "fig.list", "test", need = c("plot", "plot.type", "plot.set")), fl), "3. the table with the needed headers")
ok(identical(L(list(only = fl), "data", "test"), fl), "5. the only table in the list")
fs <- data.frame(setting = "function", value.entered = "x", value.used = "x"); lg <- data.frame(type = "set", message = "x")
ok(identical(L(list(aru.means = fl, function.setting = fs, log = lg), "data", "test"), fl), "4. the only table besides function.setting / log")
ok(identical(L(list(data = fl, function.inputs = fs, log = lg, aru.list = fs), "weather", "test"), fl), "4b. a saved workbook's 'data' tab (function.inputs / log / aru.list are not data)")
e <- try(L(list(x = ds, y = fl), "data", "test"), silent = TRUE)
ok(inherits(e, "try-error") && grepl("list of 2 table\\(s\\) \\(x, y\\)", e), "no comparable table: stops and lists the tables")
ok(identical(L(list("epfu", "labo"), "data", "test"), list("epfu", "labo")), "a list with no data frame: passed on unchanged")
out <- capture.output(L(list(descriptions = ds, fig.list = fl), "fig.list", "batz.x"))
ok(any(grepl("NOTE: batz.x - fig.list is a list - its 'fig.list' table is used.", out, fixed = TRUE)), "NOTE names the table used")

## in a function: arulist given as the list from read_excel() of every tab
wb <- list(readme = ds, arulist = data.frame(aru.name = "A1", aru.label = "North"))
d <- data.frame(aru.name = "A1", date = "2026-07-01")
r <- batz.datawrangler_rename_arulist(aru.list = wb, data = list(merged = d))
ok(identical(r$aru.label, "North"), "batz.datawrangler_rename_arulist: aru.list and data given as lists")

cat("\nAll util_df.layer() checks passed.\n")
