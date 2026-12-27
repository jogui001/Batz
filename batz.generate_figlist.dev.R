# =============================================================================
# batz.generate_figlist.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.generate_figlist() (Batz package).
# Writes the fig.list template workbook (tab "fig.list": every fig.list
# heading, one starter row per plot function; tab "descriptions": what each
# heading does and which functions need or use it).
# Run the whole script; the workbook is saved in dir.out.
# =============================================================================

library(Batz)

dir.out <- file.path(tempdir(), "figlist_test"); dir.create(dir.out, showWarnings = FALSE)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }

## 1. All plot functions (functions = ""); those without a fig.list argument get no row (NOTE)
f <- batz.generate_figlist(dir.save = dir.out)
print(basename(f$file))                                   # fig.list_template_<timestamp>.xlsx
print(names(f$fig.list))
print(f$fig.list$plot.type)                               # one starter row per plot function
# View(f$descriptions)
ok(identical(openxlsx::getSheetNames(f$file), c("data", "descriptions", "function.inputs", "log")), "tabs: data (the fig.list), descriptions, function.inputs, log")
ok(all(nzchar(f$descriptions$description)), "every heading has a description")
ok(identical(names(f$descriptions), c("header", "required.in", "optional.in", "description")), "descriptions headers")
## $plot first, every starter row FALSE (a model row), headings grouped as in Batz_reference_db FIGLIST_all (2026-11-09)
ok(identical(names(f$fig.list)[1:3], c("plot", "plot.type", "plot.name")) && all(f$fig.list$plot == "FALSE"), "$plot first, model rows FALSE")
print(names(f$fig.list))   # plot, plot.type, plot.name | data: plot.set ... pool | facets | columns / time | X axis | Y axis | Y right | legend / bins

## 2. Only some functions; project name in the file name
f2 <- batz.generate_figlist(functions = c("batz.plot.heatmap_aru.time", "batz.plot.barfloat_detect.1st.last"),
                            project.name = "Bristol NH", dir.save = dir.out)
print(basename(f2$file))                                  # Bristol-NH_fig.list_template_<timestamp>.xlsx
ok(nrow(f2$fig.list) == 2, "one row per chosen function")

## 3. The template works as a fig.list: fill a row, the other rows are skipped by each function
fl <- openxlsx::read.xlsx(f$file, "data", check.names = FALSE, sep.names = ".")
fl[is.na(fl)] <- ""
i <- fl$plot.type == "heatmap_aru.time"
fl$plot.name[i] <- "my.site"; fl$plot.set[i] <- "my.site"            # ... fill in the rest, then:
# batz.plot.heatmap_aru.time(data = sm4, fig.list = fl, suntimes = suntimes, aes.plotopts = plotopts)

## example entries in every heading a plot type uses, "NA" in the others; $facet.label_format and $facet.label (2026-11-09)
ex.of <- function(x) sub("^optional_", "", x)          # the example, without "optional_" (2026-11-30)
bl <- which(ex.of(as.matrix(f$fig.list)) == "", arr.ind = TRUE)
bl.h <- names(f$fig.list)[bl[, "col"]]
ok(all(bl.h %in% c("date.interval", "break.start", "break.end") | (bl.h == "time.start" & f$fig.list$plot.type[bl[, "row"]] == "heatmap_aru.time")),
   "every used heading has an example entry (blank: $date.interval, $break.start / $break.end = no outage, and heatmap_aru.time time.start = 1 h before Dusk)")
ok(match("date.interval", names(f$fig.list)) == match("date.end", names(f$fig.list)) + 1, "$date.interval right after $date.end")
ok(all(c("facet.label_format", "facet.label") %in% names(f$fig.list)), "$facet.label_format and $facet.label headings")
print(f$fig.list[, c("plot.type", "facet.label_format", "facet.label")])

## functions = "" : every plot type (2026-11-09)
f3 <- batz.generate_figlist(functions = "", dir.save = NULL)
ok(nrow(f3$fig.list) == nrow(f$fig.list) && identical(f3$fig.list$plot.type, f$fig.list$plot.type), "functions = \"\": all plot types")

## $plot.dimensions: a heading for every plot type, right after $plot.name, with an example size (2026-11-09)
ok(identical(names(f$fig.list)[match("plot.set", names(f$fig.list)) + 0:2], c("plot.set", "plot.group", "plot.pool")), "$plot.set, $plot.group, $plot.pool side by side")
hw <- sub("[._].*$", "", names(f$fig.list)); ok(!any(duplicated(rle(hw)$values)), "headings with the same first word side by side")
ds <- function(h) f$descriptions$description[f$descriptions$header == h]
ok(!any(grepl("\nplot\\.", vapply(c("plot.set", "plot.group", "plot.pool", "facet.label", "date.start", "xaxe.interval"), ds, ""))), "one explanation for the shared headings")
bw <- f$fig.list$plot.type != "barline_meancalls.weather"   # barline_meancalls.weather: size from plot.width / plot.height
ok(all(f$fig.list$plot.dimensions[bw] != "NA"), "every plot type (but barline_meancalls.weather) has an example $plot.dimensions")
ok(all(ex.of(f$fig.list$plot.zero[bw]) == "FALSE"), "every plot type (but barline_meancalls.weather) has $plot.zero = FALSE")
z <- f$fig.list[, c("plot.type", grep("^plot.zero_", names(f$fig.list), value = TRUE))]; print(z)
ok(all(ex.of(z$plot.zero_sites.sampled[z$plot.type == "bar_activity.community"]) == "FALSE") &&
   all(ex.of(z$plot.zero_40khzmyo)[z$plot.type %in% c("bar_activity.site", "barfloat_detect.1st.last")] == "FALSE"), "plot.zero_<data> columns for multi-data plots")
print(f$fig.list[, c("plot.type", "plot.dimensions")])

e <- try(batz.generate_figlist(functions = "batz.not_a_function", dir.save = NULL), silent = TRUE)
ok(inherits(e, "try-error") && grepl("not a plot function", e), "unknown name: error")

## all batz.plot functions; "batz." / "batz.plot." optional (2026-11-24)
ok(identical(sort(f$fig.list$plot.type), sort(c("bar_activity.community", "bar_activity.site", "barfloat_detect.1st.last", "barline_meancalls.weather",
                                                "heatmap_activity.site", "heatmap_activity.species", "heatmap_aru.time"))), "every plot function with a fig.list")
f4 <- batz.generate_figlist(functions = c("plot.bar_activity.site", "barline_meancalls.weather", "BATZ.PLOT.HEATMAP_ARU.TIME"), dir.save = NULL)
ok(identical(f4$fig.list$plot.type, c("bar_activity.site", "barline_meancalls.weather", "heatmap_aru.time")), "\"batz.\" / \"batz.plot.\" optional, case ignored")
out <- capture.output(f5 <- batz.generate_figlist(functions = "meancalls", dir.save = NULL))
ok(f5$fig.list$plot.type == "barline_meancalls.weather" && any(grepl("read as batz.plot.barline_meancalls.weather", out)), "part of one name: used (NOTE)")
e <- try(batz.generate_figlist(functions = "heatmap", dir.save = NULL), silent = TRUE)
ok(inherits(e, "try-error") && grepl("matches several", e), "part of several names: error")
out <- capture.output(f6 <- batz.generate_figlist(functions = c("line_weather.daily", "heatmap_aru.time"), dir.save = NULL))
ok(nrow(f6$fig.list) == 1 && any(grepl("no fig.list argument, no row: batz.plot.line_weather.daily", out)), "no fig.list argument: no row (NOTE)")

## required heading = example; optional heading = "optional_<example>"; not used = "NA" (2026-11-30, per Josh)
d <- f$descriptions
for (i in seq_len(nrow(f$fig.list))) {
  fn <- paste0("batz.plot.", f$fig.list$plot.type[i])
  for (h in setdiff(names(f$fig.list), c("plot", "plot.type"))) {
    v <- f$fig.list[i, h]; r <- d[d$header == h, ]
    req <- fn %in% strsplit(r$required.in, "; ")[[1]]; opt <- fn %in% strsplit(r$optional.in, "; ")[[1]]
    if (req) stopifnot(!grepl("^optional_", v), v != "NA") else if (opt) stopifnot(grepl("^optional_", v)) else stopifnot(v == "NA")
  }
}
s <- f$fig.list[f$fig.list$plot.type == "bar_activity.site", ]
ok(s$plot.set_label == "optional_TRUE" && grepl("^optional_#", s$plot.set_color), "bar_activity.site: $plot.set_label / $plot.set_color optional")
ok(s$plot.set_label.header == "optional_aru.site" && s$plot.set_border == "optional_Net A;Net D" && s$plot.set_border.header == "optional_aru.label", "bar_activity.site: $plot.set_border headings optional")
## the plot functions read "optional_<example>" as blank
fl.na <- Batz:::plotutil_figlist_na(data.frame(a = c("optional_2026-04-03", "optional_", "optional", "x", "NA")))
ok(identical(fl.na$a, c(NA, NA, NA, "x", NA)), "\"optional_...\" cells read as blank")

cat("\nALL TESTS PASSED\n")
cat("Workbook in:", dir.out, "\n")
