# =============================================================================
# batz.plot.barline_meancalls.weather.dev.R
# -----------------------------------------------------------------------------
# Dev / test script for batz.plot.barline_meancalls.weather() (Batz package).
# Section 1: made-up data, run the whole script. Section 2 (commented): the
# NA-Bat files.
# =============================================================================

library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
dir.out <- file.path(tempdir(), "barline_meancalls"); unlink(dir.out, recursive = TRUE)

## ---- 1. made-up data: sun region "R1", 3 ARUs (label "R1" = all three), 10 nights -------------
## data is batz.generate.pltfr_bat.calls output: bar = $passes.total / $aru.active_count
nights <- seq(as.Date("2026-07-01"), as.Date("2026-07-10"), by = "day")
arulist <- data.frame(aru.name = c("R1-A", "R1-B", "R1-C"), aru.label = c("R1-North", "R1-South", "R1-West"),
                      sunregion = "R1", date.start = "7/1/2026", date.end = "7/11/2026")
bats <- rbind(data.frame(date = format(nights), species = "All Detections", aru.label = "R1", aru.name = "R1-A; R1-B; R1-C",
                         aru.deployed_count = 3, aru.active_count = 3, passes.total = 90),
              data.frame(date = format(nights), species = "epfu", aru.label = "R1", aru.name = "R1-A; R1-B; R1-C",
                         aru.deployed_count = 3, aru.active_count = 3, passes.total = 18))
out.n <- bats$date %in% c("2026-07-04", "2026-07-05")                                       # R1-C out Jul 4-5
bats$aru.active_count[out.n] <- 2; bats$passes.total[out.n] <- bats$passes.total[out.n] * 2 / 3
t <- seq(as.POSIXct("2026-07-01 00:00", tz = "UTC"), as.POSIXct("2026-07-11 23:55", tz = "UTC"), by = "15 min")
h <- as.numeric(format(t, "%H")) + as.numeric(format(t, "%M")) / 60
weather <- data.frame(site = "R1;R2", date.time = format(t, "%Y-%m-%d %H:%M:%S"),
                      temperature.c = round(15 + 6 * cos((h - 15) / 24 * 2 * pi), 2),
                      precipitation.mm_interval = 0)
wet <- function(d, h0, h1, mm) weather$precipitation.mm_interval[as.Date(t) == as.Date(d) & h >= h0 & h < h1] <<- mm
wet("2026-07-02", 19, 21, 0.5)                              # 4 mm 18:00-24:00            -> black
wet("2026-07-06", 13, 15, 0.5); wet("2026-07-07", 2, 4, 0.5) # 12-18 and 00-08 next day  -> the second: 00:00-08:00
wet("2026-07-08", 13, 14, 0.1)                              # 0.4 mm only                 -> none
fl <- data.frame(plot = TRUE, plot.type = "barline_meancalls.weather", plot.set = "R1",
                 date.start = "7/1/2026", date.end = "7/10/2026")

r <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, project.name = "acme", dir.save = dir.out)
m <- r$data[r$data$spp.id == "All Detections", ]
ok(all(m$observation.count[!m$date %in% c("2026-07-04", "2026-07-05")] == 30), "mean = passes.total / aru.active_count (90 / 3 = 30)")
ok(all(m$observation.count[m$date %in% c("2026-07-04", "2026-07-05")] == 30) &&
   all(m$detectors[m$date %in% c("2026-07-04", "2026-07-05")] == 2), "nights with 2 active ARUs: 60 / 2 = 30")
ok(!any(grepl("MOB", m$group)), "no mobile bars")
n <- r$nights
ok(n$rain[n$date == as.Date("2026-07-02")] == "18:00-24:00", "rain 18:00-24:00 > 1 mm")
ok(n$rain[n$date == as.Date("2026-07-06")] == "00:00-08:00", "rain in two windows: the second")
ok(n$rain[n$date == as.Date("2026-07-08")] == "none", "0.4 mm: none")
x <- weather[as.Date(t) == as.Date("2026-07-03") & h >= 20, ]
ok(isTRUE(all.equal(n$temperature.max[n$date == as.Date("2026-07-03")], max(x$temperature.c))) &&
   isTRUE(all.equal(n$temperature.min[n$date == as.Date("2026-07-03")], min(x$temperature.c))), "temperature max / min 20:00-24:00")
ok(length(r$files) == 1 && grepl("^acme_barline_meancalls\\.weather_R1_20260701to20260710_[0-9]{14}\\.png$", basename(r$files)), "file name")
g <- ggplot2::ggplot_build(r$plots[["R1"]])
ok(any(vapply(r$plots[["R1"]]$layers, function(l) inherits(l$geom, "GeomRect"), logical(1))), "rain strip drawn")

## settings in the call: rain.multiple, temp.range
r2 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL,
                                          rain.multiple = "first", temp.range = c(0, 40))
ok(r2$nights$rain[r2$nights$date == as.Date("2026-07-06")] == "12:00-18:00", "rain.multiple = \"first\"")
## no fig.list: one plot per sun region, window from arulist
r3 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, dir.save = NULL)
ok(names(r3$plots) == "R1" && max(r3$nights$date) == as.Date("2026-07-10"), "no fig.list: one plot per $aru.label, arulist window (to the night before date.end)")
e <- try(batz.plot.barline_meancalls.weather(data = bats[setdiff(names(bats), "aru.active_count")], weather = weather, aru.list = arulist, dir.save = NULL), silent = TRUE)
ok(inherits(e, "try-error") && grepl("missing headers: data \\$aru.active_count", e) && grepl("pltfr_bat.calls", e), "not a pltfr_bat.calls frame: error")
d.old <- data.frame(spp.id = "epfu", date = format(nights), observation.count = 6, aru.name = "R1-A")
e2 <- try(batz.plot.barline_meancalls.weather(data = d.old, weather = weather, aru.list = arulist, dir.save = NULL), silent = TRUE)
ok(inherits(e2, "try-error") && grepl("must be batz.generate.pltfr_bat.calls\\(\\) output", e2), "per-ARU table (no n.detectors any more): error")
o3 <- capture.output(r3b <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, mobile.nights = NULL, n.detectors = 3, dir.save = NULL))
ok(length(r3b$plots) == 1 && any(grepl("WARNING.*mobile.nights / n.detectors no longer used", o3)), "old mobile.nights / n.detectors in a call: WARNING, ignored")

## aes.plotopts missing settings: the built-in values (was: Error in if (w[1] < 12) ... missing value)
po <- Batz:::batz.db("plotopts.batz.plot.barline_meancalls.weather")
other <- Batz:::batz.db("plotopts.batz.plot.bar_activity.community")          # another function's tab
out4 <- capture.output(r4 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL,
                                                                 aes.plotopts = other))
ok(any(grepl("none of this function's own settings", out4)) && identical(r4$nights$rain, r$nights$rain),
   "aes.plotopts = another function's tab: NOTE, built-in settings used")
out5 <- capture.output(r5 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL,
                                                                 aes.plotopts = po[po$parameter != "rain.windows", ]))
ok(any(grepl("no row for rain.windows", out5)) && identical(r5$nights$rain, r$nights$rain), "rain.windows row missing: NOTE, built-in windows")
po6 <- po; po6$default.value[po6$parameter == "rain.windows"] <- "evening"
out6 <- capture.output(r6 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL,
                                                                 aes.plotopts = po6))
ok(any(grepl("rain.windows 'evening' could not be read", out6)) && identical(r6$nights$rain, r$nights$rain), "rain.windows unreadable: NOTE, built-in windows")

## ---- 2. Norcross (Josh's files) -----------------------------------------------------------
# plfr.1daysb <- batz.generate.pltfr_bat.calls(vetted.acoustics, dir.load = wd.Summary, save.auto = FALSE)
# batz.plot.barline_meancalls.weather(data = plfr.1daysb, weather = weatherdata, aru.list = aru.list, fig.list = fig.list,
#                                     aes.plotopts = pltop, aes.style = project.name, project.name = project.name, dir.save = wd.charts)

## ---- weather matched by $aru.name first, then $site (2026-11-30, per Josh) --------
## batz.generate_weatherunderground.arulist() output has $aru.name (ARUs joined with ";")
## and no $site: rows are matched to a sun region through its ARUs in arulist.
al.w <- data.frame(aru.name = c("A1", "A2", "B1"), aru.label = c("a1", "a2", "b1"), sunregion = c("R1", "R1", "R2"),
                   date.start = "2026-07-01", date.end = "2026-07-04")
d.w <- expand.grid(aru.label = c("R1", "R2"), date = format(seq(as.Date("2026-07-01"), as.Date("2026-07-03"), 1)), stringsAsFactors = FALSE)
d.w$species <- "EPFU"; d.w$passes.total <- 10; d.w$aru.active_count <- 2
tm.w <- format(seq(as.POSIXct("2026-07-01 00:00", tz = "UTC"), as.POSIXct("2026-07-04 23:00", tz = "UTC"), by = "hour"), "%Y-%m-%d %H:%M:%S")
w.w <- rbind(data.frame(station.code = "S1", aru.name = "A1;A2", site = "R1", date.time = tm.w, temperature.c = 20, precipitation.mm_interval = 0),
             data.frame(station.code = "S2", aru.name = "B1", site = "R2", date.time = tm.w, temperature.c = 10, precipitation.mm_interval = 0))
r.aru  <- batz.plot.barline_meancalls.weather(data = d.w, weather = w.w, aru.list = al.w, save.auto = FALSE)                               # by $aru.name
r.site <- batz.plot.barline_meancalls.weather(data = d.w, weather = w.w[setdiff(names(w.w), "aru.name")], aru.list = al.w, save.auto = FALSE)  # no $aru.name: by $site
stopifnot(identical(r.aru$nights, r.site$nights),
          all(r.aru$nights[r.aru$nights[[1]] == "R1", 3] == 20), all(r.aru$nights[r.aru$nights[[1]] == "R2", 3] == 10))
e <- try(batz.plot.barline_meancalls.weather(data = d.w, weather = w.w[c("date.time", "temperature.c", "precipitation.mm_interval")], aru.list = al.w,
                                             save.auto = FALSE), silent = TRUE)
stopifnot(grepl("weather \\$aru.name \\(or \\$site\\)", e))

## same size, panel order and settings as batz.plot.bar_activity.site
po.b <- Batz:::batz.db("plotopts.batz.plot.barline_meancalls.weather")
po.s <- Batz:::batz.db("plotopts.batz.plot.bar_activity.site")
ok(all(po.s$parameter %in% po.b$parameter), "pltop.barline_meancalls.weather has every bar_activity.site setting")
sh <- intersect(po.s$parameter, po.b$parameter); sh <- setdiff(sh, c("yaxe.title", "legend.groupval.colors"))
ok(identical(po.s$default.value[match(sh, po.s$parameter)], po.b$default.value[match(sh, po.b$parameter)]), "... with the same defaults (yaxe.title and legend.groupval.colors its own)")
ok(po.b$default.value[po.b$parameter == "legend.groupval.colors"] == "grey", "legend.groupval.colors default: grey")
if (requireNamespace("png", quietly = TRUE)) {
  d <- dim(png::readPNG(r$files[1]))
  w <- (as.numeric(po.s$default.value[po.s$parameter == "plot.width"]) + as.numeric(po.s$default.value[po.s$parameter == "ggsave.width.pad"])) * 300
  h <- (as.numeric(po.s$default.value[po.s$parameter == "plot.height"]) + as.numeric(po.s$default.value[po.s$parameter == "ggsave.height.pad"])) * 300
  ok(abs(d[2] - w) <= 2 && d[1] >= h - 2, sprintf("PNG %d x %d px = bar_activity.site's plot.width/height + pads at 300 dpi", d[2], d[1]))
}
pv <- levels(factor(r$plots[[1]]$data$facet.panel.value))
fl.p <- fl[1, ]; fl.p$plot.dimensions <- "1 page"
r7 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl.p, project.name = "acme", dir.save = dir.out)
if (requireNamespace("png", quietly = TRUE)) { d <- dim(png::readPNG(r7$files[1])); ok(d[2] == 1950 && d[1] >= 2250, "$plot.dimensions = \"1 page\": 6.5 x 7.5 in (taller only when the legend needs more rows, as in bar_activity.site)") }
out8 <- capture.output(r8 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL,
                                                                 bar.mean.fill = "red"))
ok(any(grepl("bar.mean.fill replaced by legend.groupval.colors", out8)), "old bar.mean.fill: WARNING, read as legend.groupval.colors")

## an older pltop: headers spelled "Parameter" / "default value", bar_activity.site rows missing
po.old <- Batz:::batz.db("plotopts.batz.plot.barline_meancalls.weather")
po.old <- po.old[!po.old$parameter %in% c("facpan.numcol", "bar.width", "legend.position", "ggsave.dpi"), ]
po.old$default.value[po.old$parameter == "temp.window"] <- "21:00;24:00"
names(po.old)[names(po.old) == "default.value"] <- "default value"; names(po.old)[names(po.old) == "parameter"] <- "Parameter"
r9 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl,
                                          aes.plotopts = po.old, aes.style = "override.value", dir.save = NULL)
ok(length(r9$plots) == 1, "older pltop (other header spelling, missing rows): plotted - missing rows take the built-in values")
x9 <- weather[as.Date(t) == as.Date("2026-07-03") & as.numeric(format(t, "%H")) >= 21, ]
tmax <- function(rr) rr$nights$temperature.max[rr$nights$date == as.Date("2026-07-03")]
ok(isTRUE(all.equal(tmax(r9), max(x9$temperature.c))) && tmax(r9) < tmax(r),
   "older pltop: its own value read from the \"default value\" column (temp.window = 21:00;24:00)")

## temp.window past midnight: 18:00 on the night's date to 01:00 the next morning
r9b <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl,
                                           temp.window = "18:00;01:00", dir.save = NULL)
x9b <- weather[(as.Date(t) == as.Date("2026-07-03") & as.numeric(format(t, "%H")) >= 18) |
               (as.Date(t) == as.Date("2026-07-04") & as.numeric(format(t, "%H")) < 1), ]
ok(isTRUE(all.equal(tmax(r9b), max(x9b$temperature.c))) && !is.na(tmax(r9b)),
   "temp.window 18:00;01:00 runs into the next morning (max over 18:00-01:00)")

## older pltop rows facet.set / facet.label / bar.mean.fill: read when the fig.list row is blank
po.fs <- Batz:::batz.db("plotopts.batz.plot.barline_meancalls.weather")
po.fs <- po.fs[po.fs$parameter != "legend.groupval.colors", ]
po.fs <- rbind(po.fs, data.frame(category = "Bars", parameter = c("facet.set", "facet.label", "bar.mean.fill"),
                                 default.value = c("AllDet;epfu", "AllDet=All detections", "red"), override.value = "", notes = ""))
out.fs <- capture.output(r10 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, aes.plotopts = po.fs, dir.save = NULL))
lv <- levels(factor(ggplot2::ggplot_build(r10$plots[["R1"]])$layout$layout$facet.panel.value))
ok(length(lv) == 2 && any(grepl("All detections", lv)), "aes.plotopts facet.set / facet.label used when the fig.list row is blank")
ok(any(grepl("bar.mean.fill / bar.mobile.fill replaced by legend.groupval.colors", out.fs)) &&
   any(grepl('legend.groupval.colors = "red;#1f78b4"', out.fs)), "aes.plotopts bar.mean.fill row read as legend.groupval.colors (WARNING)")


## mean bars: the first legend.groupval.colors colour (built-in "grey")
r11 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl,
                                           dir.save = NULL, save.auto = FALSE)
gb <- ggplot2::ggplot_build(r11$plots[[1]])
fills <- unique(unlist(lapply(gb$data, function(d) if ("fill" %in% names(d)) d$fill)))
ok(any(fills %in% c("grey", "#BEBEBE")), "mean bars take legend.groupval.colors' first colour (grey)")
r12 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl,
                                           dir.save = NULL, legend.groupval.colors = "red")
f12 <- unique(unlist(lapply(ggplot2::ggplot_build(r12$plots[[1]])$data, function(d) if ("fill" %in% names(d)) d$fill)))
ok("red" %in% f12 && !"#1f78b4" %in% f12, "legend.groupval.colors = red: mean bars red")

## ---- count header $observation.count (2026-12-14) ------------------------------------
f <- Batz:::util_count.header
ok(identical(names(f(data.frame(observation_count = 1))), "observation.count"), "util_count.header: $observation_count -> $observation.count")
ok(identical(names(f(data.frame(observation.count = 1, obs = 2))), c("observation.count", "obs")), "util_count.header: $observation.count kept, $obs left alone")

## ---- batz.generate.pltfr_bat.calls frame: plot.set picks the $aru.label ("All ARUs") ------------
## bar = $passes.total / $aru.active_count; fig.list $plot.set_label = TRUE gives the legend the label
calls <- rbind(data.frame(date = format(nights, "%m/%d/%Y"), species = "All Detections", aru.label = "All ARUs", aru.name = "R1-A; R1-B; R1-C",
                          aru.deployed_count = 3, aru.active_count = 3, passes.total = 90),
               data.frame(date = format(nights, "%m/%d/%Y"), species = "All Detections", aru.label = "R1-North", aru.name = "R1-A",
                          aru.deployed_count = 1, aru.active_count = 1, passes.total = 30))
calls$aru.active_count[calls$aru.label == "All ARUs" & calls$date == "07/04/2026"] <- 2
calls$passes.total[calls$aru.label == "All ARUs" & calls$date == "07/04/2026"] <- 60
flc <- data.frame(plot = TRUE, plot.type = "barline_meancalls.weather", plot.set = "All ARUs", plot.set_label = "TRUE",
                  date.start = "7/1/2026", date.end = "7/10/2026")
outc <- capture.output(rc <- batz.plot.barline_meancalls.weather(data = calls, weather = weather, aru.list = arulist, fig.list = flc, dir.save = NULL, save.auto = FALSE))
dc <- rc$data[rc$data$spp.id == "All Detections", ]
ok(length(rc$plots) == 1 && all(abs(dc$observation.count - 30) < 1e-9) && dc$detectors[dc$date == "2026-07-04"] == 2,
   "pltfr_bat.calls frame: 'All ARUs' bars = passes.total / aru.active_count (90/3, 60/2 = 30)")
ok(all(dc$aru.label == "All ARUs"), "plot.set picks the $aru.label; plot.set_label works")

## ---- temperature line colours: temp.max.linecolor / temp.min.linecolor (default red / blue) ---------
cols.of <- function(g) unlist(lapply(g$layers, function(l) if (inherits(l$geom, "GeomLine")) l$aes_params$colour))
rt <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL, save.auto = FALSE)
ok(identical(cols.of(rt$plots[[1]]), c("red", "blue")), "default: max line red, min line blue")
rt2 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL, save.auto = FALSE,
                                           temp.max.linecolor = "orange", temp.min.linecolor = "navy")
ok(identical(cols.of(rt2$plots[[1]]), c("orange", "navy")), "temp.max.linecolor / temp.min.linecolor in the call")
o3 <- capture.output(rt3 <- batz.plot.barline_meancalls.weather(data = bats, weather = weather, aru.list = arulist, fig.list = fl, dir.save = NULL,
                                                               save.auto = FALSE, temp.line.color = "green"))
ok(identical(cols.of(rt3$plots[[1]]), c("green", "green")) && any(grepl("WARNING.*temp.line.color replaced", o3)), "old temp.line.color in the call: both lines, WARNING")

cat("\nALL TESTS PASSED\n")
