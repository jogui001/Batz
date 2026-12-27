## Test: every function reads table headings with "." or "_" the same (default.value = default_value)
## R/batz.util_standardize.headers.R: util_headers.std(), util_headers.name()
library(Batz)

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
dir.t <- file.path(tempdir(), "util_headers"); unlink(dir.t, recursive = TRUE); dir.create(dir.t)
std <- Batz:::standardize.headers

## tables as batz.prep_load.files() gives them: every heading lower case with "_"
snake <- function(x) if (is.data.frame(x)) { names(x) <- std(names(x)); x } else if (is.list(x)) { x[] <- lapply(x, snake); x } else x
plain <- function(x) {                                    # result without heading spelling, time stamps and plot objects
  if (inherits(x, "patchwork") || is.function(x) || is.environment(x)) return("object")
  if (inherits(x, c("gg", "ggplot"))) return(lapply(ggplot2::ggplot_build(x)$data, function(d) lapply(d, function(v) if (is.list(v)) "" else v)))
  if (is.data.frame(x)) { names(x) <- std(names(x)); return(lapply(x, plain)) }
  if (is.list(x)) return(lapply(x, plain))
  if (is.character(x)) return(gsub("[0-9]{14}", "#", gsub("[._]", "_", x)))
  attributes(x) <- NULL; x
}
quiet <- function(f, a) { utils::capture.output(r <- suppressMessages(suppressWarnings(do.call(f, a)))); r }
both <- function(name, a, tables) {                       # each table alone, then all of them, with "_" headings
  f <- get(name, asNamespace("Batz")); r <- plain(quiet(f, a))
  for (n in unique(list(tables, tables[1], tables[length(tables)]))) {
    b <- a; b[n] <- lapply(b[n], snake); ok(isTRUE(e <- all.equal(r, plain(quiet(f, b)))), paste0(name, "(", paste(n, collapse = ", "), ")", if (!isTRUE(e)) paste(e[1:2], collapse = " | ")))
  }
  invisible(r)
}

## ---- the helper ------------------------------------------------------------
d <- data.frame(default_value = 1, Aru_Name = 2, date_monitoringnight = 3, my_column = 4, common_name = 5, X = 6)
ok(identical(names(Batz:::util_headers.std(d)), c("default.value", "aru.name", "date.monitoringnight", "my_column", "common_name", "X")), "headings: Batz headings only")
d <- data.frame(aru.name = 1, aru_name = 2); ok(identical(names(Batz:::util_headers.std(d)), names(d)), "standard spelling already there: nothing renamed")
ok(identical(Batz:::util_headers.std(list(a = data.frame(site_name = 1), b = 2, c = NULL)), list(a = data.frame(site.name = 1), b = 2, c = NULL)), "lists: every table")
ok(identical(Batz:::util_headers.name(c("manid_sb", "aru.label", "text here", NA)), c("manid.sb", "aru.label", "text here", NA)), "heading names given as text")
ok(is.null(Batz:::util_headers.std(NULL)) && identical(Batz:::util_headers.std("a_b.csv"), "a_b.csv"), "NULL and paths unchanged")

## ---- plot settings (the default.value error) --------------------------------
f <- batz.generate_plotopts(functions = "bar_activity.site", project.name = "", file.format = "csv", dir.save = dir.t)
po <- read.csv(file.path(dir.t, basename(unlist(f)[1])), check.names = FALSE, colClasses = "character")

## ---- plots -------------------------------------------------------------------
set.seed(1); nights <- seq(as.Date("2026-07-01"), as.Date("2026-07-12"), by = "day"); n <- 240
calls <- data.frame(filename = sprintf("f%03d.wav", 1:n), aru.name = sample(c("A1", "A2", "A3"), n, TRUE), date.monitoringnight = format(sample(nights, n, TRUE)),
                    time = sprintf("%02d:%02d:00", sample(c(20:23, 0:4), n, TRUE), sample(0:59, n, TRUE)), manid.sb = sample(c("EPFU", "LABO", "MYLU"), n, TRUE), stringsAsFactors = FALSE)
calls$manid <- calls$autoid.kp <- calls$autoid.sb <- calls$manid.sb; calls$lat <- 43.6; calls$longitude <- -71.7
late <- calls$time < "12:00:00"; calls$date <- format(as.Date(calls$date.monitoringnight) + late); calls$call.datetime <- paste(calls$date, calls$time); calls$aru.label <- calls$aru.name
aru <- data.frame(aru.name = c("A1", "A2", "A3"), aru.label = c("Net A", "Net B", "Net C"), aru.site = c("North", "North", "South"), longitude = -71.7, latitude = 43.6,
                  date.start = "2026-07-01", date.end = "2026-07-13", time.zone = "America/New_York")
write.csv(aru, file.path(dir.t, "t.arulist.csv"), row.names = FALSE)
pf <- quiet(batz.generate.pltfr_bat.calls, list(data = calls, dir.load = dir.t, load.pattern = "*.arulist.csv", project.name = "t", save.auto = FALSE, groupby.heading = "aru.name"))
if (!is.data.frame(pf)) pf <- pf[[which(vapply(pf, is.data.frame, NA))[1]]]
pf.us <- quiet(batz.generate.pltfr_bat.calls, list(data = snake(calls), dir.load = dir.t, load.pattern = "*.arulist.csv", project.name = "t", save.auto = FALSE,
                                                    groupby.heading = "aru_name", groupby.date = "date_monitoringnight", spp.id = "manid_sb"))
if (!is.data.frame(pf.us)) pf.us <- pf.us[[which(vapply(pf.us, is.data.frame, NA))[1]]]
ok(isTRUE(all.equal(plain(pf), plain(pf.us))), "batz.generate.pltfr_bat.calls: groupby.heading / groupby.date / spp.id with \"_\"")
fig <- data.frame(plot = TRUE, plot.type = "bar_activity.site", plot.name = "p", plot.set = "A1; A2; A3", plot.group = "aru.name", plot.pool = "mean", facet.header = "sppid",
                  facet.plot = TRUE, facet.set = "AllDet;NE", all.detections = TRUE, `40khzmyo` = FALSE, myso = FALSE, facet.label_format = "common_name", date.format = "%b-%d",
                  date.start = "2026-07-01", date.end = "2026-07-12", xaxe.interval = 2, plot.set_label = "North; South", plot.set_label.header = "aru.site",
                  plot.set_border = "Net A", plot.set_border.header = "aru.label", check.names = FALSE)
for (pool in c("mean", "dodge", "stacked", "separate")) {
  fig$plot.pool <- pool
  a <- list(data = pf, aru.list = aru, fig.list = fig, aes.plotopts = po, project.name = "t", save.auto = FALSE)
  both("batz.plot.bar_activity.site", a, c("data", "aru.list", "fig.list", "aes.plotopts"))
}
g <- a; g$fig.list$plot.group <- "aru_name"; g$fig.list$plot.set_label.header <- "aru_site"; g$fig.list$plot.set_border.header <- "aru_label"
ok(isTRUE(all.equal(plain(quiet(batz.plot.bar_activity.site, a)), plain(quiet(batz.plot.bar_activity.site, g)))), "fig.list cells that name a heading")
both("batz.plot.heatmap_activity.time", list(data = calls, project.name = "t", save.auto = FALSE), "data")
ok(isTRUE(all.equal(plain(quiet(batz.plot.heatmap_activity.time, list(data = calls, save.auto = FALSE))),
                    plain(quiet(batz.plot.heatmap_activity.time, list(data = calls, date.col = "date_monitoringnight", save.auto = FALSE))))), "date.col with \"_\"")

tz <- "America/New_York"; t <- seq(as.POSIXct("2026-07-01 00:00", tz = tz), as.POSIXct("2026-07-13 23:45", tz = tz), by = "15 min"); h <- as.numeric(format(t, "%H"))
weather <- data.frame(site = "North", station.name = "S1", station.code = "K1", station.latitude = 43.6, station.longitude = -71.7, date.time = format(t, "%Y-%m-%d %H:%M:%S"),
                      temperature.c = 18 + 6 * cos((h - 15) / 24 * 2 * pi), wind.speed.kmh = 8, wind.gust.kmh = 16, precipitation.mm_interval = ifelse(h == 22, 0.5, 0))
sun <- data.frame(aru.name = "A1", date = format(nights), latitude = 43.6, longitude = -71.7, time.zone = tz, sunset = paste(nights, "20:30:00"), sunrise = paste(nights, "05:15:00"),
                  sunrise.monitoringnight = paste(nights + 1, "05:15:00"))
for (p in c("batz.plot.line_weather.daily", "batz.plot.line_weather.average")) both(p, list(data = weather, suntimes = sun, project.name = "t", save.auto = FALSE), c("data", "suntimes"))

quad <- data.frame(aru.label = rep(c("A1", "A2"), each = 4), a = rep(c("NE", "SE", "SW", "NW"), 2), canopy.cover = c(10, 40, 60, 90, 20, 30, 50, 80), understory.cover = c(5, 15, 25, 35, 45, 55, 65, 75))
names(quad)[2] <- "Select the quadrant you are assessing"
mic <- data.frame(aru.label = c("A1", "A2"), microphone.height = c(3, 4), microphone.orientation_horizontal = "N", microphone.orientation_vertical = "Skyward 45")
for (tt in list("data", "mic")) both("batz.plot.bullseye_clutter.mic", list(data = quad, mic = mic, project.name = "t", save.auto = FALSE), tt)

## ---- renaming and combining --------------------------------------------------
rt <- data.frame(old = c("aru.name", "B"), new = c("site", "b2")); x <- data.frame(aru_name = 1, B = 2, C_x = 3)
ok(identical(names(batz.prep_rename(x, rt, headers.rename = TRUE)), c("site", "b2", "C_x")), "batz.prep_rename: headings, \".\" = \"_\"")
ok(identical(batz.prep_rename(c("aru_name", "b"), rt), c("aru_name", "b2")), "batz.prep_rename: values only as written")
g1 <- data.frame(project.name = "p", aru.name = c("A", "A"), date = c("2026-07-02", "2026-07-01"), globalid = c("g2", "g1"))
both("batz.prep_consolidate.globalID", list(data = g1), "data")
ok(all(batz.prep_consolidate.globalID(snake(g1))$globalid_consolidate == "g1"), "batz.prep_consolidate.globalID: \"_\" headings found")
v <- data.frame(site = c("A1", "A2"), date.monitoringnight = "2026-07-01", species = c("EPFU", "LABO"))
both("batz.prep_format.vetted", list(data = v, aru.recode = data.frame(aru.name = "A1", aru.name.new = "Z1"), write.output = FALSE, save.auto = FALSE), c("data", "aru.recode"))
s <- list(deployment.history = data.frame(aru.name = "A1", date = "2026-07-01", visit.reason = "Deployment", aru.schedule = "sunset-sunrise"))
ok(isTRUE(all.equal(Batz:::plotframe.sm4.read.metadata(s, "x")$dh, Batz:::plotframe.sm4.read.metadata(stats::setNames(snake(s), "deployment_history"), "x")$dh)), "batz.generate.pltfr_sm4: site.metadata")

## ---- ARU appendix ------------------------------------------------------------
form <- function(d, ...) { h <- Batz:::batz.db(d)$batz.headers; h <- unique(h[!is.na(h) & nzchar(h)]); x <- as.data.frame(stats::setNames(rep(list(""), length(h)), h), check.names = FALSE)
  v <- list(...); x <- x[rep(1, max(lengths(v))), , drop = FALSE]; x[names(v)] <- v; rownames(x) <- NULL; x }
forms <- list(quad = form("s123.forms.quad", globalid = paste0("q", 1:4), aru.name = "A1", quadrant = c("NE", "SE", "SW", "NW"), canopy.cover = c("10", "40", "60", "90"), understory.cover = c("5", "15", "25", "35"),
                          vegetation.tree_tree1.species = "Red maple", vegetation.tree_tree1.dbh = "30", measurement.units = "cm"),
              deploy = form("s123.forms.habitat", globalid = "h1", aru.name = "A1", project.name = "t", date.habitat.assessment = "2026-07-01", date.deployment = "2026-07-01", date = "2026-07-01",
                            survey.type = "Summer - Acoustic", aru.make = "Wildlife Acoustics", aru.serial = "S4U1", microphone.serial = "M1", microphone.height = "3", microphone.orientation_horizontal = "N",
                            microphone.orientation_vertical = "Skyward 45", state = "Maine", county = "Penobscot", latitude = "45.9", longitude = "-68.6"),
              service = form("s123.forms.service", globalid = "s1", aru.name = "A1", project.name = "t", date = "2026-07-14", visit.reason = "Retrieval"))
inv <- data.frame(batz.equipment_serial = "S4U1", batz.equipment_type = "ARU", batz.equipment_make = "Wildlife Acoustics", batz.equipment_model = "SM4BatFS")
ap <- function(d, i = NULL) { r <- quiet(batz.generate_appendix.aru, list(data = d, equipment.inventory = i, project.name = "t", save.auto = TRUE, dir.save = tempfile("ap", dir.t), word = TRUE, pdf = FALSE, collate = TRUE, separate = FALSE)); r$sites }
s1 <- ap(forms); s2 <- ap(snake(forms)); s3 <- ap(forms, inv); s4 <- ap(forms, snake(inv))
ok(nrow(s1) == 1 && s1$survey.type != "" && s1$state == "Maine", "batz.generate_appendix.aru: form data read")
ok(isTRUE(all.equal(plain(s1), plain(s2))), "batz.generate_appendix.aru(data)"); ok(isTRUE(all.equal(plain(s3), plain(s4))), "batz.generate_appendix.aru(equipment.inventory)")

cat("\nAll checks passed.\n")
