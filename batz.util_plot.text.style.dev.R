## Dev tests: shared plot text settings (plotutil_text_theme) and drawing settings (plotutil_style)
## Run from the repo folder after installing Batz.
library(Batz)
library(ggplot2)
tt  <- Batz:::plotutil_text_theme
sty <- Batz:::plotutil_style
n.pass <- 0; n.fail <- 0
check <- function(ok, what) {
  if (isTRUE(ok)) { n.pass <<- n.pass + 1; cat("PASS:", what, "\n") } else { n.fail <<- n.fail + 1; cat("FAIL:", what, "\n") }
}
getter <- function(l) function(k) l[[k]]

## TEST 1: blank settings give no theme
check(is.null(tt(getter(list()))), "no settings -> NULL theme")

## TEST 2: every property of one element
th <- tt(getter(list(axis.title.x.size = "14", axis.title.x.face = "italic", axis.title.x.color = "red",
                     axis.title.x.angle = "10", axis.title.x.hjust = "0", axis.title.x.vjust = "1")))
e <- th$axis.title.x
check(e$size == 14 && e$face == "italic" && e$colour == "red" && e$angle == 10 && e$hjust == 0 && e$vjust == 1,
      "axis.title.x size/face/color/angle/hjust/vjust")

## TEST 3: shared rows fill in, element rows win
th <- tt(getter(list(axis.title.size = "9", axis.title.face = "bold", axis.title.y.size = "12", axis.text.size = "7")))
check(th$axis.title.x$size == 9 && th$axis.title.x$face == "bold", "axis.title.size/face reach axis.title.x")
check(th$axis.title.y$size == 12, "axis.title.y.size beats axis.title.size")
check(th$axis.title.y.right$size == 9, "axis.title.size reaches the right axis title")
check(th$axis.text.y.right$size == 7, "axis.text.size reaches the right axis labels")

## TEST 4: font family, caption, legend, strip
th <- tt(getter(list(font.family = "serif", plot.caption.color = "grey40", plot.caption.hjust = "0",
                     legend.text.angle = "45", strip.text.color = "blue")))
check(th$text$family == "serif", "font.family")
check(th$plot.caption$colour == "grey40" && th$plot.caption$hjust == 0, "plot.caption color/hjust")
check(th$legend.text$angle == 45, "legend.text.angle")
check(th$strip.text$colour == "blue", "strip.text.color")

## TEST 5: a bad number is a NOTE, not an error
out <- capture.output(th <- tt(getter(list(plot.title.size = "big", plot.title.color = "navy"))))
check(any(grepl("plot.title.size 'big' is not a number", out)) && th$plot.title$colour == "navy" && is.null(th$plot.title$size),
      "bad size NOTE, colour still used")

## TEST 6: "NA" / blank keeps the function's own value
th <- tt(getter(list(plot.title.color = "NA", plot.title.size = "")))
check(is.null(th), "NA / blank rows -> nothing set")

## TEST 7: plotutil_style
g <- getter(list(a.linewidth = "1.2", b.color = "NA", c.shape = "17", d.shape = "triangle", e.linetype = "dotted",
                 f.linewidth = "wide", g.fill = "none"))
check(sty(g, "a.linewidth", 0.5) == 1.2, "style: number")
check(is.na(sty(g, "b.color", "red")), "style: colour NA -> no colour")
check(sty(g, "c.shape", 19) == 17 && sty(g, "d.shape", 19) == "triangle", "style: shape number / name")
check(sty(g, "e.linetype", "solid") == "dotted", "style: linetype")
check(sty(g, "zzz.linewidth", 0.3) == 0.3, "style: blank -> default")
out <- capture.output(v <- sty(g, "f.linewidth", 0.4))
check(v == 0.4 && any(grepl("not a number", out)), "style: bad number NOTE -> default")
check(is.na(sty(g, "g.fill", "blue")), "style: fill none -> NA")

## TEST 8: the theme builds on a real plot
p <- ggplot(data.frame(x = 1:3, y = 1:3), aes(x, y)) + geom_point() + labs(title = "t", caption = "c") +
  scale_y_continuous(sec.axis = sec_axis(~ . * 2, name = "right")) +
  tt(getter(list(axis.title.y.right.color = "red", axis.text.y.right.angle = "90", plot.title.hjust = "0.5", font.family = "sans")))
f <- tempfile(fileext = ".png"); ggsave(f, p, width = 3, height = 3)
check(file.exists(f), "theme renders")

## TEST 9: every pltop tab carries the text rows
tabs <- c("bar_activity.community", "bar_activity.site", "bar_vegetation.species", "barfloat_detect.1st.last",
          "barline_meancalls.weather", "box_vegetation.dbh", "bullseye_clutter.mic", "heatmap_activity.site",
          "heatmap_activity.species", "heatmap_activity.time", "heatmap_aru.time", "line_weather.average", "line_weather.daily")
need <- c(paste0("plot.title.", c("size", "face", "color", "angle", "hjust", "vjust")),
          paste0("axis.title.x.", c("size", "face", "color", "angle", "hjust", "vjust")),
          paste0("axis.text.y.", c("size", "face", "color", "angle", "hjust", "vjust")),
          paste0("legend.text.", c("size", "face", "color", "angle", "hjust", "vjust")),
          paste0("strip.text.", c("size", "face", "color", "angle", "hjust", "vjust")), "font.family")
for (t in tabs) {
  po <- tryCatch(Batz:::batz.db(paste0("plotopts.batz.plot.", t)), error = function(e) NULL)
  miss <- setdiff(need, po$parameter)
  check(!is.null(po) && !length(miss), sprintf("pltop %s has the text rows%s", t, if (length(miss)) paste0(" - missing: ", paste(head(miss, 5), collapse = ", ")) else ""))
}
for (t in c("bar_activity.community", "barline_meancalls.weather", "line_weather.average", "line_weather.daily")) {
  po <- Batz:::batz.db(paste0("plotopts.batz.plot.", t))
  check(all(c("axis.title.y.right.color", "axis.text.y.right.size") %in% po$parameter), sprintf("pltop %s has the right-axis rows", t))
}

cat(sprintf("\n%d passed, %d failed\n", n.pass, n.fail))
if (n.fail == 0) cat("ALL TESTS PASSED\n")

## TEST 10: plot spacing - a plot with and without a right axis / caption get panels of the same size and place
n.pass <- 0; n.fail <- 0
d <- data.frame(x = rep(c("a", "b", "c"), 3), y = c(1, 50, 600, 2, 5, 9, 1, 1, 1), p = rep(c("All bats", "Eastern small-footed myotis", "Hoary bat"), each = 3))
base <- ggplot(d, aes(x, y, fill = "Bars")) + geom_col() + facet_wrap(~p, ncol = 3) + theme_bw() +
  theme(legend.position = "bottom") + labs(title = "t", y = "\nCount")
two <- base + scale_y_continuous(sec.axis = sec_axis(~ . / 20, name = "Temperature (C)")) + labs(caption = "Line one\nline two") +
  theme(plot.caption = element_text(size = 8, hjust = 0))
pan <- function(g) {
  tf <- tempfile(fileext = ".png"); ragg::agg_png(tf, width = 6, height = 4, units = "in", res = 100)
  gt <- Batz:::plotutil_space(g, 6, 4, "in", 100, list())
  grid::grid.newpage(); grid::grid.draw(gt)
  p <- gt$layout[gt$layout$name == "panel-1-1", ]
  w <- sapply(seq_along(gt$widths), function(i) grid::convertWidth(gt$widths[i], "in", TRUE))
  h <- sapply(seq_along(gt$heights), function(i) grid::convertHeight(gt$heights[i], "in", TRUE))
  dev.off()
  c(left = sum(w[seq_len(p$l - 1)]), top = sum(h[seq_len(p$t - 1)]), fixed.w = sum(w), fixed.h = sum(h))
}
a <- pan(base); b <- pan(two)
check(all(abs(a - b) < 0.01), sprintf("same panel place / size with and without right axis + caption (diff %s)", paste(round(a - b, 3), collapse = ", ")))
out <- capture.output(Batz:::plotutil_space(base, 6, 4, "in", 100, list(left = "0.1")))
check(any(grepl("space.yaxe.left", out)), "too-small space.yaxe.left gives a NOTE naming the setting")
gt <- Batz:::plotutil_space(base, 6, 4, "in", 100, list(left = "NONE", right = "NONE", bottom = "NONE"))
check(inherits(gt, "gtable"), "NONE: no padding, still a gtable")
cat(sprintf("\nTEST 10: %d passed, %d failed\n", n.pass, n.fail))
if (n.fail == 0) cat("ALL TESTS PASSED\n")

## TEST 11: text defaults are the same in every plot tab (batz.plot.bar_activity.site's)
site <- Batz:::batz.db("plotopts.batz.plot.bar_activity.site")
tk <- grep("^(plot\\.title|plot\\.caption|axis\\.title|axis\\.text|legend\\.title|legend\\.text|strip\\.text|font\\.family)", site$parameter, value = TRUE)
bad <- character(0)
for (t in tabs) {
  po <- Batz:::batz.db(paste0("plotopts.batz.plot.", t)); hit <- intersect(tk, po$parameter)
  dv <- function(x, k) { v <- x$default.value[match(k, x$parameter)]; ifelse(is.na(v), "", v) }
  if (any(dv(po, hit) != dv(site, hit))) bad <- c(bad, t)
}
check(!length(bad), paste("text defaults match bar_activity.site", paste(bad, collapse = ", ")))

## TEST 12: bar_activity.site with batz.generate.pltfr_bat.calls output - $plot.set as an $aru.name, and a label with a space
n.pass <- 0; n.fail <- 0
dd <- expand.grid(date = format(as.Date("2026-06-01") + 0:4), species = c("EPFU", "LABO"), stringsAsFactors = FALSE)
pf <- rbind(transform(dd, aru.label = "Times Square", aru.name = "NWS01", passes.total = 5),
            transform(dd, aru.label = "All ARUs", aru.name = "NWS01; NWS02", passes.total = 9))
pf$aru.active_count <- 1
fl <- data.frame(plot = "TRUE", plot.type = "bar_activity.site", plot.name = c("NWS01", "All"), plot.set = c("NWS01", "All ARUs"),
                 plot.group = "group", facet.header = "sppid", facet.plot = "TRUE", facet.set = "AllDet;NE",
                 facet.label_format = "common_name", all.detections = "TRUE", myso = "FALSE", `40khzmyo` = "FALSE",
                 pool = "FALSE", date.format = "%b/n%d", date.start = "2026-06-01", date.end = "2026-06-05",
                 xaxe.interval = "2", check.names = FALSE, stringsAsFactors = FALSE)
td <- file.path(tempdir(), "site_set"); unlink(td, TRUE); dir.create(td)
out <- capture.output(rs <- batz.plot.bar_activity.site(data = pf, fig.list = fl, dir.save = td, save.auto = TRUE))
check(any(grepl("'NWS01' is an \\$aru.name", out)), "plot.set NWS01 matched by $aru.name (NOTE)")
check(!any(grepl("All, ARUs", out)) && !any(grepl("'All ARUs'.*matched 0 rows", out)), "plot.set 'All ARUs' kept as one value")
check(length(list.files(td, pattern = "png$")) == 2, "two plots saved")
cat(sprintf("\nTEST 12: %d passed, %d failed\n", n.pass, n.fail))
if (n.fail == 0) cat("ALL TESTS PASSED\n")

## TEST 13: plotutil_set_by_aruname (barline, barfloat, heatmap_activity.species) and the page widths
n.pass <- 0; n.fail <- 0
dd <- data.frame(group = c("Times Square", "Gulf Dam", "Childs Road", "All ARUs"), aru.name = c("NWS01", "NWS03", "NWS03", "NWS01; NWS03"))
out <- capture.output(d3 <- Batz:::plotutil_set_by_aruname(dd, "NWS03", "group", "row", "fn"))
check(identical(d3$group, c("Times Square", "NWS03", "NWS03", "All ARUs")) && any(grepl("Gulf Dam, Childs Road", out)), "aru.name plot.set: that ARU's rows only, NOTE lists the labels")
check(identical(Batz:::plotutil_set_by_aruname(dd, "Times Square", "group")$group, dd$group), "aru.label plot.set: unchanged")
dd2 <- rbind(dd, data.frame(group = "NWS03", aru.name = "NWS03"))   # an unmatched record kept its $aru.name as label
invisible(capture.output(d4 <- Batz:::plotutil_set_by_aruname(dd2, "NWS03", "group")))
check(sum(d4$group == "NWS03") == 3, "aru.name that is also a $group: the label rows are used too")
dims <- sapply(c("1/2 page", "2/3 page", "1 page"), function(v) Batz:::plotutil_plot_dimensions(list(plot.dimensions = v), NULL, "x", "fn")[1])
check(all(dims == 6.5), "1/2, 2/3 and 1 page are 6.5 in wide")
po <- Batz:::batz.db("plotopts.batz.plot.barline_meancalls.weather")
check(po$default.value[po$parameter == "strip.text.size"] == "8", "strip.text.size default 8")
cat(sprintf("\nTEST 13: %d passed, %d failed\n", n.pass, n.fail))
if (n.fail == 0) cat("ALL TESTS PASSED\n")
