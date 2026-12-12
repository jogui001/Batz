## batz.util_plot.check.overlap.dev.R
## Tests plotutil_check_overlap() (R/batz.util_plot.helpers.R): every Batz plot
## function adds ggplot2::guide_axis(check.overlap = TRUE) to its X and Y axes
## (and to the second axis when there is one), so axis labels that would
## overlap are left out.
##
## Run from any working folder after installing Batz:
##   pak::pak("jogui001/Batz")   # or devtools::load_all() in the repo
## Writes test PNGs into a "check.overlap_test" folder under the working folder.

suppressMessages({library(Batz); library(ggplot2)})
dir.out <- file.path(getwd(), "check.overlap_test"); dir.create(dir.out, showWarnings = FALSE)
ok <- function(test, cond) cat(sprintf("%-75s %s\n", test, if (isTRUE(cond)) "PASS" else "FAIL"))

## guide of one axis, for ggplot2 < 3.5 (list) and >= 3.5 (Guides object)
guide.of <- function(g, aes) {
  gl <- g$guides
  if (inherits(gl, "ggproto")) { i <- match(aes, gl$aesthetics); if (is.na(i)) NULL else gl$guides[[i]] } else gl[[aes]]
}
overlap.on <- function(g, aes) {
  gd <- guide.of(g, aes)
  if (is.null(gd)) return(FALSE)
  v <- if (!is.null(gd$params)) gd$params$check.overlap else gd$check.overlap
  isTRUE(v)
}

## ---- 1. the helper on its own ---------------------------------------------
d <- data.frame(x = as.Date("2026-06-01") + 0:27, y = 1:28)
g0 <- ggplot(d, aes(x, y)) + geom_col() + scale_x_date(breaks = d$x)          # 28 labels on a 4-in plot
g1 <- Batz:::plotutil_check_overlap(g0)
ok("1a X and Y axes get check.overlap = TRUE", overlap.on(g1, "x") && overlap.on(g1, "y"))
ok("1b no second-axis guide added when the plot has no second axis", is.null(guide.of(g1, "x.sec")) && is.null(guide.of(g1, "y.sec")))
g2 <- Batz:::plotutil_check_overlap(g0 + scale_y_continuous(sec.axis = sec_axis(~ . * 2)))
ok("1c plot with a second Y axis: y.sec also gets check.overlap = TRUE", overlap.on(g2, "y.sec"))
g3 <- ggplot(d, aes(factor(x), y)) + geom_col() + coord_polar()
ok("1d coord_polar plot returned unchanged", identical(Batz:::plotutil_check_overlap(g3), g3))
ok("1e non-ggplot returned unchanged", identical(Batz:::plotutil_check_overlap("a"), "a"))
ggsave(file.path(dir.out, "1_before.png"), g0, width = 4, height = 2.5, dpi = 150)
ggsave(file.path(dir.out, "1_after.png"), g1, width = 4, height = 2.5, dpi = 150)
cat("    see 1_before.png (28 labels run together) and 1_after.png (overlapping labels left out)\n")

## ---- 2. a plot function: crowded X axis in batz.plot.bar_activity.site --------
set.seed(1)
nights <- format(as.Date("2026-06-01") + 0:27)
pf <- expand.grid(spp.id = c("All Detections", "EPFU", "LABO"), date = nights, group = c("WTG-01", "WTG-02"),
                  stringsAsFactors = FALSE)
pf$observations.count <- rpois(nrow(pf), ifelse(pf$spp.id == "All Detections", 30, 10))
fl <- data.frame(plot = TRUE, plot.type = "bar_activity.site", plot.name = "crowded", plot.set = "WTG-01;WTG-02",
                 plot.group = "group", date.start = "06/01/2026", date.end = "06/28/2026", pool = FALSE,
                 facet.header = "sppid", facet.plot = TRUE, facet.set = "AllDet;epfu;labo",
                 facet.label_format = "common_name", all.detections = TRUE, myso = FALSE, "40khzmyo" = FALSE,
                 date.format = "%b-%d", xaxe.interval = "14",                     # 14 labels: too many for the panels
                 check.names = FALSE, stringsAsFactors = FALSE)
res <- batz.plot.bar_activity.site(data = pf, fig.list = fl, project.name = "check.overlap", dir.save = dir.out, save.auto = TRUE)
g <- res$ggplots[[1]]
ok("2a bar_activity.site: returned plot has check.overlap on X and Y", overlap.on(g, "x") && overlap.on(g, "y"))
cat("    see check.overlap_crowded_*.png: with xaxe.interval = 14 the overlapping dates are left out\n")

## ---- 3. every plot function calls the helper --------------------------------
for (fn in Batz:::plotutil_all_plots()) {
  body.txt <- paste(deparse(get(fn, envir = asNamespace("Batz"))), collapse = "\n")
  ok(sprintf("3  %s calls plotutil_check_overlap()", fn), grepl("plotutil_check_overlap(", body.txt, fixed = TRUE))
}

cat("\nTest files written to:", dir.out, "\n")
