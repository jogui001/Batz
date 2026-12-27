## batz.util_plot.pool.dev.R
## Dev/test script for $plot.set / $plot.group / $plot.pool, used the same way by every batz.plot.* function with a
## fig.list, and for sm.logs (nights an ARU ran, from its log) - added 2026-12-26, per Josh.
##
## KEEP THIS FILE OUTSIDE THE PACKAGE'S R/ FOLDER. Everything is synthetic; nothing to point at. Needs Batz installed.

library(Batz)
suppressWarnings(RNGversion("4.0.0")); set.seed(5)
ok <- function(x, what) { if (!isTRUE(x)) stop("FAILED: ", what); cat("ok -", what, "\n") }
q <- function(expr) { out <- utils::capture.output(r <- expr); list(r = r, out = paste(out, collapse = "\n")) }

## ---- data: A1 (Alpha Site) and B1 (Beta Site) from 7/21, C1 (Cedar) from 7/23; C1 ran on 7/25 without a bat -----
O<-file.path(tempdir(),"o"); dir.create(O)
A<-data.frame(aru.name=c("A1","B1","C1"),aru.label=c("Alpha Site","Beta Site","Cedar"),aru.site=c("S1","S1","S2"),date.start=c("7/21/2026","7/21/2026","7/23/2026"),date.end=c("7/28/2026","7/26/2026","7/28/2026"))
write.csv(A,file.path(O,"t.arulist.csv"),row.names=FALSE)
n<-120; a<-sample(c("A1","B1","C1"),n,TRUE); day<-as.Date("2026-07-21")+ifelse(a=="B1",sample(0:4,n,TRUE),ifelse(a=="C1",sample(2:6,n,TRUE),sample(0:6,n,TRUE)))
keep<-!(a=="C1"&day==as.Date("2026-07-25")); mins<-sample(480:900,n,TRUE); dt<-as.POSIXct(paste(day,"12:00:00"),tz="UTC")+mins*60
V<-data.frame(filename=paste0("f",1:n,".wav"),date.monitoringnight=format(day,"%m/%d/%Y"),aru.name=a,aru.label=A$aru.label[match(a,A$aru.name)],aru.serial=paste0("S4U",a),lat=45,longitude=-68,manid="",autoid.kp="",autoid.sb="",
 date=format(dt,"%Y-%m-%d"),time=format(dt,"%H:%M:%S"),call.datetime=format(dt,"%Y-%m-%d %H:%M:%S"),manid.sb=sample(c("EPFU","LANO","40kMyo"),n,TRUE),stringsAsFactors=FALSE)[keep,]
G<-do.call(rbind,lapply(1:3,function(i)data.frame(aru.name=A$aru.name[i],date=rep(seq(as.Date("2026-07-21")+c(0,0,2)[i],as.Date("2026-07-21")+c(6,4,6)[i],1),each=2),time=c("21:00:00","23:00:00"))))
pf<-batz.generate.pltfr_bat.calls(V,dir.load=O,save.auto=FALSE)
pf15<-batz.generate.pltfr_bat.calls(V,dir.load=O,save.auto=FALSE,groupby.interval="15 min")
st<-expand.grid(aru.name=A$aru.name,date=format(seq(as.Date("2026-07-20"),as.Date("2026-07-29"),1)),stringsAsFactors=FALSE)
d1<-as.Date(st$date); st<-data.frame(st,date.monitoringnight=st$date,sunregion="R",time.zone="America/New_York",sunregion.type="x",schedule1=NA,schedule2=NA,sunset=paste(d1,"20:20:00"),sunset.unix=0,sunrise=paste(d1,"04:50:00"),sunrise.unix=0,sunrise.monitoringnight=paste(d1+1,"04:51:00"),sunrise.monitoringnight.unix=0)
fs<-data.frame(plot=TRUE,plot.type="",plot.name="t",facet.header="sppid",facet.plot=TRUE,facet.set="AllDet;epfu;lano",myso=FALSE,all.detections=TRUE,`40khzmyo`=TRUE,facet.label_format="common_name",plot.set="",date.format="%b-%d",date.start="7/21/2026",date.end="7/27/2026",xaxe.interval=4,xaxe.title="Date",check.names=FALSE)
hs<-V; hs$species<-V$manid.sb; hs$community<-ifelse(V$aru.name=="C1","east","west")
fh<-data.frame(plot=TRUE,plot.type="heatmap_activity.site",plot.name="h",plot.species="EPFU",plot.set="",date.start="7/21/2026",date.end="7/27/2026",xaxe.title="Site",yaxe.title="Time",plot.group="")
cm<-data.frame(year="all",community=c("AL","BE","AL","GA"),species="EPFU",observation.count=c(20,30,10,60),sites_sampled=c(2,3,1,4),sites_detected=c(1,3,1,2),date.monitoringnight_sampled=c(10,15,5,20),date.monitoringnight_detected=c(5,10,5,10),project=c("South","South","North","North"))
fc<-data.frame(plot=TRUE,plot.type="bar_activity.community",plot.name="c",plot.species="EPFU",plot.set="South;North",xaxe.title="Year",yaxe.title="P",plot.group="project")
bd<-function(g) lapply(ggplot2::ggplot_build(g)$data,function(x) x[setdiff(names(x),c("group","PANEL","flipped_aes"))])

bar <- function(g, i = 1) ggplot2::ggplot_build(g)$data[[i]]
site <- function(..., d = pf) { f <- fs; f$plot.type <- "bar_activity.site"; f$facet.set <- "AllDet"; f$`40khzmyo` <- FALSE; a <- list(...); L <- a$sm.logs; a$sm.logs <- NULL
  for (h in names(a)) f[[h]] <- a[[h]]; q(batz.plot.bar_activity.site(d, aru.list = A, fig.list = f, sm.logs = L, suntimes = NULL, dir.save = O, save.auto = FALSE)) }
n25 <- as.Date("2026-07-25")
al <- pf[pf$species == "All Detections", ]; al$d <- as.Date(al$date, "%m/%d/%Y")
tot <- tapply(al$passes.total, format(al$d), sum)

## ---- bar_activity.site: the five options ----
x <- site(plot.pool = "separate"); ok(length(x$r$ggplots) == 3 && identical(vapply(x$r$ggplots, function(g) g$labels$title, ""), c(`1` = "t: Alpha Site", `2` = "t: Beta Site", `3` = "t: Cedar")), "separate: one plot per name, the name in the title")
x <- site(plot.pool = "stacked"); b <- bar(x$r$ggplots[[1]]); ok(isTRUE(all.equal(as.numeric(tapply(b$ymax, b$x, max)), as.numeric(tot))) && length(unique(b$fill)) == 3, "stacked: tops = the sum, a colour per name")
x2 <- site(plot.pool = "sum"); b <- bar(x2$r$ggplots[[1]]); ok(isTRUE(all.equal(b$ymax, as.numeric(tot))) && length(unique(b$fill)) == 1, "sum: the same tops, one colour")
x3 <- site(plot.pool = "mean"); b <- bar(x3$r$ggplots[[1]]); ok(isTRUE(all.equal(b$ymax, as.numeric(tot / tapply(al$aru.monitoringnights_count, format(al$d), sum)))), "mean: the sum / data's $aru.monitoringnights_count")
x <- site(plot.pool = ""); b <- bar(x$r$ggplots[[1]]); w <- unique(round(b$xmax - b$xmin, 8))
ok(length(w) == 1 && isTRUE(all.equal(w, round(1 / 3.25, 8))) && x$r$plots[[1]]$bar.places == 3, "blank = dodge: 3 places, bars of 1 / 3.25 night (1/4-bar spacer)")
c1 <- b[b$fill == b$fill[which.max(b$x)], ]; ok(length(unique(round(b$x %% 1, 6))) == 3 && !any(abs(b$x - (as.numeric(n25) + 1 / 3.25)) < 1e-6), "a name with no bar that night keeps its place blank")
x <- site(plot.set = "B1; A1"); ok(identical(x$r$plots[[1]]$group.levels, c("B1", "A1")), "names drawn in the order of $plot.set")
## names never out together share a place
A2 <- A; A2$date.start <- c("7/21/2026", "7/24/2026", "7/26/2026"); A2$date.end <- c("7/24/2026", "7/26/2026", "7/28/2026")
d2 <- pf[(pf$aru.name == "A1" & al$d[1] <= as.Date(pf$date, "%m/%d/%Y") & as.Date(pf$date, "%m/%d/%Y") < as.Date("2026-07-24")) |
         (pf$aru.name == "B1" & as.Date(pf$date, "%m/%d/%Y") >= as.Date("2026-07-24") & as.Date(pf$date, "%m/%d/%Y") < as.Date("2026-07-26")) |
         (pf$aru.name == "C1" & as.Date(pf$date, "%m/%d/%Y") >= as.Date("2026-07-26")), ]
f <- fs; f$plot.type <- "bar_activity.site"; r <- q(batz.plot.bar_activity.site(d2, aru.list = A2, fig.list = f, suntimes = NULL, dir.save = O, save.auto = FALSE))$r
ok(r$plots[[1]]$bar.places == 1, "ARUs moved from site to site keep full-width bars")

## ---- stacked on a log axis, 40kHzMyo, old values, wrong value ----
x <- site(plot.pool = "stacked", yaxe.trans = "log10"); ok(grepl("regular Y axis", x$out) && max(bar(x$r$ggplots[[1]])$ymax) == max(tot), "stacked + log10: regular axis, NOTE")
x <- site(plot.pool = "stacked", `40khzmyo` = TRUE); ok(max(bar(x$r$ggplots[[1]], 2)$ymax) <= max(tot), "stacked: 40kHzMyo drawn from 0")
x <- site(pool = TRUE); ok(grepl("old header $pool - used as $plot.pool", x$out, fixed = TRUE) && isTRUE(all.equal(bar(x$r$ggplots[[1]])$ymax, as.numeric(tot))), "old $pool = TRUE: sum, WARNING")
x <- site(plot.pool = "pile"); ok(grepl("ERROR: fig.list row 't': $plot.pool = \"pile\" is not an option", x$out, fixed = TRUE) && !length(x$r$ggplots), "unknown value: ERROR, row not plotted")

## ---- names ----
x <- site(plot.set = "Alpha Site; Nowhere"); ok(grepl("name(s) not found in data: Nowhere", x$out, fixed = TRUE) && length(x$r$ggplots) == 1, "a name not in data: NOTE, the others plotted")
x <- site(plot.set = "A1 B1"); ok(grepl("Separate names with", x$out) && length(unique(x$r$plots[[1]]$pd$group.val)) == 2, "old list with spaces: read, WARNING")
x <- site(plot.set = "alpha site"); ok(identical(unique(x$r$plots[[1]]$pd$group.val), "Alpha Site"), "a name with a space is one name, any case")
x <- site(plot.set = "A1"); ok(nrow(x$r$plots[[1]]$pd) == 7 && identical(unique(x$r$plots[[1]]$pd$group.val), "A1"), "an $aru.name plots what that ARU recorded")

## ---- monitoring nights: data's count, sm.logs, breaks ----
m <- function(r, d = n25) { p <- r$plots[[1]]$pd; p$observation.count[p$date.parsed == d] }
s25 <- as.numeric(tot[format(n25)])
ok(isTRUE(all.equal(m(x3$r), s25 / 2)), "7/25 without sm.logs: 2 ARUs with a record")
x <- site(plot.pool = "mean", sm.logs = list(SM4 = G)); ok(isTRUE(all.equal(m(x$r), s25 / 3)), "7/25 with sm.logs: 3 ARUs ran")
pf0 <- pf[setdiff(names(pf), "aru.monitoringnights_count")]; x <- site(plot.pool = "mean", d = pf0); ok(grepl("no $aru.monitoringnights_count and no sm.logs", x$out, fixed = TRUE) && isTRUE(all.equal(m(x$r), s25 / 2)), "no count in data: ARUs with a record, NOTE")
pf1 <- pf; pf1$monitoring.night_count <- 10; pf1$aru.monitoringnights_count <- NULL; x <- site(plot.pool = "mean", d = pf1); ok(isTRUE(all.equal(m(x$r), s25 / 20)), "$monitoring.night_count of data is used")
lp <- q(batz.generate.pltfr_bat.calls(V, sm.logs = G, dir.load = O, save.auto = FALSE)); pl <- lp$r
z <- pl[pl$aru.name == "C1" & pl$date == "07/25/2026", ]; ok(nrow(z) == 1 && z$passes.total == 0 && z$aru.monitoringnights_count == 1 && z$aru.detected_count == 0 && z$species == "All Detections", "pltfr_bat.calls + sm.logs: a 0 row for the night C1 ran without a bat")
ok(isTRUE(all.equal(sum(pl$passes.total), sum(pf$passes.total))), "pltfr_bat.calls + sm.logs: passes unchanged")
x <- site(plot.pool = "mean", d = pl); ok(isTRUE(all.equal(m(x$r), s25 / 3)), "that frame gives the right mean without sm.logs in the plot")
wk <- q(batz.generate.pltfr_bat.calls(V, sm.logs = G, dir.load = O, save.auto = FALSE, groupby.interval = "1 week", groupby.datestart = "2026-07-21"))
if (is.data.frame(wk$r)) ok(sum(unique(wk$r[c("aru.label", "date", "aru.monitoringnights_count")])$aru.monitoringnights_count) == nrow(unique(G[c("aru.name", "date")])), "weeks: every night of every ARU counted once")
G2 <- G[G$date != as.Date("2026-07-24"), ]; x <- site(plot.pool = "sum", sm.logs = G2); lb <- x$r$plots[[1]]$log.breaks
ok(identical(format(c(lb$start, lb$end)), c("2026-07-24", "2026-07-24")) && inherits(x$r$ggplots[[1]]$layers[[1]]$geom, "GeomRect"), "sm.logs: a night no ARU ran is shaded as a break")
x <- site(plot.pool = "sum", sm.logs = G2, break.start = "7/22/2026", break.end = "7/22/2026"); ok(nrow(x$r$ggplots[[1]]$layers[[1]]$data) == 1 && x$r$ggplots[[1]]$layers[[1]]$data$xmin == as.Date("2026-07-21") + 0.5, "$break.start / $break.end win over sm.logs")

## ---- dates ----
x <- site(date.start = "", date.end = ""); ok(x$r$plots[[1]]$date.start == as.Date("2026-07-21"), "blank dates: first and last night in data")
x <- site(date.start = "7/21/2026; 7/26/2026", date.end = "7/22/2026; 7/27/2026"); b <- bar(x$r$ggplots[[1]]); ok(length(unique(round(b$x))) == 4 && max(b$xmax) < 4.6, "date windows: only those nights, side by side, dodged")
x <- site(xaxe.interval = "2 day"); ok(identical(as.numeric(diff(stats::na.omit(ggplot2::ggplot_build(x$r$ggplots[[1]])$layout$panel_params[[1]]$x$breaks))), c(2, 2, 2)), "$xaxe.interval = \"2 day\"")

## ---- the other plot functions: what they draw, and the ERROR for what they can't ----
fl <- function(...) { f <- fs; f$plot.type <- "barfloat_detect.1st.last"; f$facet.set <- "AllDet"; f$`40khzmyo` <- FALSE; a <- list(...); for (h in names(a)) f[[h]] <- a[[h]]; q(batz.plot.barfloat_detect.1st.last(pf, st, f, dir.save = O, save.auto = FALSE)) }
x <- fl(); b <- bar(x$r$ggplots[[1]], 4); ok(length(unique(b$fill)) == 3 && isTRUE(all.equal(unique(round(b$xmax - b$xmin, 6)), round(1 / 3.25, 6))), "first / last, dodge: a floating bar per name")
ok(length(fl(plot.pool = "separate")$r$ggplots) == 3, "first / last, separate: 3 plots")
for (v in c("stacked", "sum", "mean")) { x <- fl(plot.pool = v); ok(grepl(sprintf("ERROR: fig.list row 't': $plot.pool = \"%s\" can't be used with barfloat_detect.1st.last", v), x$out, fixed = TRUE) && !length(x$r$ggplots), paste("first / last,", v, "- ERROR, not plotted")) }
hsp <- function(...) { L <- list(...)$sm.logs; f <- fs; f$plot.type <- "heatmap_activity.species"; f$facet.set <- "AllDet"; f$`40khzmyo` <- FALSE; a <- list(...); a$sm.logs <- NULL; for (h in names(a)) f[[h]] <- a[[h]]; q(batz.plot.heatmap_activity.species(pf15, f, sm.logs = L, dir.save = O, save.auto = FALSE)) }
x <- hsp(); ok(identical(levels(x$r$plots[[1]]$data$facet), c("Alpha Site", "Beta Site", "Cedar")), "species heatmap, dodge: a panel per name")
x <- hsp(facet.set = "AllDet;epfu"); ok(length(levels(x$r$plots[[1]]$data$facet)) == 6, "species heatmap, dodge with 2 species: a panel per name and species")
ok(length(hsp(plot.pool = "separate")$r$plots) == 3, "species heatmap, separate: 3 plots")
s <- hsp(plot.pool = "sum")$r$data; me <- hsp(plot.pool = "mean", sm.logs = G)$r$data; ns <- table(G$date) / 2
ok(sum(s$observation.count) == sum(tot) && isTRUE(all.equal(as.numeric(tapply(me$observation.count, format(me$date), sum)), as.numeric(tapply(s$observation.count, format(s$date), sum)) / as.numeric(ns))), "species heatmap, sum / mean")
x <- hsp(plot.pool = "stacked"); ok(grepl("can't be used with heatmap_activity.species. Stacking needs bars", x$out, fixed = TRUE) && !length(x$r$plots), "species heatmap, stacked - ERROR")
hst <- function(...) { L <- list(...)$sm.logs; f <- fh; a <- list(...); a$sm.logs <- NULL; for (h in names(a)) f[[h]] <- a[[h]]; q(batz.plot.heatmap_activity.site(hs, f, sm.logs = L, dir.save = O, save.auto = FALSE)) }
x <- hst(plot.set = "C1; A1"); ok(identical(x$r$plots[[1]]$sites$aru.name, c("C1", "A1")), "site heatmap, dodge: a column per name, in $plot.set order")
x <- hst(plot.pool = "mean", sm.logs = G); ok(identical(x$r$plots[[1]]$sites$aru.name, "Mean") && x$r$plots[[1]]$sites$nights == nrow(G) / 2, "site heatmap, mean: one column over every monitoring night")
ok(length(hst(plot.group = "community", plot.pool = "separate")$r$ggplots) == 2 && !length(hst(plot.pool = "stacked")$r$ggplots), "site heatmap: separate 2 plots; stacked - ERROR")
x <- hst(plot.group = "community", plot.set = "west;east", facet.label = "west=West block"); ok(identical(levels(x$r$ggplots[[1]]$data$group.lab), c("West block", "east")), "site heatmap: $facet.label names the blocks")
com <- function(...) { f <- fc; a <- list(...); for (h in names(a)) f[[h]] <- a[[h]]; q(batz.plot.bar_activity.community(cm, f, dir.save = O, save.auto = FALSE)) }
ok(length(com()$r$plots[[1]]$bars$community) == 4 && length(com(plot.pool = "separate")$r$ggplots) == 2, "community: dodge a panel per name; separate 2 plots")
b <- com(plot.pool = "mean")$r$plots[[1]]$bars; ok(nrow(b) == 3 && isTRUE(all.equal(b$passes.per.night[b$community == "AL"], 30 / 15)), "community, mean: names added, divided by their nights")
ok(com(plot.pool = "sum", plot.group = "", plot.set = "AL;GA")$r$plots[[1]]$bars$passes.per.night == 90 && grepl("log axis", com(plot.pool = "stacked")$out), "community: sum in one bar; stacked - ERROR")
x <- com(group.labels = "South=Kajiado"); ok(grepl("old header $group.labels - used as $facet.label", x$out, fixed = TRUE) && "Kajiado" %in% levels(x$r$ggplots[[1]]$data$panel), "old $group.labels read as $facet.label")
W <- expand.grid(h = 18:23, date.time = seq(as.Date("2026-07-21"), as.Date("2026-07-28"), 1)); W <- data.frame(aru.name = "A1;B1;C1", date.time = sprintf("%s %02d:00:00", W$date.time, W$h), temperature.c = 15 + W$h %% 5, precipitation.mm_interval = 0)
Al <- A; Al$sunregion <- "R"
bw <- function(...) { L <- list(...)$sm.logs; f <- data.frame(plot = TRUE, plot.type = "barline_meancalls.weather", plot.name = "w", plot.set = "", facet.set = "AllDet", `40khzmyo` = FALSE, check.names = FALSE); a <- list(...); a$sm.logs <- NULL; for (h in names(a)) f[[h]] <- a[[h]]
  q(batz.plot.barline_meancalls.weather(pf, Al, f, weather = W, sm.logs = L, dir.save = NULL)) }
top <- function(r) { d <- r$data[r$data$spp.id == "All Detections", ]; d }
x <- bw(); ok(length(x$r$plots) == 1 && length(unique(top(x$r)$group)) == 3, "mean calls + weather, dodge: a bar per name")
ok(length(bw(plot.pool = "separate")$r$plots) == 3, "mean calls + weather, separate: 3 plots")
bb <- function(x) { b <- ggplot2::ggplot_build(x$r$plots[[1]])$data[[1]]; as.numeric(tapply(b$ymax, round(b$x), max)) }
nn <- as.numeric(tapply(al$aru.monitoringnights_count, format(al$d), sum))
ok(isTRUE(all.equal(bb(bw(plot.pool = "mean")), as.numeric(tot) / nn)) && isTRUE(all.equal(bb(bw(plot.pool = "stacked")), as.numeric(tot))) && isTRUE(all.equal(bb(bw(plot.pool = "sum")), as.numeric(tot))), "mean calls + weather: mean, stacked, sum")
cat("plot.pool: all passed\n")
