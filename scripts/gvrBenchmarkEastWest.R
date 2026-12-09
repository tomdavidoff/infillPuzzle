# October MLS HPI benchmark price, single-family detached, Vancouver East vs West, 2012-2026.
# Inputs: "Single Family Detached" rows of GVR/REBGV October stats packages (typed from the PDFs).
#   2025, 2026: members.gvrealtors.ca/news/GVR-Stats-Package-October-YYYY.pdf
#   2017, 2018, 2019, 2021: realestatenorthshore.com mirrors of REBGV-Stats-Pkg-October-YYYY.pdf
# Years without a release are implied from a release's 1/3/5/10-year % change, using the
# shortest horizon available; benchmark = implied index x that release's $ per index point.

library(data.table)

rel <- fread(text = "
release,side,bench,idx,c1,c3,c5,c10
2017,East,1566700,346.3,3.3,64.4,86.2,145.3
2017,West,3626300,372.3,1.6,57.1,75.8,140.3
2018,East,1480700,327.3,-5.5,26.0,74.3,135.6
2018,West,3267800,335.5,-9.9,17.8,56.5,127.3
2019,East,1360500,302.6,-7.8,-10.1,42.8,104.6
2019,West,2912000,298.6,-10.7,-18.2,26.3,87.1
2021,East,1717400,378.3,13.9,16.9,19.4,106.4
2021,West,3450400,349.0,10.7,4.7,-2.3,51.4
2025,East,1749100,390.2,-7.5,2.0,17.6,44.4
2025,West,3246200,338.3,-3.6,1.0,6.7,10.7
2026,East,1610700,359.1,-8.3,-14.1,-5.6,12.5
2026,West,2899700,305.3,-9.0,-14.0,-12.8,-15.2")
stopifnot(nrow(rel) == 12, !anyDuplicated(rel[, .(release, side)]))

est <- rbind(
  rel[, .(year = release, side, release, h = 0L, idx, bench)],
  rbindlist(lapply(c(1L, 3L, 5L, 10L), function(k)
    rel[, .(year = release - k, side, release, h = k,
            idx = idx / (1 + get(paste0("c", k)) / 100))][, bench := idx * rel$bench / rel$idx])))
est <- est[year >= 2012]

alt <- est[, .(nEst = .N, spread = round(max(bench) / min(bench) - 1, 3)), by = .(year, side)]
print(alt[nEst > 1][order(-spread)])

bm <- est[order(year, side, h, -release)][, .SD[1], by = .(year, side)]
stopifnot(nrow(bm) == 2 * length(2012:2026), setequal(bm$year, 2012:2026))
w <- dcast(bm, year ~ side, value.var = c("bench", "h", "release"))
w[, ratioWE := bench_West / bench_East]
print(w[, .(year, East = round(bench_East, -2), West = round(bench_West, -2),
            ratioWE = round(ratioWE, 3), release_East, h_East)])

png("text/gvrBenchmarkEastWest.png", width = 1100, height = 700, res = 130)
par(mar = c(3, 4.5, 1, 1))
cols <- c(East = "#e31a1c", West = "#1f78b4")
matplot(w$year, w[, .(bench_East, bench_West)] / 1e6, type = "l", lty = 1, lwd = 2.5, col = cols,
        xlab = "", ylab = "October benchmark price ($ million)", ylim = c(0, 4), las = 1, bty = "l")
for (s in names(cols)) {
  pub <- w[get(paste0("h_", s)) == 0]
  points(pub$year, pub[[paste0("bench_", s)]] / 1e6, pch = 19, col = cols[s])
  points(w$year, w[[paste0("bench_", s)]] / 1e6, pch = 1, col = cols[s])
}
legend("bottomright", c("Vancouver West", "Vancouver East", "published", "implied from % change"),
       col = c(cols["West"], cols["East"], "grey30", "grey30"), lty = c(1, 1, NA, NA),
       pch = c(NA, NA, 19, 1), lwd = 2.5, bty = "n")
dev.off()

png("text/gvrBenchmarkEastWestRatio.png", width = 1100, height = 700, res = 130)
par(mar = c(3, 4.5, 1, 1))
pubR <- w$h_East == 0 & w$h_West == 0
plot(w$year, w$ratioWE, type = "l", lwd = 2.5, col = "grey20", xlab = "",
     ylab = "West / East October benchmark price", ylim = c(1, 2.6), las = 1, bty = "l")
points(w$year, w$ratioWE, pch = ifelse(pubR, 19, 1), col = "grey20")
legend("bottomleft", c("both published", "implied from % change"), pch = c(19, 1),
       col = "grey20", bty = "n")
dev.off()
