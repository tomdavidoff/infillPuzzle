# permitShareMonthly33.R
# Quarterly single / (single + duplex) share of new-build permits on 33-ft 2018 SFD lots now R1-1, by side (West/East of Ontario St),
# applications 2019Q1 - 2025Q4. Sample rules as permitShareDiD.R::buildSample (cutoff A, latest permit per lot x era),
# multiplexes excluded from the ratio.
# Vertical lines: R1-1 announcement (Jan 2023) and R1-1 in force (2023-10-17).
# Writes text/permitShareMonthly33.png. Tom Davidoff 12/4/26

library(data.table)
library(ggplot2)

D_REFORM <- as.IDate("2018-09-18")
R1_ANN   <- as.IDate("2023-01-15")
R1_START <- as.IDate("2023-10-17")
FROM     <- as.IDate("2019-01-01"); TO <- as.IDate("2026-01-31")
ONT      <- -123.101
CUTOFFS  <- readRDS("~/DropboxExternal/dataProcessed/permitNewBuildCutoffs.rds")
lk <- readRDS("~/DropboxExternal/dataProcessed/permitLotLinks.rds")
stopifnot(!anyDuplicated(lk$permitnumber), all(lk$newBuild))

lk <- lk[(typeofwork == "New Building" | projectvalue >= CUTOFFS["A"]) & round(landWidth) == 33 & product %in% c("single", "duplex", "multiplex")]
lk <- lk[applied >= D_REFORM]
lk[, era := fifelse(applied < R1_START, "duplexEra", "r1Era")]
lk <- lk[order(rollStart, era, -issued)][, .SD[1], by = .(rollStart, era)]
lk <- lk[applied %between% c(FROM, TO)]
lk[, `:=`(side = fifelse(lotLon < ONT, "West", "East"), month = as.IDate(format(applied, "%Y-%m-01")))]
cat("permits:", nrow(lk), "\n"); print(lk[, .N, keyby = .(side, product, r1Era = applied >= R1_START)])

# quarterly single / (single + duplex), multiplex excluded; quarters 2019Q1-2025Q4 (Jan 2026 alone would be a partial quarter)
q <- lk[product != "multiplex" & applied < as.IDate("2026-01-01"),
        .(s = sum(product == "single"), n = .N), keyby = .(side, qtr = as.IDate(sprintf("%d-%02d-01", year(applied), 3L * quarter(applied) - 2L)))]
stopifnot(q[, .N, side]$N == 28)
q[, `:=`(share = s / n, mid = qtr + 45L)]
print(q[, .(minN = min(n), medN = median(n)), keyby = .(side, post = qtr >= R1_START)])

ggplot(q, aes(mid, share, colour = side)) +
  geom_vline(xintercept = c(R1_ANN, R1_START), colour = "grey40", linetype = c("dashed", "solid")) +
  geom_line() + geom_point(aes(size = n), alpha = 0.7) +
  annotate("text", x = c(R1_ANN, R1_START), y = 1.04, label = c("R1-1 announced", "R1-1 in force"), hjust = c(1.05, -0.05), size = 3) +
  scale_colour_manual(values = c(East = "#B33C00", West = "#004C80")) +
  scale_size_area(max_size = 4) + scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  coord_cartesian(ylim = c(0, 1.05)) + theme_bw() + theme(legend.position = "bottom") +
  labs(x = "application quarter", y = "single / (single + duplex)", colour = NULL, size = "permits",
       caption = "New-build permits on 33-ft lots (2018 roll) now zoned R1-1; latest permit per lot x era. Quarterly, 2019Q1-2025Q4; multiplexes excluded.")
ggsave("../text/permitShareMonthly33.png", width = 11, height = 5)
