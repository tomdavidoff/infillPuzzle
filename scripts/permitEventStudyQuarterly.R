# permitEventStudyQuarterly.R
# Quarterly version of the figure in permitEventStudy.R (Figure eventStudyPpsf): permit-level LPM of duplex (vs single) on
# new-build permits on 33-ft 2018 SFD lots now R1-1, on application-quarter x tract log ppsf, tract and quarter FE,
# SEs clustered by tract. Same sample as the annual figure (S$pmAll, 2019 on, 2023 included).
# Reference: 2022Q4 (last full pre-announcement quarter). 2026Q3 is partial (data end Sep 2026).
# Writes text/eventStudyPpsfQuarterly.png, ~/DropboxExternal/dataProcessed/eventStudyPpsfQuarterly.csv
# Tom Davidoff 12/4/26

library(data.table)
library(fixest)
library(ggplot2)

S <- readRDS("~/DropboxExternal/dataProcessed/shareDiDPermits.rds")   # from permitShareDiD.R
d <- merge(S$pmAll, S$pT, by = "CTUID")[year(applied) >= 2019]
d[, `:=`(qtr = as.IDate(sprintf("%d-%02d-01", year(applied), 3L * quarter(applied) - 2L)))]
d[, qI := format(qtr)]
cat("permits:", nrow(d), " tracts:", uniqueN(d$CTUID), "\n")

m <- feols(dup ~ i(qI, ppsf, ref = "2022-10-01") | CTUID + qtr, d, cluster = ~CTUID)
print(coeftable(m))
pre <- grep("qI::(2019|2020|2021|2022)", names(coef(m)), value = TRUE)
w <- wald(m, keep = paste0("^(", paste(gsub("([:.])", "\\\\\\1", pre), collapse = "|"), ")$"), print = FALSE)
cat(sprintf("joint pre-period (2019Q1-2022Q3) test F = %.2f, p = %.3f (%d restrictions)\n", w$stat, w$p, w$df1))

es <- data.table(qtr = as.IDate(sub("^qI::(.+):ppsf$", "\\1", names(coef(m)))), b = coef(m), se = se(m))
es <- merge(es, d[, .N, by = qtr], by = "qtr")
ref <- d[qtr == as.IDate("2022-10-01"), .(b = 0, se = NA_real_, N = .N), by = qtr]
es <- rbind(es, ref)[order(qtr)][, `:=`(mid = qtr + 45L, isRef = is.na(se))]
print(es)
fwrite(es, "~/DropboxExternal/dataProcessed/eventStudyPpsfQuarterly.csv")

p <- ggplot(es, aes(mid, b)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_vline(xintercept = as.IDate(c("2023-01-01", "2023-10-17")), linetype = 2, colour = "grey40") +
  annotate("text", x = as.IDate(c("2023-01-01", "2023-10-17")), y = Inf, label = c("Jan 2023 ", " R1-1 in force"),
           hjust = c(1, 0), vjust = 1.5, size = 3, colour = "grey30") +
  geom_errorbar(data = es[!(isRef)], aes(ymin = b - 1.96 * se, ymax = b + 1.96 * se), width = 25, colour = "grey35") +
  geom_point(aes(shape = isRef), size = 2) +
  geom_text(aes(y = -Inf, label = N), vjust = -0.6, size = 2.3, colour = "grey30") +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
  scale_x_date(breaks = as.Date(paste0(2019:2026, "-07-01")), labels = 2019:2026, minor_breaks = as.Date(paste0(2019:2027, "-01-01"))) +
  labs(x = "Permit application quarter (numbers: permits per quarter)",
       y = "Coefficient on tract log ppsf (reference: 2022Q4, open circle)") +
  theme_bw(base_size = 10) + theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_line(colour = "grey85"), panel.grid.minor.y = element_blank())
ggsave("../text/eventStudyPpsfQuarterly.png", p, width = 7.5, height = 4.8, dpi = 300)
