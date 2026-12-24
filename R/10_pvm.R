# 10_pvm.R
# Split each group's yearly change in sales dollars into price, volume, mix and
# turnover (dashboard/data_layouts.md). Run after 02_build_slice.R.

library(data.table)
s <- as.data.table(readRDS("data/processed/slice.rds"))[exact_duplicate == FALSE]
# Net of returns, gift packs included, because this explains total sales
y <- s[, .(q = sum(sales_bottles), d = sum(sales_dollars)),
       by = .(spirit_group, item_no, year = year(ordered_on))]

pvm <- rbindlist(lapply(2023:2024, function(a) {
  w <- merge(y[year == a, .(spirit_group, item_no, q0 = q, d0 = d)],
             y[year == a + 1, .(spirit_group, item_no, q1 = q, d1 = d)],
             by = c("spirit_group", "item_no"), all = TRUE)
  for (v in c("q0", "d0", "q1", "d1")) set(w, which(is.na(w[[v]])), v, 0)
  w[, both := q0 > 0 & q1 > 0 & d0 > 0 & d1 > 0]
  w[, {
    k <- both; p0 <- d0[k] / q0[k]; p1 <- d1[k] / q1[k]
    avg0 <- sum(d0[k]) / sum(q0[k])
    volume <- (sum(q1[k]) - sum(q0[k])) * avg0           # all products at last year's average price
    .(year_from = a, year_to = a + 1L, dollars_from = sum(d0), dollars_to = sum(d1),
      price_effect = sum((p1 - p0) * q1[k]),
      volume_effect = volume,
      mix_effect = sum((q1[k] - q0[k]) * p0) - volume,
      turnover_effect = sum(d1[!k]) - sum(d0[!k]),
      share_both = sum(d1[k]) / sum(d1))
  }, by = spirit_group]
}))
stopifnot(pvm[, max(abs(price_effect + volume_effect + mix_effect + turnover_effect -
                          (dollars_to - dollars_from)))] < 0.01,
          nrow(pvm) == 8,
          abs(sum(pvm[year_from == 2023, dollars_from]) - s[year(ordered_on) == 2023, sum(sales_dollars)]) < 0.01)
fwrite(pvm[, !"share_both"], "data/processed/pvm.csv")
options(width = 180)
print(pvm[, lapply(.SD, function(z) if (is.numeric(z) && max(z) > 3000) round(z / 1000) else if (is.double(z)) round(z, 2) else z)])
tr <- s[cents_missing == TRUE, .(low = sum(sales_dollars), lines = .N)]
cat("Nov-Dec 2025: at most $1 a line lost, so up to", tr$lines, "of", round(tr$low), "dollars =", round(tr$lines / tr$low, 4), "\n")
