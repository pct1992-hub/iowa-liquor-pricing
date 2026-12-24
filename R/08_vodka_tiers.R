# 08_vodka_tiers.R
# Are cheap vodkas more price-sensitive than premium ones?
# Run after 03_model_data.R. Writes data/processed/vodka_tiers.rds.

library(parallel)
source("R/model_functions.R")
N_BOOT <- 1000L

panel <- readRDS("data/processed/panel.rds")
d <- prepare(panel, "vodka")[ml > 50]          # minis are priced per sleeve
it <- d[, .(ppl = exp(mean(lp)) / ml[.N] * 1000, ml = ml[.N], dollars = sum(dollars),
            supplier = supplier[1]), by = item_no]

# Set before looking at results: within each size class, split at the price per
# liter that divides sales dollars in half. Big bottles cost less per liter, so
# one cutoff for all sizes would mostly compare big bottles with small ones.
it[, size := cut(ml, c(0, 375, 750, 1000, Inf), labels = c("to 375", "750", "1000", "1750"))]
setorder(it, size, ppl)
it[, premium := as.integer(cumsum(dollars) / sum(dollars) > 0.5), by = size]
cutoff_all <- it[order(ppl)][cumsum(dollars) / sum(dollars) > 0.5, min(ppl)]
it[, `:=`(premium_all = as.integer(ppl >= cutoff_all), lppl = log(ppl) - weighted.mean(log(ppl), dollars))]
d[it, on = "item_no", `:=`(premium = i.premium, premium_all = i.premium_all, lppl = i.lppl, size = i.size)]
nm <- unique(as.data.table(readRDS("data/processed/slice.rds"))[
  spirit_group == "vodka", .(item_no, name = im_desc)], by = "item_no")
d[nm, on = "item_no", name := i.name]

# Separate elasticity for each tier: x is the cheap tier's, x:tier the difference
fit_tier <- function(d, tier = "premium") {
  d$tier <- d[[tier]]
  f <- lmer(log_bottles ~ x * tier + d_next + d_last1 + d_last2 + month_f + (1 + x || item_no),
            d, control = lmerControl(calc.derivs = FALSE, check.conv.singular = "ignore"))
  b <- fixef(f)
  e <- coef(f)$item_no
  w <- d[, .(dollars = sum(dollars), tier = tier[1]), by = item_no]
  w[, el := e[as.character(item_no), "x"] + b[["x:tier"]] * tier]
  c(cheap_typical = b[["x"]], premium_typical = b[["x"]] + b[["x:tier"]], difference = b[["x:tier"]],
    if (tier != "lppl") w[order(tier), setNames(.(weighted.mean(el, dollars)), "v"), by = tier][
      , setNames(v, c("cheap_weighted", "premium_weighted"))])
}
main <- fit_tier(d)

evidence <- d[, .(products = uniqueN(item_no), suppliers = uniqueN(supplier), dollars = sum(dollars),
                  low = quantile(price_filled / ml * 750, .1), high = quantile(price_filled / ml * 750, .9)), by = premium]
busy <- panel[item_no %in% d$item_no & lines >= 5][order(item_no, m)]
busy[, ch := price_median / shift(price_median) - 1, by = item_no]
busy[it, on = "item_no", premium := i.premium]
evidence <- merge(evidence, busy[abs(ch) > .02, .(changes = .N, changed = uniqueN(item_no)), by = premium], by = "premium")
top <- d[, .(v = sum(x^2)), by = .(premium, supplier)][order(-v), .(supplier = supplier[1], share = v[1] / sum(v)), by = premium]
evidence <- merge(evidence, top, by = "premium")

draw <- function(k) {
  set.seed(20261225 + k)
  b <- if (k <= N_BOOT) resample_suppliers(d) else resample_items(d)
  tryCatch(fit_tier(b), error = function(e) setNames(rep(NA_real_, 5), names(main)))
}
cl <- makeCluster(max(1, detectCores() - 4))
clusterExport(cl, c("d", "fit_tier", "N_BOOT", "main"))
invisible(clusterEvalQ(cl, { suppressMessages(source("R/model_functions.R")); setDTthreads(1) }))
dr <- as.data.table(do.call(rbind, parLapplyLB(cl, seq_len(2 * N_BOOT), draw, chunk.size = 10)))
stopCluster(cl)
dr[, method := rep(c("suppliers", "items"), each = N_BOOT)]
ci <- melt(dr, id.vars = "method")[, .(low = quantile(value, .025, na.rm = TRUE),
        high = quantile(value, .975, na.rm = TRUE), failed = sum(is.na(value))), by = .(method, variable)]

uv <- grepl("^UV ", d$name); ab <- grepl("ABSOLUT", d$name)
checks <- rbindlist(list(
  c(version = "Published split", as.list(main[1:3])),
  c(version = "One cutoff for all sizes", as.list(fit_tier(d, "premium_all")[1:3])),
  c(version = "Without UV", as.list(fit_tier(d[!uv])[1:3])),
  c(version = "Without Absolut", as.list(fit_tier(d[!ab])[1:3])),
  c(version = "Without UV and Absolut", as.list(fit_tier(d[!uv & !ab])[1:3])),
  c(version = "750 ml only", as.list(fit_tier(d[size == "750"])[1:3])),
  c(version = "1.75 L only", as.list(fit_tier(d[size == "1750"])[1:3])),
  c(version = "Months with 5+ invoice lines", as.list(fit_tier(prepare(panel[lines >= 5], "vodka")[
    d[, .(premium = premium[1]), by = item_no], on = "item_no", nomatch = NULL])[1:3]))))
slope <- fit_tier(d, "lppl")[["difference"]]
saveRDS(list(main = main, ci = ci, checks = checks, evidence = evidence, slope = slope, items = it),
        "data/processed/vodka_tiers.rds")
options(width = 170); r2 <- function(z) if (is.numeric(z)) round(z, 2) else z
print(round(main, 2)); print(ci[, lapply(.SD, r2)]); print(checks[, lapply(.SD, r2)]); print(evidence[, lapply(.SD, r2)])
cat("change in elasticity when price per liter doubles:", round(slope * log(2), 2), "\n")
