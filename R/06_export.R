# 06_export.R
# Write elasticities.csv and baseline.csv for Power BI (dashboard/data_layouts.md).
# Run after 04_bootstrap.R and 05_checks.R.

source("R/panel_functions.R")
source("R/model_functions.R")

panel  <- readRDS("data/processed/panel.rds")
fits   <- readRDS("data/processed/fits.rds")
boot   <- readRDS("data/processed/bootstrap.rds")
checks <- readRDS("data/processed/checks.rds")
N_BOOT <- max(boot$jobs$rep)
PUBLISHED <- "planned"     # the approved model; "trend" is reported as a check

# ---- Bootstrap intervals --------------------------------------------------
ok <- vapply(boot$draws, `[[`, logical(1), "ok")
jobs <- copy(boot$jobs)[, ok := ok]
jobs[ok == TRUE, c("lasting", "same_month") :=
       as.data.table(do.call(rbind, lapply(boot$draws[ok], `[[`, "group")))]
q <- function(z, p) unname(quantile(z, p, na.rm = TRUE))
by_method <- jobs[, .(refits = .N, succeeded = sum(ok),
                      low = q(lasting, .025), high = q(lasting, .975),
                      same_low = q(same_month, .025), same_high = q(same_month, .975)),
                  by = .(group, version, method)]
# Publish the widest of the three
wider <- by_method[, .SD[which.max(high - low)], by = .(group, version)]
wider[by_method[, .(s = min(succeeded)), by = .(group, version)],
      on = .(group, version), n_boot := i.s]

keep <- jobs[, which(ok & version == PUBLISHED & method == "months")]
item_draws <- rbindlist(lapply(keep, function(k)
  boot$draws[[k]]$items[, group := boot$jobs$group[k]]))
item_ci <- item_draws[, .(low = q(elasticity, .025), high = q(elasticity, .975),
                          n_boot = .N), by = .(group, item_no)]

# ---- Price changes behind each estimate -----------------------------------
# Months with at least 5 invoice lines, using the median price paid, as in the
# modeling plan. An average would split a mid-month change into two.
busy <- panel[lines >= 5][order(item_no, m)]
busy[, change := price_median / shift(price_median) - 1, by = item_no]
changes <- busy[abs(change) > 0.02]
item_changes <- changes[, .(n_price_changes = .N, price_change_min = min(change),
                            price_change_max = max(change)), by = item_no]
months_sold <- busy[, .(months = .N), by = item_no]

# ---- Assemble -------------------------------------------------------------
start <- as.Date("2023-01-01"); end <- as.Date("2025-10-31")
items <- groups <- list()
for (g in GROUPS) {
  d <- prepare(panel, g); f <- fits[[paste(g, PUBLISHED)]]
  e <- item_elasticities(f)
  it <- merge(e, d[, .(n_obs = .N), by = item_no], by = "item_no")
  it <- merge(it, item_ci[group == g, .(item_no, elasticity_low = low,
                                        elasticity_high = high, n_boot)], by = "item_no")
  it <- merge(it, item_changes, by = "item_no", all.x = TRUE)
  it <- merge(it, months_sold, by = "item_no", all.x = TRUE)
  it[is.na(months), months := 0L]
  it <- merge(it, checks$items[group == g & ok == TRUE, .(item_no, elasticity_unpooled = unpooled)],
              by = "item_no", all.x = TRUE)
  it[is.na(n_price_changes), n_price_changes := 0L]
  it[n_price_changes == 0, elasticity_unpooled := NA]
  it[, `:=`(level = "item", spirit_group = g, n_items = 1L,
            is_reliable = n_price_changes >= 3 & months >= 24 & n_boot >= 0.95 * N_BOOT)]
  items[[g]] <- it

  ci <- wider[group == g & version == PUBLISHED]
  ch <- changes[item_no %in% d$item_no]
  groups[[g]] <- data.table(
    level = "group", spirit_group = g, item_no = NA_character_,
    elasticity = group_result(d, f)[["lasting"]],
    elasticity_low = ci$low, elasticity_high = ci$high, elasticity_unpooled = NA_real_,
    n_obs = nrow(d), n_items = uniqueN(d$item_no), n_price_changes = nrow(ch),
    price_change_min = min(ch$change), price_change_max = max(ch$change),
    price_change_p05 = q(ch$change, .05), price_change_p95 = q(ch$change, .95),
    n_boot = ci$n_boot,
    is_reliable = uniqueN(ch$item_no) >= 30 & ci$n_boot >= 0.95 * N_BOOT)
}
el <- rbindlist(c(groups, items), fill = TRUE)

# Second gate, on top of the approved evidence rule. A group's elasticity is
# offered in the simulator only if (a) knowing the price improves predictions of
# held-out months for products whose price moved, in both model versions, and
# (b) the estimate keeps one sign in every version of the data and model.
gate <- merge(
  checks$holdout[moved == TRUE, .(predicts = all(with_price < no_price)), by = group],
  checks$versions[, .(one_sign = uniqueN(sign(lasting)) == 1), by = group])
el[gate, on = c(spirit_group = "group"), in_simulator := is_reliable & i.predicts & i.one_sign]
el[, `:=`(period_start = start, period_end = end)]

cols <- c("level", "spirit_group", "item_no", "elasticity", "elasticity_low",
          "elasticity_high", "elasticity_unpooled", "n_obs", "n_items",
          "n_price_changes", "price_change_min", "price_change_max",
          "price_change_p05", "price_change_p95", "n_boot", "period_start",
          "period_end", "is_reliable", "in_simulator")
el <- el[, ..cols]
flag <- c("is_reliable", "in_simulator")
el[, (flag) := lapply(.SD, function(z) ifelse(z, "TRUE", "FALSE")), .SDcols = flag]
fwrite(el, "data/processed/elasticities.csv", na = "")
saveRDS(list(by_method = by_method, wider = wider, gate = gate),
        "data/processed/intervals.rds")

# ---- Baseline -------------------------------------------------------------
s <- as.data.table(readRDS("data/processed/slice.rds"))
s <- s[!is_gift_pack & !exact_duplicate &
         ordered_on >= as.Date("2024-11-01") & ordered_on <= as.Date("2025-10-31")]
s[, published := !is.na(state_bottle_cost)]
# Unit price, not line dollars, so returns carry the right sign through bottles
s[, cost := sales_bottles * fifelse(published, state_bottle_cost,
                                    sales_dollars / sales_bottles / 1.5)]
# Sizes of one product share a name, so add the size to tell them apart
size_label <- function(ml) ifelse(ml >= 1000, paste(ml / 1000, "L"), paste(ml, "ml"))
base <- s[, .(item_name = paste0(im_desc[.N], ", ", size_label(bottle_volume_ml[.N])), baseline_bottles = sum(sales_bottles),
              sales_dollars = sum(sales_dollars), cost_dollars = sum(cost),
              cost_published_share = sum(abs(sales_dollars)[published]) / sum(abs(sales_dollars))),
          by = .(spirit_group, item_no)]
dropped <- base[baseline_bottles <= 0]
base <- base[baseline_bottles > 0]
base[, `:=`(margin_dollars = sales_dollars - cost_dollars,
            avg_price = sales_dollars / baseline_bottles,
            avg_cost = cost_dollars / baseline_bottles,
            period_start = as.Date("2024-11-01"), period_end = as.Date("2025-10-31"))]
setcolorder(base, c("spirit_group", "item_no", "item_name", "baseline_bottles",
                    "sales_dollars", "cost_dollars", "margin_dollars", "avg_price",
                    "avg_cost", "cost_published_share", "period_start", "period_end"))
fwrite(base[order(spirit_group, -sales_dollars)], "data/processed/baseline.csv")

# ---- Verify ---------------------------------------------------------------
stopifnot(
  !anyDuplicated(el[level == "item", item_no]), !anyDuplicated(base$item_no),
  all(el$elasticity_low <= el$elasticity_high), !anyNA(el$elasticity_low),
  el[level == "group", .N] == 4,
  isTRUE(all.equal(sum(base$sales_dollars) + sum(dropped$sales_dollars),
                   sum(s$sales_dollars))),
  all(base$cost_dollars > 0), !anyNA(base))
options(width = 200)
r2 <- function(z) if (is.numeric(z)) round(z, 2) else z
print(by_method[, lapply(.SD, r2)]); print(gate)
print(el[level == "group"][, lapply(.SD, r2)])
print(el[level == "item", .(items = .N, reliable = sum(is_reliable == "TRUE"),
                            in_simulator = sum(in_simulator == "TRUE")), by = spirit_group])
print(base[, .(products = .N, sales = round(sum(sales_dollars)), markup = round(sum(sales_dollars) / sum(cost_dollars), 4),
               published = round(weighted.mean(cost_published_share, sales_dollars), 2)), by = spirit_group])
cat("left out, no net bottles:", nrow(dropped), " dollars", sum(dropped$sales_dollars), "\n")
