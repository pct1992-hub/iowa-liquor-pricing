# 07_promotions.R
# Promotion lift: find temporary price cuts, estimate the change in orders
# before, during and after, bootstrap the intervals and run checks.
# Run after 03_model_data.R. Writes promo_lift.csv and promotions.rds.

library(parallel)
source("R/panel_functions.R")
source("R/promo_functions.R")
N_BOOT <- 1000L
GROUPS <- c("whiskey", "flavored whiskey and liqueur", "vodka", "tequila")

all_rows <- usable_rows(as.data.table(readRDS("data/processed/slice.rds")))
panel  <- readRDS("data/processed/panel.rds")
promos <- find_promotions(panel)
bulk   <- flag_bulk(all_rows)
rows   <- all_rows[!bulk, on = .(item_no, m, store_no)]

counts <- promos[, .(n_promotions = .N, products = uniqueN(item_no),
                     suppliers = uniqueN(supplier), top_supplier_share = max(table(supplier)) / .N,
                     typical_discount = median(discount)), by = spirit_group]
fitted <- counts[n_promotions >= 5, spirit_group]
weekly <- lapply(setNames(nm = fitted), function(g) make_weekly(rows, promos, panel, g))
est    <- sapply(weekly, function(d) promo_effects(d, fit_promo(d)))

# ---- Bootstrap: whole products, and blocks of three months ----------------
jobs <- CJ(rep = seq_len(N_BOOT), group = fitted, method = c("items", "months"), sorted = FALSE)
refit <- function(k) {
  set.seed(20261224 + k)
  j <- jobs[k]; d <- weekly[[j$group]]
  if (j$method == "items") {
    pick <- data.table(item_no = sample(unique(d$item_no), replace = TRUE))[, copy := .I]
    b <- d[pick, on = "item_no", allow.cartesian = TRUE][, item_no := paste(item_no, copy)]
  } else {
    ms <- sort(unique(d$m)); st <- sample(ms[seq_len(length(ms) - 2)], ceiling(length(ms) / 3), TRUE)
    b <- d[data.table(m = as.vector(outer(0:2, st, `+`))), on = "m", allow.cartesian = TRUE]
  }
  tryCatch({
    f <- fit_promo(b); r <- promo_effects(b, f)
    if (f@optinfo$conv$opt != 0 || !all(is.finite(r))) r[] <- NA
    r
  }, error = function(e) setNames(rep(NA_real_, 4), c("pre_change", "lift", "post_dip", "net_lift")))
}
cl <- makeCluster(max(1, detectCores() - 4))
clusterExport(cl, c("jobs", "weekly"))
invisible(clusterEvalQ(cl, { suppressMessages(source("R/promo_functions.R")); setDTthreads(1) }))
draws <- cbind(jobs, do.call(rbind, parLapplyLB(cl, seq_len(nrow(jobs)), refit, chunk.size = 8)))

# ---- Checks ---------------------------------------------------------------
v <- weekly$vodka
variants <- list(
  "Published" = v,
  "With bulk orders left in" = make_weekly(all_rows, promos, panel, "vodka"),
  "Eight weeks after instead of four" = make_weekly(rows, promos, panel, "vodka", after = 8L),
  "Through November 2024 only" = v[m <= 23],
  "Cuts of 10% or more only" = make_weekly(rows, find_promotions(panel, 0.10), panel, "vodka"))
sup <- unique(panel[, .(item_no, supplier)])
v2 <- merge(v, sup, by = "item_no")
variants[["Phillips products only"]] <- v2[grepl("PHILLIPS", supplier)]
variants[["Other suppliers only"]]   <- v2[!grepl("PHILLIPS", supplier)]
clusterExport(cl, "variants")
checks <- parLapplyLB(cl, names(variants), function(k) {
  d <- variants[[k]]
  data.table(version = k, products = uniqueN(d$item_no), t(promo_effects(d, fit_promo(d)))) })
checks <- rbindlist(checks)
stopCluster(cl)

# Week-by-week profile around one-month vodka cuts, against expected orders
f <- fit_promo(v); b <- fixef(f)
own <- coef(f)$item_no[as.character(v$item_no), "during"]
v[, expected := exp(predict(f, v) - b[["pre"]] * pre - own * during - b[["post"]] * post)]
ev <- promos[spirit_group == "vodka" & months == 1, .(item_no, s = (start - 1L) * 4L)]
profile <- v[ev, on = "item_no", allow.cartesian = TRUE][, k := w - s][k >= -4 & k <= 7][
  , .(ratio = sum(bottles) / sum(expected), promotions = uniqueN(paste(item_no, s))), by = k][order(k)]

# ---- Export ---------------------------------------------------------------
q <- function(z, p) unname(quantile(z, p, na.rm = TRUE))
vars <- c("pre_change", "lift", "post_dip", "net_lift")
long <- melt(draws, id.vars = c("group", "method"), measure.vars = vars)
ci <- long[, .(low = q(value, .025), high = q(value, .975), ok = sum(!is.na(value))),
           by = .(group, method, variable)]
wide <- ci[, .SD[which.max(high - low)], by = .(group, variable)]      # the wider one
out <- data.table(spirit_group = GROUPS)
out[counts, on = "spirit_group", `:=`(n_promotions = i.n_promotions, typical_discount = i.typical_discount)]
out[is.na(n_promotions), n_promotions := 0L]
for (x in vars) {
  out[, (x) := if (spirit_group %in% fitted) est[x, spirit_group] else NA_real_, by = spirit_group]
  out[wide[variable == x], on = c(spirit_group = "group"),
      (paste0(x, c("_low", "_high"))) := .(i.low, i.high)]
}
ok_share <- ci[, .(ok = min(ok) / N_BOOT), by = group]
out[, `:=`(weeks_before = 4L, weeks_after = 4L)]
# Rule set before any lift was estimated: 30+ promotions, 10+ products, 95% of refits
rel <- merge(counts, ok_share, by.x = "spirit_group", by.y = "group")[
  n_promotions >= 30 & products >= 10 & ok >= .95, spirit_group]
out[, is_reliable := fifelse(spirit_group %in% rel, "TRUE", "FALSE")]
fwrite(out, "data/processed/promo_lift.csv", na = "")
saveRDS(list(promos = promos, counts = counts, bulk = bulk, ci = ci, checks = checks,
             profile = profile, est = est), "data/processed/promotions.rds")

stopifnot(nrow(out) == 4, out[!is.na(lift), all(abs(pre_change + lift + post_dip - net_lift) < 1e-9)])
options(width = 180); r2 <- function(z) if (is.numeric(z)) round(z, 2) else z
print(counts[, lapply(.SD, r2)]); print(ci[, lapply(.SD, r2)]); print(out[, lapply(.SD, r2)])
print(checks[, lapply(.SD, r2)]); print(profile[, lapply(.SD, r2)])
cat("bulk orders:", nrow(bulk), " bottles", sum(bulk$b), " share", sum(bulk$b) / sum(all_rows$sales_bottles), "\n")
