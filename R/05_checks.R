# 05_checks.R
# The planned checks on the elasticity models. Point estimates only.
# Run after 03_model_data.R. Writes data/processed/checks.rds.

library(parallel)
source("R/panel_functions.R")
source("R/model_functions.R")
setDTthreads(3)

panel <- readRDS("data/processed/panel.rds")
rows  <- usable_rows(as.data.table(readRDS("data/processed/slice.rds")))

# ---- Versions of the data -------------------------------------------------
# Largest buyers: the 20 stores that spend most within each group
top <- rows[, .(dollars = sum(sales_dollars)), by = .(spirit_group, store_no)][
  order(-dollars), head(.SD, 20), by = spirit_group]
top_share <- merge(top[, .(top20 = sum(dollars)), by = spirit_group],
                   rows[, .(all = sum(sales_dollars)), by = spirit_group])[
                     , .(spirit_group, share = top20 / all)]

# Look-alikes: same store, day, product, quantity and dollars on separate lines
repeats <- duplicated(rows, by = c("store_no", "ordered_on", "item_no",
                                   "sales_bottles", "sales_dollars"))

p <- copy(panel)
p[, `:=`(step = abs(lp - shift(lp)), away = abs(lp - median(lp)),
         first = min(m), last = max(m)), by = item_no]
jumpy <- p[step > log(1.6) | away > log(1.6), unique(item_no)]

versions <- list(
  main              = panel,
  steady_stores     = readRDS("data/processed/panel_steady.rds"),
  no_top_20_buyers  = make_panel(rows[!top, on = .(spirit_group, store_no)]),
  no_look_alikes    = make_panel(rows[!repeats]),
  no_price_jumps    = panel[!item_no %in% jumpy],     # moves over 60%
  no_minis          = panel[ml > 50],
  five_lines_plus   = panel[lines >= 5],
  no_launch_or_exit = p[(first == 1 | m >= first + 3) & (last == 34 | m <= last - 3)]
)
rm(rows); invisible(gc())

# ---- One job per group ----------------------------------------------------
check_group <- function(g) {
  res <- list()
  # 1. Same model on each version of the data
  res$versions <- rbindlist(lapply(names(versions), function(v)
    rbindlist(lapply(names(FORMULAS), function(f) {
      d <- prepare(versions[[v]], g)
      r <- group_result(d, fit_mixed(d, f))
      data.table(group = g, data = v, model = f, rows = nrow(d),
                 items = uniqueN(d$item_no), lasting = r[["lasting"]],
                 same_month = r[["same_month"]])
    }))))

  d <- prepare(panel, g)
  # 2. Plain fixed effects, no pooling, errors clustered by product
  dm <- copy(d)
  vars <- c("log_bottles", "d_next", "d_last1", "d_last2")
  dm[, (vars) := lapply(.SD, function(z) z - mean(z)), by = item_no, .SDcols = vars]
  fe <- lm(log_bottles ~ x + d_next + d_last1 + d_last2 + month_f, dm)
  X <- model.matrix(fe); bread <- solve(crossprod(X))
  meat <- crossprod(rowsum(X * resid(fe), dm$item_no))
  res$fixed <- data.table(group = g, estimate = coef(fe)[["x"]],
                          se = sqrt((bread %*% meat %*% bread)["x", "x"]))

  # 3. Month-to-month correlation
  ar <- tryCatch({
    f <- nlme::lme(log_bottles ~ x + d_next + d_last1 + d_last2 + month_f, data = d,
                   random = list(item_no = nlme::pdDiag(~x)),
                   correlation = nlme::corCAR1(form = ~ m | item_no),
                   control = nlme::lmeControl(maxIter = 100, msMaxIter = 200, opt = "optim"))
    e <- data.table(item_no = rownames(nlme::ranef(f)),
                    el = nlme::fixef(f)[["x"]] + nlme::ranef(f)$x)
    e[d[, .(w = sum(dollars)), by = item_no], on = "item_no", w := i.w]
    data.table(group = g, lasting = e[, weighted.mean(el, w)],
               correlation = coef(f$modelStruct$corStruct, unconstrained = FALSE)[[1]],
               note = "")
  }, error = function(e) data.table(group = g, lasting = NA_real_,
                                    correlation = NA_real_, note = conditionMessage(e)))
  res$ar <- ar

  # 4. Hold out the last six months. A model cannot know a future month's
  # overall level, so both are scored on differences between products.
  last_m <- max(d$m); train <- d[m <= last_m - 6]; test <- d[m > last_m - 6]
  train <- train[, if (.N >= 6) .SD, by = item_no]
  # Center on the training months only
  avg <- train[, .(avg = mean(lp), last_lp = lp[.N]), by = item_no]
  train[avg, on = "item_no", x := lp - i.avg]
  test <- test[avg, on = "item_no", nomatch = NULL][, x := lp - avg]
  ctl <- lmerControl(calc.derivs = FALSE, check.conv.singular = "ignore")
  res$holdout <- rbindlist(lapply(names(FORMULAS), function(f) {
    no_price <- if (f == "planned") log_bottles ~ month_f + (1 | item_no) else
      log_bottles ~ month_f + (1 + t || item_no)
    a <- lmer(FORMULAS[[f]], train, control = ctl); b <- lmer(no_price, train, control = ctl)
    tt <- copy(test)[, month_f := train$month_f[1]]
    tt[, `:=`(ea = log_bottles - predict(a, tt), eb = log_bottles - predict(b, tt))]
    tt[, `:=`(ea = ea - mean(ea), eb = eb - mean(eb)), by = m]
    tt[, moved := abs(lp - last_lp) > 0.02]
    tt[, .(group = g, model = f, rows = .N, with_price = sqrt(mean(ea^2)),
           no_price = sqrt(mean(eb^2))), by = moved]
  }))

  # 5. Without each of the six suppliers with the most price variation
  sup <- d[, .(variation = sum(x^2)), by = supplier][order(-variation)]
  sup[, share := variation / sum(variation)]
  res$suppliers <- rbindlist(lapply(head(sup$supplier, 6), function(k) {
    q <- d[supplier != k]
    data.table(group = g, without = k, share = sup[supplier == k, share],
               lasting = group_result(q, fit_mixed(q, "planned"))[["lasting"]])
  }))

  # 6. Pooled and unpooled estimate for each product
  un <- dm[, {
    ok <- uniqueN(round(lp, 4)) > 1
    .(sxx = sum(x^2), x_range = diff(range(x)), ok = ok)
  }, by = item_no]
  # Unpooled: each product's own slope, after removing the group's month effects
  dm[, adj := log_bottles - (predict(fe) - coef(fe)[["x"]] * x)]
  un <- merge(un, dm[, .(unpooled = sum(adj * x) / sum(x^2)), by = item_no])
  pooled <- item_elasticities(fit_mixed(d, "planned"))
  res$items <- cbind(group = g, merge(un, pooled, by = "item_no"))
  res
}

cl <- makeCluster(3)
clusterExport(cl, c("versions", "panel", "check_group"))
invisible(clusterEvalQ(cl, { suppressMessages(source("R/model_functions.R")); setDTthreads(1) }))
out <- parLapplyLB(cl, GROUPS, function(g) check_group(g), chunk.size = 1)
stopCluster(cl)

checks <- lapply(setNames(nm = names(out[[1]])), function(k) rbindlist(lapply(out, `[[`, k)))
checks$top_share <- top_share
checks$jumpy <- jumpy
checks$dropped <- panel[, .(product_months = .N, no_sales = sum(is.na(bottles))), by = spirit_group]
saveRDS(checks, "data/processed/checks.rds")

options(width = 160)
print(dcast(checks$versions, group + data ~ model, value.var = c("lasting", "same_month"))[
  , lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])
print(checks$fixed); print(checks$ar); print(checks$holdout[order(group, model, moved)])
print(checks$suppliers); print(checks$top_share); print(checks$dropped); cat("products with moves over 60%:", length(jumpy), "\n")
