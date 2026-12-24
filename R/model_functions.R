# model_functions.R
# The elasticity models, shared by the fitting, bootstrap and check scripts.
library(data.table)
library(lme4)

GROUPS <- c("whiskey", "flavored whiskey and liqueur", "vodka", "tequila")

# x is log price relative to the product's own average.
# The neighboring months enter as differences from the current price. Written
# this way, the coefficient on x is the COMBINED effect of a lasting price
# change (next month + this month + the two before), not the same-month spike.
#
# The number of active stores is the same for every product in a month, so the
# month effects already absorb it. It cannot be a separate term.
FORMULAS <- list(
  planned = log_bottles ~ x + d_next + d_last1 + d_last2 + month_f +
    (1 + x || item_no),
  # Adds a growth or decline rate for each product
  trend   = log_bottles ~ x + d_next + d_last1 + d_last2 + month_f +
    (1 + x + t || item_no)
)

prepare <- function(panel, group) {
  d <- panel[spirit_group == group & bottles > 0 &
               !is.na(lp_next) & !is.na(lp_last1) & !is.na(lp_last2)]
  d <- d[, if (.N >= 6) .SD, by = item_no]      # too short to have an average
  d[, `:=`(log_bottles = log(bottles), x = lp - mean(lp)), by = item_no]
  d[, `:=`(d_next = lp_next - lp, d_last1 = lp_last1 - lp, d_last2 = lp_last2 - lp,
           month_f = factor(m), t = (m - 18) / 12, item_no = as.character(item_no))]
  d[]
}

fit_mixed <- function(d, version) {
  lmer(FORMULAS[[version]], data = d, REML = TRUE,
       control = lmerControl(calc.derivs = FALSE, check.conv.singular = "ignore"))
}

# One elasticity per product: the group's average plus the product's own shift
item_elasticities <- function(fit) {
  r <- ranef(fit, condVar = FALSE)$item_no
  data.table(item_no = rownames(r), elasticity = fixef(fit)[["x"]] + r$x)
}

# Group results: sales-weighted average of the product elasticities, and the
# same-month response for comparison
group_result <- function(d, fit, id = "item_no") {
  e <- item_elasticities(fit)
  w <- d[, .(dollars = sum(dollars)), by = item_no]
  e[w, on = "item_no", dollars := i.dollars]
  b <- fixef(fit)
  lasting <- e[, weighted.mean(elasticity, dollars)]
  c(lasting = lasting,
    same_month = lasting - sum(b[c("d_next", "d_last1", "d_last2")]))
}

# Resample whole products. A product drawn twice counts as two products.
resample_items <- function(d) {
  ids  <- unique(d$item_no)
  pick <- data.table(item_no = sample(ids, replace = TRUE))[, copy := .I]
  b <- d[pick, on = "item_no", allow.cartesian = TRUE]
  b[, item_no := paste(item_no, copy)]
  b
}

# Resample whole suppliers. A supplier often changes the price of all its products
# in the same month, so those products are not independent evidence.
resample_suppliers <- function(d) {
  pick <- data.table(supplier = sample(unique(d$supplier), replace = TRUE))[, copy := .I]
  b <- d[pick, on = "supplier", allow.cartesian = TRUE]
  b[, item_no := paste(item_no, copy)]
  b
}

# Resample blocks of three consecutive months, for all products at once
resample_months <- function(d, len = 3) {
  months <- sort(unique(d$m))
  starts <- sample(seq_len(length(months) - len + 1),
                   ceiling(length(months) / len), replace = TRUE)
  pick <- data.table(m = months[as.vector(outer(0:(len - 1), starts, `+`))])
  d[pick, on = "m", allow.cartesian = TRUE]
}
