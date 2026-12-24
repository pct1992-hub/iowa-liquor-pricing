# promo_functions.R
# Finds temporary price cuts and measures how orders move around them.
library(data.table)
library(lme4)

# A temporary cut: at least `min_cut` below last month's price, and back within
# 2% of that price within three months. Months need 5 or more invoice lines.
find_promotions <- function(panel, min_cut = 0.05) {
  q <- panel[lines >= 5, .(spirit_group, supplier, item_no, m, price = price_median)]
  setorder(q, item_no, m)
  q[, `:=`(before = shift(price), m_before = shift(m)), by = item_no]
  for (i in 3:1) {                      # the earliest return wins
    q[, `:=`(p_i = shift(price, -i), m_i = shift(m, -i)), by = item_no]
    q[abs(p_i / before - 1) <= 0.02 & m_i - m <= 3, months := m_i - m]
  }
  q[price / before - 1 <= -min_cut & m - m_before == 1 & !is.na(months),
    .(spirit_group, supplier, item_no, start = m, months, before,
      discount = price / before - 1)]
}

# Four "weeks" per month: days 1-7, 8-14, 15-21 and 22 to the end. Prices change
# on the 1st, so these line up with promotions where calendar weeks would not.
week_of_month <- function(d) pmin((mday(d) - 1L) %/% 7L, 3L)

# One row per promoted product per week, with a comparison series: bottles of
# products in the same group that never had a temporary cut.
make_weekly <- function(rows, promos, panel, group, before = 4L, after = 4L) {
  pr <- promos[spirit_group == group]
  r  <- rows[spirit_group == group]
  r[, w := (m - 1L) * 4L + week_of_month(ordered_on)]
  control <- r[!item_no %in% pr$item_no, .(control = sum(sales_bottles)), by = w]
  sold <- r[item_no %in% pr$item_no, .(bottles = sum(sales_bottles)), by = .(item_no, w)]
  months <- panel[item_no %in% pr$item_no, .(item_no, m, lp)]
  d <- months[, .(w = (m - 1L) * 4L + 0:3), by = .(item_no, m, lp)]
  d <- merge(d, sold, by = c("item_no", "w"), all.x = TRUE)
  d[is.na(bottles), bottles := 0]
  d <- merge(d, control, by = "w")

  ev <- pr[, .(item_no, s = (start - 1L) * 4L, e = (start - 1L + months) * 4L - 1L, before)]
  d[, `:=`(pre = 0L, during = 0L, post = 0L, pos = NA_integer_)]
  for (i in seq_len(nrow(ev))) {
    x <- ev[i]
    d[item_no == x$item_no & w >= x$s - before & w < x$s, `:=`(pre = 1L, pos = w - x$s)]
    d[item_no == x$item_no & w > x$e & w <= x$e + after, `:=`(post = 1L)]
    # While a cut runs, the reference price is the price it was cut from
    d[item_no == x$item_no & w >= x$s & w <= x$e, `:=`(during = 1L, lp = log(x$before))]
  }
  # A week inside another promotion counts as that promotion only
  d[during == 1L, `:=`(pre = 0L, post = 0L)]
  d[, `:=`(ref = lp - mean(lp)), by = item_no]
  d[, t := (w - 68) / 48]
  setorder(d, item_no, w)
  d[]
}

# Poisson mixed model, scaled for extra variation. Each product has its own
# level, growth rate and promotion response. The comparison series removes
# seasons, holidays and the length of each "week".
fit_promo <- function(d) {
  g0 <- glm(bottles ~ item_no + pre + during + post + ref + t + offset(log(control)),
            quasipoisson, d)
  d$wt <- 1 / max(1, summary(g0)$dispersion)
  glmer(bottles ~ pre + during + post + ref + t + (1 + during + t || item_no) +
          offset(log(control)), data = d, family = poisson, weights = wt, nAGQ = 0,
        control = glmerControl(calc.derivs = FALSE, check.conv.singular = "ignore"))
}

# Everything as a share of the bottles expected during promotions without a cut
promo_effects <- function(d, fit) {
  b <- fixef(fit); own <- coef(fit)$item_no
  own_during <- own[as.character(d$item_no), "during"]
  eta0 <- predict(fit, d) - b[["pre"]] * d$pre - own_during * d$during - b[["post"]] * d$post
  mu0  <- exp(eta0)
  base <- sum(mu0[d$during == 1])
  pre  <- sum((mu0 * (exp(b[["pre"]]) - 1))[d$pre == 1]) / base
  lift <- sum((mu0 * (exp(own_during) - 1))[d$during == 1]) / base
  post <- sum((mu0 * (exp(b[["post"]]) - 1))[d$post == 1]) / base
  c(pre_change = pre, lift = lift, post_dip = post, net_lift = pre + lift + post)
}

# A bulk order: one store takes at least 500 bottles of a product in a month,
# and more than a quarter of what the whole state bought. One such order can
# look like a promotion effect.
flag_bulk <- function(rows, min_bottles = 500, min_share = 0.25) {
  s <- rows[, .(b = sum(sales_bottles)), by = .(item_no, m, store_no)]
  s[, share := b / sum(b), by = .(item_no, m)]
  s[b >= min_bottles & share > min_share, .(item_no, m, store_no, b, share)]
}
