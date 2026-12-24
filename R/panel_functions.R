# panel_functions.R
# Builds the monthly product panel. Shared by the main model data and the checks.
library(data.table)

month_index <- function(d) (year(d) - 2023L) * 12L + month(d)   # Jan 2023 = 1

# Rows the elasticity models may use
usable_rows <- function(slice) {
  u <- slice[!is_return & !is_gift_pack & !exact_duplicate & !cents_missing]
  u[, m := month_index(ordered_on)]
  u[]
}

make_panel <- function(rows) {
  sold <- rows[, .(bottles = sum(sales_bottles), dollars = sum(sales_dollars),
                   lines = .N, price_median = median(price_paid), pack = pack[.N], ml = bottle_volume_ml[.N]),
               by = .(spirit_group, item_no, m)]
  sold[, price := dollars / bottles]
  setorder(sold, item_no, m)

  # If the recorded pack or bottle size changes together with the price, the
  # unit being sold changed, not the price of the same thing. Keep only the
  # stretch with the most sales for that product.
  sold[, new_unit := (pack != shift(pack) | ml != shift(ml)) &
         abs(log(price / shift(price))) > 0.02, by = item_no]
  sold[is.na(new_unit), new_unit := FALSE]
  sold[, stretch := cumsum(new_unit), by = item_no]
  sold[, stretch_dollars := sum(dollars), by = .(item_no, stretch)]
  split_items <- sold[new_unit == TRUE, unique(item_no)]
  sold <- sold[, .SD[stretch_dollars == max(stretch_dollars)], by = item_no]

  # Every month between a product's first and last sale, so gaps are visible
  grid <- sold[, .(m = min(m):max(m)), by = .(spirit_group, item_no)]
  p <- sold[, .(spirit_group, item_no, m, bottles, dollars, lines, ml, price,
                price_median)][
    grid, on = .(spirit_group, item_no, m)]
  setorder(p, item_no, m)
  # A month with no sales has no observed price: carry the last one forward
  p[, price_filled := nafill(price, "locf"), by = item_no]
  p[, ml := nafill(ml, "locf"), by = item_no]
  p[, lp := log(price_filled)]
  p[, `:=`(lp_next = shift(lp, -1), lp_last1 = shift(lp, 1),
           lp_last2 = shift(lp, 2)), by = item_no]
  # The supplier behind most of the product's invoice lines
  sup <- rows[, .N, by = .(item_no, vendor_name)][order(-N)][, .SD[1], by = item_no]
  p[sup, on = "item_no", supplier := i.vendor_name]
  setattr(p, "split_items", split_items)
  p[]
}
