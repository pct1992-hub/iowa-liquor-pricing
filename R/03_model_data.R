# 03_model_data.R
# One row per product per month, statewide, for the elasticity models.
# Run after 02_build_slice.R.

source("R/panel_functions.R")

slice <- as.data.table(readRDS("data/processed/slice.rds"))
steady_stores <- as.data.table(readRDS("data/processed/store_activity.rds"))[
  first_purchase < as.Date("2023-04-01") & last_purchase >= as.Date("2025-10-01"),
  store_no]

usable <- usable_rows(slice)
panel  <- make_panel(usable)
saveRDS(panel, "data/processed/panel.rds")
saveRDS(make_panel(usable[store_no %in% steady_stores]),
        "data/processed/panel_steady.rds")

cat("product-months:", nrow(panel), " with no sales:", sum(is.na(panel$bottles)),
    " share:", round(mean(is.na(panel$bottles)), 3), "\n")
cat("products whose unit changed with the price:",
    length(attr(panel, "split_items")), "\n")
print(attr(panel, "split_items"))
