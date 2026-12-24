# 02_build_slice.R
# Read the three yearly files, keep vodka, whiskey and tequila products for every store,
# and save (a) the slice exactly as published and (b) a typed, flagged version.
# Run from the project root after 01_download.R.

library(data.table)

years    <- 2023:2025
unpacked <- file.path(tempdir(), "iowa")

source("R/classify_items.R")

read_year <- function(y) {
  dir <- file.path(unpacked, y)
  unzip(sprintf("data/raw/iowa_liquor_sales_%s.zip", y), exdir = dir)
  # Everything is read as text so codes keep leading zeros (store 010003)
  parts <- lapply(list.files(dir, "csv$", full.names = TRUE), fread,
                  colClasses = "character", na.strings = "")
  x <- rbindlist(parts)
  unlink(dir, recursive = TRUE)
  list(
    rows   = x,
    counts = data.table(year = y, rows_all_spirits = nrow(x)),
    # Store activity uses ALL spirits, so a store that skips our three
    # categories for a while is not mistaken for a closed one.
    stores = unique(x[as.numeric(sales_bottles) > 0,
                      .(store_no, ordered_on, store_name, store_address,
                        store_city, county_name)])
  )
}

years_read <- lapply(years, read_year)
all_rows   <- rbindlist(lapply(years_read, `[[`, "rows"))

# Decide each PRODUCT's group once, then keep all of its rows. The state moves
# products between categories, so filtering row by row would cut off histories.
items     <- classify_items(all_rows)
fwrite(items, "data/processed/item_groups.csv")
slice_raw <- all_rows[item_no %in% items[!is.na(spirit_group), item_no]]
rm(all_rows)
fwrite(slice_raw, "data/raw/iowa_liquor_slice_2023_2025.csv.gz")

# ---- Typed and flagged version ----
slice <- copy(slice_raw)
num <- c("pack", "bottle_volume_ml", "state_bottle_cost", "state_bottle_retail",
         "sales_bottles", "sales_dollars", "sales_liters", "sales_gallons")
slice[, (num) := lapply(.SD, as.numeric), .SDcols = num]
slice[, exact_duplicate := duplicated(slice_raw)]
slice[, `:=`(
  ordered_on      = as.Date(ordered_on),
  is_return       = sales_bottles < 0,
  # Price actually charged. The published retail price is blank before July 2025
  price_paid      = sales_dollars / sales_bottles
)]
slice[items, on = "item_no",
      `:=`(spirit_group = i.spirit_group, is_gift_pack = i.is_gift_pack)]
# From November 2025 the state's file has no decimals (rounded down)
slice[, cents_missing := ordered_on >= as.Date("2025-11-01")]
saveRDS(slice, "data/processed/slice.rds")

# ---- One row per store: first and last purchase, all spirits ----
days <- rbindlist(lapply(years_read, `[[`, "stores"))
days[, ordered_on := as.Date(ordered_on)]
setorder(days, store_no, ordered_on)
stores <- days[, .(
  first_purchase = min(ordered_on), last_purchase = max(ordered_on),
  longest_gap_days = if (uniqueN(ordered_on) > 1)
    max(as.integer(diff(unique(ordered_on)))) else NA_integer_,
  store_name = last(store_name), store_address = last(store_address),
  store_city = last(store_city), county_name = last(county_name)
), by = store_no]
saveRDS(stores, "data/processed/store_activity.rds")

counts <- rbindlist(lapply(years_read, `[[`, "counts"))
saveRDS(counts, "data/processed/source_row_counts.rds")
print(counts)
print(slice[, .N, by = .(spirit_group, year = year(ordered_on))])
