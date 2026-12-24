# 09_places_data.R
# Whiskey's share of all spirits sales by store, joined to public Census data for
# the store's county and ZIP code. Run after 02_build_slice.R.
# Sources: American Community Survey 2020-2024 (Census Bureau), 2023 Gazetteer
# land areas (Census Bureau), 2023 Rural-Urban Continuum Codes (USDA).

library(data.table)
library(parallel)
options(timeout = 600)
dir.create("data/raw/census", showWarnings = FALSE)

# ---- Download once --------------------------------------------------------
acs <- "https://www2.census.gov/programs-surveys/acs/summary_file/2024/table-based-SF/data/5YRData/acsdt5y2024-%s.dat"
gaz <- "https://www2.census.gov/geo/docs/maps-data/data/gazetteer/2023_Gazetteer/2023_Gaz_%s_national.zip"
tables <- c("b19013", "b01002", "b03002")        # income; age; race and ethnicity
urls <- c(setNames(sprintf(acs, tables), paste0(tables, ".dat")),
          setNames(sprintf(gaz, c("counties", "zcta")), c("counties.zip", "zcta.zip")),
          "rucc.csv" = "https://www.ers.usda.gov/media/5768/2023-rural-urban-continuum-codes.csv")
for (f in names(urls)) {
  to <- file.path("data/raw/census", f)
  if (!file.exists(to)) download.file(urls[[f]], to, mode = "wb", quiet = TRUE)
}

# ---- Census tables for Iowa counties and all ZIP code areas ---------------
read_acs <- function(t) {
  x <- fread(file.path("data/raw/census", paste0(t, ".dat")), sep = "|")
  x[grepl("^0500000US19", GEO_ID) | grepl("^860Z200US", GEO_ID)]
}
inc <- read_acs("b19013"); age <- read_acs("b01002"); race <- read_acs("b03002")
dem <- Reduce(function(a, b) merge(a, b, by = "GEO_ID"), list(
  inc[, .(GEO_ID, income = B19013_E001)], age[, .(GEO_ID, median_age = B01002_E001)],
  race[, .(GEO_ID, population = B03002_E001, population_moe = B03002_M001,
           white = B03002_E003, black = B03002_E004, asian = B03002_E006, hispanic = B03002_E012)]))
# Large negative codes mean "not available"
for (v in c("income", "median_age")) dem[get(v) < 0, (v) := NA]
for (v in c("white", "black", "asian", "hispanic")) dem[, (v) := get(v) / population]
dem[, id := sub(".*US", "", GEO_ID)]

read_gaz <- function(f) {
  tmp <- tempfile(); unzip(file.path("data/raw/census", f), exdir = tmp)
  g <- fread(list.files(tmp, full.names = TRUE)[1], colClasses = c(GEOID = "character"))
  g[, .(id = GEOID, sq_miles = ALAND_SQMI)]
}
# Join counties and ZIP codes separately: 19153 is both Polk County and a
# Philadelphia ZIP code
is_county <- grepl("^0500", dem$GEO_ID)
dem <- rbind(merge(dem[is_county], read_gaz("counties.zip"), by = "id"),
             merge(dem[!is_county], read_gaz("zcta.zip"), by = "id"))
dem[, density := population / sq_miles]

rucc <- fread("data/raw/census/rucc.csv", colClasses = c(FIPS = "character"))[
  State == "IA" & Attribute == "RUCC_2023", .(id = FIPS, county = County_Name, rucc = as.integer(Value))]
county <- merge(dem[grepl("^0500", GEO_ID)], rucc, by = "id")
county[, area := fcase(rucc <= 3, "Metro", rucc <= 7, "Town", default = "Rural")]
zip <- dem[grepl("^860Z", GEO_ID)]

# ---- Store totals from the full source files, all spirits ------------------
read_year <- function(y) {
  library(data.table); setDTthreads(4)
  dir <- file.path(tempdir(), paste0("places", y)); on.exit(unlink(dir, recursive = TRUE))
  unzip(sprintf("data/raw/iowa_liquor_sales_%s.zip", y), exdir = dir)
  x <- rbindlist(lapply(list.files(dir, "csv$", full.names = TRUE), fread, na.strings = "",
    colClasses = "character", select = c("ordered_on", "store_no", "store_name", "store_city",
      "store_zip_code", "county_fips_code", "item_no", "im_desc", "category_name",
      "sales_dollars", "sales_liters")))
  x <- x[ordered_on < "2025-11-01"]              # later months have lost their cents
  x[, `:=`(sales_dollars = as.numeric(sales_dollars), sales_liters = as.numeric(sales_liters))]
  x[items, on = "item_no", grp := i.spirit_group][is.na(grp), grp := "other"]
  list(totals = x[, .(dollars = sum(sales_dollars), liters = sum(sales_liters), lines = .N,
                      last_day = max(ordered_on)),
                  by = .(store_no, store_name, store_city, store_zip_code, county_fips_code, grp)],
       kinds = x[, .(dollars = sum(sales_dollars)), by = .(store_no, category_name, im_desc)])
}
items <- fread("data/processed/item_groups.csv", colClasses = c(item_no = "character"), na.strings = "")[
  !is.na(spirit_group), .(item_no, spirit_group)]
cl <- makeCluster(3); clusterExport(cl, "items")
parts <- parLapply(cl, 2023:2025, read_year); stopCluster(cl)
raw <- rbindlist(lapply(parts, `[[`, "totals"))
kinds <- rbindlist(lapply(parts, `[[`, "kinds"))

# The state category and the product each store spends most on
best <- function(v) kinds[, .(d = sum(dollars)), by = c("store_no", v)][order(-d)][
  , .(top = get(v)[1], share = d[1] / sum(d)), by = store_no]
top_kind <- best("category_name"); top_item <- best("im_desc")

# A store keeps the county and ZIP where most of its lines were recorded
main_of <- function(v) raw[!is.na(get(v)), .(n = sum(lines)), by = c("store_no", v)][order(-n)][, .SD[1], by = store_no]
latest <- raw[order(last_day), .(store_name = last(store_name), city = last(store_city)), by = store_no]
store <- dcast(raw, store_no ~ grp, value.var = "dollars", fun.aggregate = sum)
setnames(store, "flavored whiskey and liqueur", "flavored")
lit <- raw[, .(liters = sum(liters), whiskey_liters = sum(liters[grp == "whiskey"])), by = store_no]
store <- Reduce(function(a, b) merge(a, b, by = "store_no", all.x = TRUE),
  list(store, lit, latest, main_of("county_fips_code")[, .(store_no, fips = county_fips_code)],
       main_of("store_zip_code")[, .(store_no, zip = substr(store_zip_code, 1, 5))]))
store[top_kind, on = "store_no", `:=`(top_category = i.top, top_category_share = i.share)]
store[top_item, on = "store_no", `:=`(top_product = i.top, top_product_share = i.share)]
store[, total := whiskey + flavored + vodka + tequila + other]
stopifnot(isTRUE(all.equal(sum(store$total), sum(raw$dollars))),
          nrow(county) == 99, !anyDuplicated(zip$id), !anyDuplicated(store$store_no))

saveRDS(list(store = store, county = county, zip = zip), "data/processed/places.rds")
cat("stores", nrow(store), " no county", store[is.na(fips), .N], " dollars", round(sum(store$total)),
    " counties", nrow(county), " stores whose ZIP matches Census data",
    round(mean(store$zip %in% zip$id), 3), "\n")
