# 01_download.R
# Download the state's published files, untouched, into data/raw/.
# Source: Iowa Data Hub (https://data.iowa.gov), license CC BY 4.0.
# There is one sales dataset per calendar year. The export endpoint returns a
# whole year as a zip of CSV parts, so filtering happens afterwards in R.
# Run from the project root: Rscript R/01_download.R

base_url <- "https://idh-be.iowa.gov/api/v1/datasets"
raw_dir  <- "data/raw"
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = 3600)

sources <- data.frame(
  id   = c(1260, 1261, 1262, 1029, 1028),
  file = c("iowa_liquor_sales_2023", "iowa_liquor_sales_2024",
           "iowa_liquor_sales_2025", "iowa_liquor_products",
           "iowa_liquor_stores")
)

for (i in seq_len(nrow(sources))) {
  id   <- sources$id[i]
  stem <- file.path(raw_dir, sources$file[i])

  # The published schema: column names and types
  download.file(sprintf("%s/%s/columns.json", base_url, id),
                paste0(stem, "_columns.json"), mode = "wb", quiet = TRUE)

  # The data. Skip if already here, so a re-run does not silently swap in
  # figures the state has revised since. Delete the file to refresh it.
  if (length(Sys.glob(paste0(stem, ".*"))) > 0) next
  tmp <- paste0(stem, ".part")
  download.file(sprintf("%s/%s/rows.csv", base_url, id), tmp,
                mode = "wb", quiet = TRUE)
  is_zip <- identical(readBin(tmp, "raw", 2), charToRaw("PK"))
  file.rename(tmp, paste0(stem, if (is_zip) ".zip" else ".csv"))
}

# Manifest: what was downloaded, when, and a fingerprint of each file
files <- list.files(raw_dir, pattern = "\\.(zip|csv)$", full.names = TRUE)
files <- files[grepl("^iowa_liquor", basename(files))]
manifest <- data.frame(
  file          = basename(files),
  bytes         = file.size(files),
  downloaded_at = format(file.mtime(files), "%Y-%m-%d %H:%M:%S %Z"),
  md5           = unname(tools::md5sum(files))
)
write.csv(manifest, file.path(raw_dir, "manifest.csv"), row.names = FALSE)
print(manifest)
