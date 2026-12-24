# 11_check_promotions.R
# Compares the promotions inferred from prices with the state's published
# "Temporary Price Reductions" sheets. Needs pdftotext. The sheets were found
# by search on the state's site (R/tpr_sources.csv); only 14 of the 34 months could be found.
library(data.table)

# Download any sheet that is not here yet
dir.create("data/raw/tpr", recursive = TRUE, showWarnings = FALSE)
src <- fread("R/tpr_sources.csv")[!file.exists(file.path("data/raw/tpr", file))]
for (i in seq_len(nrow(src))) download.file(src$url[i], file.path("data/raw/tpr", src$file[i]), mode = "wb", quiet = TRUE)

read_sheet <- function(f) {
  x <- system2("pdftotext", c("-raw", shQuote(f), "-"), stdout = TRUE)
  # Join rows whose description wrapped onto the next line
  while (length(j <- which(grepl("^[0-9]{3,6} [0-9]{8,14}( |$)", x) & lengths(gregexpr("\\$", x)) < 5 &
                           !grepl("^([0-9]{3,6} [0-9]{8,14}|Code|.*Price)", c(x[-1], "Code"))))) {
    j <- j[1]; x[j] <- paste(x[j], x[j + 1]); x <- x[-(j + 1)]
  }
  head_ <- regmatches(x, regexpr("(Temporary Price Reductions|Return to Regular Price|Permanent Price Change)", x))
  sec <- cumsum(grepl("(Temporary Price Reductions|Return to Regular Price|Permanent Price Change)", x))
  sec <- c(NA, head_)[sec + 1]
  ok <- grepl("^[0-9]{3,6} [0-9]{8,14} .*\\$[0-9]", x) & sec %in% c("Temporary Price Reductions", "Return to Regular Price")
  money <- regmatches(x[ok], gregexpr("\\(?\\$[0-9,]+\\.[0-9]{2}\\)?", x[ok]))
  num <- function(z) as.numeric(gsub("[$,()]", "", z))
  data.table(sheet = substr(basename(f), 1, 7), section = sec[ok],
             item_no = sub("^\\s*([0-9]+)\\s.*", "\\1", x[ok]),
             first = sapply(money, function(z) num(z[1])), second = sapply(money, function(z) num(z[2])),
             n_money = lengths(money), line = trimws(x[ok]))
}
sheets <- rbindlist(lapply(list.files("data/raw/tpr", "\\.pdf$", full.names = TRUE), read_sheet))
sheets[, m := (as.integer(substr(sheet, 1, 4)) - 2023L) * 12L + as.integer(substr(sheet, 6, 7))]
sheets <- unique(sheets, by = c("m", "section", "item_no"))
saveRDS(sheets, "data/processed/tpr_sheets.rds")

official <- sheets[section == "Temporary Price Reductions",
                   .(item_no, m, normal = first, reduced = second, cut = second / first - 1)]
returned <- sheets[section == "Return to Regular Price", .(item_no, m)]
covered  <- sort(unique(official$m))
print(sheets[, .N, by = .(sheet, section)] |> dcast(sheet ~ section, value.var = "N"))
cat("Lines without 5 or more money fields:", sheets[n_money < 5, .N], "\n")

# September 2025 has two versions of the sheet. Store prices show the cuts on
# both took effect, so they are combined.

# ---- 1. Were the inferred promotions real? ---------------------------------
promos <- copy(readRDS("data/processed/promotions.rds")$promos)
promos[, id := .I]
act <- promos[, .(m = start + 0:(months - 1L)), by = id][promos, on = "id"]
act[official, on = .(item_no, m), `:=`(listed = TRUE, off_cut = i.cut, off_reduced = i.reduced)]
end <- promos[, .(id, item_no, m = start + months)]
end[returned, on = .(item_no, m), returned := TRUE]
res <- act[, .(on_sheet = any(listed, na.rm = TRUE), can_check = any(m %in% covered),
               off_cut = off_cut[!is.na(off_cut)][1]), by = id]
res[end, on = "id", `:=`(returned = !is.na(i.returned), can_return = i.m %in% covered)]
promos <- promos[res, on = "id"]
promos[, `:=`(checkable = can_check | can_return, confirmed = on_sheet | returned)]
cat("\nInferred promotions that a sheet could confirm:\n")
print(promos[, .(inferred = .N, checkable = sum(checkable), confirmed = sum(confirmed & checkable)), by = spirit_group])
cat("\nLargest gap between inferred and official cut:",
    promos[confirmed & !is.na(off_cut), max(abs(discount - off_cut))], "\n")
cat("Within 1 point:", promos[confirmed & !is.na(off_cut), sum(abs(discount - off_cut) < .01)], "of",
    promos[confirmed & !is.na(off_cut), .N], "\n")
cat("\nNot confirmed:\n"); print(promos[checkable & !confirmed, .(spirit_group, supplier, item_no, start, months, before, discount)])

# ---- 2. Which official promotions were missed? ------------------------------
panel <- readRDS("data/processed/panel.rds")
off <- merge(official, unique(panel[, .(item_no, spirit_group, supplier)]), by = "item_no")
off[, found := paste(item_no, m) %in% act[, paste(item_no, m)]]
off[panel, on = .(item_no, m), `:=`(paid = i.price_median, lines = i.lines)]
prev <- panel[, .(item_no, m = m + 1L, paid_before = price_median, lines_before = lines)]
off[prev, on = .(item_no, m), `:=`(paid_before = i.paid_before, lines_before = i.lines_before)]
off[, reason := fcase(found, "found",
  cut > -0.05, "cut under 5%",
  is.na(paid), "no usable orders that month",
  lines < 5, "under 5 orders that month",
  is.na(paid_before) | lines_before < 5, "too few orders the month before",
  abs(paid / paid_before - 1) < .02, "price already low the month before",
  default = "price did not return within 3 months, or other")]
cat("\nOfficial listings in the four spirit groups:\n"); print(off[, .N, by = .(spirit_group, found)][order(spirit_group)])
print(off[found == FALSE, .N, by = .(spirit_group, reason)][order(spirit_group, -N)])
cat("\nPrice paid matches the sheet (within 1%):", off[!is.na(paid), sum(abs(paid / reduced - 1) < .01)], "of", off[!is.na(paid), .N], "\n")
cat("\nVodka listings by supplier:\n"); print(off[spirit_group == "vodka", .(listings = .N, found = sum(found)), by = supplier][order(-listings)])
saveRDS(list(promos = promos, official = off), "data/processed/promotion_check.rds")

# ---- 3. Long cuts the rule cannot see ---------------------------------------
# A cut renewed month after month never "returns" within three months.
long <- off[spirit_group == "vodka" & !found]
cat("\nMissed vodka listings, by supplier and reason:\n"); print(long[, .N, by = .(supplier, reason)][order(supplier, -N)])
