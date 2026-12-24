# classify_items.R
# Give every product one spirit group, used for its whole sales history.
#
# Order of evidence:
#   1. The categories the state used on its sales (the one with most dollars)
#   2. The state's product list, which also gives an underlying type for many
#      items sold as "Temporary & Specialty Packages"
#   3. The product name, for flavored whiskeys filed elsewhere and for special
#      orders, which have no type
#   4. R/item_overrides.csv, for corrections by hand. This always wins.

group_from_code <- function(code) {
  fcase(
    startsWith(code, "103"), "vodka",
    startsWith(code, "101"), "whiskey",
    code %in% c("1022100", "1022200"), "tequila",       # mezcal is left out
    code == "1081600", "flavored whiskey and liqueur",
    default = NA_character_
  )
}

group_from_name <- function(category) {
  x <- toupper(category)
  fcase(
    grepl("VODKA", x), "vodka",
    x == "WHISKEY LIQUEUR", "flavored whiskey and liqueur",
    grepl("WHISKIES|BOURBON|SCOTCH", x), "whiskey",
    grepl("TEQUILA", x), "tequila",
    default = NA_character_
  )
}

flavor_words <- paste0(
  "APPLE|HONEY|PEACH|CHERRY|CINN|MAPLE|VANILL|CARAMEL|BERRY|SALTED|SALTY|",
  "COFFEE|CHOC|LEMON|ORANGE|MANGO|FIRE|PECAN|BANANA|COOKIE|FLAV|MINT |BUTTER|",
  "MELON|TWISTED TEA|ROOT BEER|SKREW|SHEEP DOG|BOURBON BALL|BROWN SUGAR|ELVIS|",
  "PUMPKIN|JALAP|PICKLE|GRAPEFRUIT|PRALINE|WINTER JACK|\\bCREAM|GINGERBREAD|",
  "\\bSMORE|CANDY|KETTLE CORN|AMARETTO|ESPRESSO|COLD BREW|BURNT SUGAR|",
  # brands that are flavored throughout, or liqueurs filed as whiskey
  "SHANKYS|SOUTHERN COMFORT|KURVBALL|PARTY HORSES")
# Names that contain a flavor word but are ordinary whiskeys: brand names, cask
# finishes, barrel woods and the retailer Huckberry
not_flavored <- paste0(
  "RABBIT HOLE|TOMINTOUL|WRITERS|FIGHTING|STAVE|PENELOPE|HARMONY|GARRISON|",
  "MARY DOW|CAMPFIRE|RD ONE|TOWN BRANCH|DARK ARTS|CHATEAU|OAK & EDEN|",
  "SMOKED MAPLE|HARD TRUTH|BLACK MAPLE|APPLE WOOD|APPLE BARREL|SLOW|BRANDY|",
  "HEAVENS|CELTIC|HONEY BARRE|HUCKBERRY")
# Flavored whiskeys the state files as cordials, neutral spirits or schnapps
flavored_elsewhere <- paste0(
  "WILD TURKEY AMERICAN HONEY|EVAN WILLIAMS (HONEY|CHERRY|APPLE|PEACH)|",
  "OLE SMOKY.*WHISKEY|99 .*WHISKEY|SKREWBALL")
# Ordinary whiskeys filed by the state as whiskey liqueur
plain_in_liqueur <- "SINGLE MALT|SCOTCH|STRAIGHT BOURBON|HEAVENS DOOR|HIGH WEST|CHICKEN COCK"

classify_items <- function(rows) {
  sold <- rows[, .(dollars = sum(as.numeric(sales_dollars)),
                   last_sold = max(ordered_on)),
               by = .(item_no, im_desc, category_code, category_name)]
  setorder(sold, item_no, -last_sold)
  items <- sold[, .(
    description = im_desc[1],
    state_categories = paste(unique(category_name), collapse = " | "),
    dollars = sum(dollars)), by = item_no]

  sold[, g := group_from_code(category_code)]
  by_sales <- sold[!is.na(g), .(d = sum(dollars)), by = .(item_no, g)][
    order(-d), .(from_sales = g[1]), by = item_no]

  con <- unz("data/raw/iowa_liquor_products.zip",
             "iowa_liquor_products_1029_rows.csv")
  products <- fread(text = readLines(con, warn = FALSE), colClasses = "character")
  close(con)
  by_list <- products[, .(item_no, g = group_from_name(category_name))][
    !is.na(g), .(from_list = g[1]), by = item_no]

  items <- merge(items, by_sales, by = "item_no", all.x = TRUE)
  items <- merge(items, by_list,  by = "item_no", all.x = TRUE)
  items[, spirit_group := fcoalesce(from_sales, from_list)]
  items[, basis := fcase(!is.na(from_sales), "sales category",
                         !is.na(from_list), "state product list",
                         default = NA_character_)]

  # Gift packs: the extra glass or bottle is part of the price
  items[, is_gift_pack := grepl("W/|\\bBAG\\b|GIFT|\\bVAP\\b|GLASS",
                                description) & !grepl("BAG.IN.BOX|TRAYPACK", description)]
  base_name <- sub(" ?W/.*", "", items$description)   # ignore the free extras

  special <- is.na(items$spirit_group) &
    items$state_categories == "SPECIAL ORDER ITEMS"
  items[special, spirit_group := fcase(
    grepl("VODKA", description), "vodka",
    grepl("TEQUILA", description), "tequila",
    grepl("WHISK|BOURBON|SCOTCH|\\bRYE\\b", description), "whiskey",
    default = NA_character_)]
  items[special & !is.na(spirit_group), basis := "name (special order)"]

  flavored <- grepl(flavor_words, base_name) & !grepl(not_flavored, base_name)
  liqueur  <- "flavored whiskey and liqueur"
  items[spirit_group == "whiskey" & flavored,
        `:=`(spirit_group = liqueur, basis = "name (flavored)")]
  items[is.na(spirit_group) & grepl(flavored_elsewhere, base_name) &
          !grepl("MOONSH", base_name),
        `:=`(spirit_group = liqueur, basis = "name (flavored, filed elsewhere)")]
  items[spirit_group == liqueur & basis %in% c("sales category", "state product list") &
          grepl(plain_in_liqueur, base_name),
        `:=`(spirit_group = "whiskey", basis = "name (not a liqueur)")]

  fixes <- fread("R/item_overrides.csv", colClasses = "character")
  if (nrow(fixes)) items[fixes, on = "item_no",
    `:=`(spirit_group = fifelse(i.spirit_group == "exclude", NA_character_,
                                i.spirit_group), basis = "by hand")]
  items[, c("from_sales", "from_list") := NULL]
  setorder(items, -dollars)
  items[]
}
