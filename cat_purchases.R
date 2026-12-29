library(httr2)

#jbody <- resp_body_json(resp)

#thingy <- category_totals(jbody)

# Product library exported from Zettle. Rows without a name are variants of the
# product above them and have no category of their own, so they are dropped.
read_product_library <- function(library_file){
  library_rows <- readxl::read_excel(library_file, col_types = "text", trim_ws = FALSE)
  library_rows <- library_rows[!is.na(library_rows$Name),]
  category <- library_rows$Category
  category[is.na(category)] <- "none"
  return(data.frame(Id = library_rows$`Product id`, Name = library_rows$Name,
                    Category = category))
}

# Rules for categorising products by name. Each has a pattern (a regular
# expression, ignoring case) and a category. Rules with only_if_uncategorised
# set to true are used only for products that otherwise have no category, the
# rest take priority over the product library. The first matching rule is used.
read_custom_rules <- function(rules_file){
  return(jsonlite::read_json(rules_file))
}

# Category of the first matching rule, or "none"
match_custom_rules <- function(product, custom_rules, uncategorised){
  for ( rule in custom_rules ) {
    if ( isTRUE(rule$only_if_uncategorised) == uncategorised &&
         any(grepl(rule$pattern, product$name, ignore.case = TRUE)) ) {
      return(rule$category)
    }
  }
  return("none")
}

# Custom rules first, then match the library on product id, then on name.
# "none" if nothing matches.
find_category <- function(product, product_library, custom_rules){
  category <- match_custom_rules(product, custom_rules, uncategorised = FALSE)
  if ( category != "none" ) {
    return(category)
  }
  row <- match(product$productUuid, product_library$Id)
  if ( length(row) == 0 || is.na(row) ) {
    row <- match(product$name, product_library$Name)
  }
  if ( length(row) > 0 && !is.na(row) ) {
    category <- product_library$Category[row]
  }
  if ( category == "none" ) {
    category <- match_custom_rules(product, custom_rules, uncategorised = TRUE)
  }
  return(category)
}

# What was actually paid for each product in a purchase. Discounts on a single
# product come off that product, then the amount paid for the whole purchase is
# shared in proportion, which spreads any purchase-wide discount (% or fixed).
product_amounts <- function(purchase){
  net <- vapply(purchase$products, function(product) {
    discount <- product$discountValue
    if ( is.null(discount) ) {
      discount <- 0
    }
    return(as.numeric(product$grossValue - discount))
  }, numeric(1))
  if ( sum(net) == 0 ) {
    return(net)
  }
  return(net * purchase$amount / sum(net))
}

category_totals <- function(purchases_json, week_start, week_end,
                            library_file = "export_2026-12-29.xlsx",
                            rules_file = "custom_rules.json"){
  #week_start <- start_date
  #week_end <- end_date
  #purchases_json <- purch_j
  product_library <- read_product_library(library_file)
  custom_rules <- read_custom_rules(rules_file)
  rule_categories <- vapply(custom_rules, function(rule) rule$category, character(1))
  cat_totals <- data.frame(WeekStart=week_start, WeekEnd=week_end, 
                      Category = unique(c("none", rule_categories, product_library$Category)), Amount = 0)
  
  #sprintf ("There are %s purchases", length(purchases_json$purchases))
  #print(length(purchases_json$purchases))
  for ( purchase in purchases_json$purchases ) {
    amounts <- product_amounts(purchase)
    for ( i in seq_along(purchase$products) ){
      category <- find_category(purchase$products[[i]], product_library, custom_rules)
      row <- cat_totals$Category == category
      cat_totals$Amount[row] <- cat_totals$Amount[row] + amounts[i]
    }
  }
 # totals ["Week Start", ] <- weekstart
#  totals ["Week End", ] <- weekend
  return(cat_totals)
}
