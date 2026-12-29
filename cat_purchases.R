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

# Match on product id, then on name, "none" if the product isn't in the library
find_category <- function(product, product_library){
  row <- match(product$productUuid, product_library$Id)
  if ( length(row) == 0 || is.na(row) ) {
    row <- match(product$name, product_library$Name)
  }
  if ( length(row) == 0 || is.na(row) ) {
    return("none")
  }
  return(product_library$Category[row])
}

category_totals <- function(purchases_json, week_start, week_end,
                            library_file = "export_2026-12-29.xlsx"){
  #week_start <- start_date
  #week_end <- end_date
  #purchases_json <- purch_j
  product_library <- read_product_library(library_file)
  cat_totals <- data.frame(WeekStart=week_start, WeekEnd=week_end, 
                      Category = unique(c("none", product_library$Category)), Amount = 0)
  
  #sprintf ("There are %s purchases", length(purchases_json$purchases))
  #print(length(purchases_json$purchases))
  i <- 1
  for ( purchase in purchases_json$purchases ) {
    prodlength <- length(purchase$products)
    for ( product in purchase$products ){ 
      price <- product$grossValue
      discount <- 0
      if (length (purchase$discounts) > 0 ) {
        discount_percent <- purchase$discounts[[1]]$percentage
        if ( is.null(discount_percent) ) {
          discount_amount <- purchase$discounts[[1]]$amount
        }
        else {
          discount_amount <- (1 - discount_percent/100) * price
        }
      }
      category <- find_category(product, product_library)
      
      total <- cat_totals[cat_totals$Category == category,]$Amount
      
      cat_totals[cat_totals$Category == category,]$Amount <- total + discount_amount
    }
  i <- i+1
  }
 # totals ["Week Start", ] <- weekstart
#  totals ["Week End", ] <- weekend
  return(cat_totals)
}
