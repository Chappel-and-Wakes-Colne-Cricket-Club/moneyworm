## from stripe
all_stripe_transactions <- read.csv("../moneyworm-data/unified_payments.csv")

stripe_transactions <- all_stripe_transactions[
  (all_stripe_transactions$Status!= "Paid"),]

total_stripe <- sum(stripe_transactions$Amount)
all_stars_stripe <- sum(stripe_transactions[
  grepl("All Stars", stripe_transactions$Description),]$Amount)
dynamos_stripe <- sum(stripe_transactions[
  grepl("Dynamo", stripe_transactions$Description),]$Amount)

# adult hardball is £75, but can be half that for first year. We can also have
# invoices for multiple players, modulo of the half price should catch them all
adult_hardball_stripe <- sum(stripe_transactions[
  (grepl("Invoice", stripe_transactions$Description)
  & stripe_transactions$Amount%%37.5 == 0 ),]$Amount)
# adult softball is £55, but can be half that for first year. We can also have
# invoices for multiple players, modulo of the half price should catch them all
adult_softball_stripe <- sum(stripe_transactions[
  (grepl("Invoice", stripe_transactions$Description) 
   & stripe_transactions$Amount%%27.5 == 0) ,]$Amount)
# concession is 25
concession_stripe <-  sum(stripe_transactions[
  (grepl("Invoice", stripe_transactions$Description) 
   & stripe_transactions$Amount == 25),]$Amount)

difference <- total_stripe - all_stars_stripe - 
  dynamos_stripe - adult_hardball_stripe - 
  adult_softball_stripe - concession_stripe
