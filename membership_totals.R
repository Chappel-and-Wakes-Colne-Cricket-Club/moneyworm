## from stripe
all_stripe_transactions <- read.csv("../accounts/stripe/unified_payments.csv")

stripe_transactions <- all_stripe_transactions[
  (all_stripe_transactions$Status == "Paid"),]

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

junior_membership_stripe <- 0

difference <- total_stripe - all_stars_stripe - 
  dynamos_stripe - adult_hardball_stripe - 
  adult_softball_stripe - concession_stripe

## next bit is to get data from paypal API(zettle)
## but I gave up and just used the website
concession_paypal <- 75
adult_hardball_paypal <- 1275
adult_softball_paypal <- 330
junior_membership_paypal <- 1725
#authstring <- sprintf("Bearer %s", token_json$access_token)
#start_date <- as.Date("2026-01-01")
#end_date <- as.Date("2027-01-01")
#purchase_req <- request(
#  url_modify("https://purchase.izettle.com/", path = "/purchases/v2", 
#             query = list(startDate = start_date, endDate = end_date, category = "Membership")))
#purchase_req <- purchase_req |> req_headers("Authorization" = authstring)
#purch_resp <- req_perform(purchase_req)
#purch_j <- resp_body_json(purch_resp)

# now adjustments from free agent
# 2 students were signed as juniors
junior_membership_bank <- -150
concession_bank <- 50
# 1 junior paid via bank transfer
junior_membership_bank <- junior_membership_bank + 75
adult_hardball_bank <- 0
adult_softball_bank <- 0

# 1 all_stars through bank
all_stars_bank <- 25

all_stars_total <- all_stars_stripe + all_stars_bank
adult_hardball_total <- adult_hardball_stripe + adult_hardball_paypal + adult_hardball_bank
adult_softball_total <- adult_softball_stripe + adult_softball_paypal + adult_softball_bank
junior_membership_total <- junior_membership_stripe + junior_membership_paypal + junior_membership_bank
concession_total <- concession_stripe + concession_paypal + concession_bank
total <- all_stars_total + adult_hardball_total + adult_softball_total + junior_membership_total + concession_total
