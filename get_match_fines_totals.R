values <- totals[(totals$Category == "1s Match Fines" & totals$WeekStart > "2026-01-01"),]$Amount
fines_paypal_sum <- sum(values)
fines_total_sum <- fines_paypal_sum + 50 # + 50 via Daniel Bell Teas money

bar_sales_total <- sum(totals[(totals$Category == "Bar Sales" & totals$WeekStart > "2026-01-01"),]$Amount)
none_total <- sum(totals[(totals$Category == "none" & totals$WeekStart > "2026-01-01"),]$Amount)
Nets_total <- sum(totals[(totals$Category == "Nets" & totals$WeekStart > "2026-01-01"),]$Amount)
Sponsorship_total <- sum(totals[(totals$Category == "Sponsorship" & totals$WeekStart > "2026-01-01"),]$Amount)
Match_fee_total <- sum(totals[(totals$Category == "Match Fee" & totals$WeekStart > "2026-01-01"),]$Amount)
Annual_dinner_total <- sum(totals[(totals$Category == "Annual dinner" & totals$WeekStart > "2026-01-01"),]$Amount)
Membership_total <- sum(totals[(totals$Category == "Membership" & totals$WeekStart > "2026-01-01"),]$Amount)
