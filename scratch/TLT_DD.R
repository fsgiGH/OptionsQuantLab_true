# Add this at the top of TLT_DD.R
options(error = recover)  # This will enter debug mode on error

spot <- 89.23
vol  <- 0.109
r    <- 0.036
q    <- 0.00

expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Use
call_short <- make_option(
  type   = "call",
  strike = 92,
  expiry = expiry_short,
  style   = "american",
  entry_price = 0.43,
)

# After creating call_short, add:
print("=== DEBUG INSTRUMENTS ===")
print(class(call_short))
print(str(call_short))
print(call_short$expiry)

# Use
put_short <- make_option(
  type   = "put",
  strike = 86,
  expiry = expiry_short,
  style   = "american",
  entry_price = .29,
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = 2.61,
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = 2.50,
)

leg1 <- make_leg(call_short, quantity = -1)
leg2 <- make_leg(put_short,  quantity = -1)
leg3 <- make_leg(call_long, quantity = 1)
leg4 <- make_leg(put_long, quantity = 1)

TLT_dd <- make_strategy(
  name = "TLT double diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

valuation_date <- expiry_short
spot_range <- seq(70, 90, by = 1)

#S_eval <- seq(50, 120, by = 1)

iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = 0.22,      # Higher IV for short-dated
  iv_long = 0.18,       # Lower IV for long-dated (inverted term structure)
  skew_long = 0.05      # Small skew for long-dated options
)

pnl_calendar <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_calendar
)

# First, let's check what we have
head(pnl_calendar)
str(pnl_calendar)

# Quick visualization of the strategy PnL
plot(pnl_calendar$spot, pnl_calendar$pnl, 
     type = "l", col = "blue", lwd = 2,
     main = "TLT Double Diagonal at Short Expiry",
     xlab = "Spot Price", ylab = "PnL")
abline(h = 0, lty = 2, col = "red")
abline(v = c(86, 89, 92), lty = 3, col = "gray")
grid()

# Add the calculated total from your leg sum at spot=89
points(89, 2.01573, col = "red", pch = 19, cex = 1.5)
text(89, 2.01573, "Leg sum = 2.02", pos = 3)

# Compare with flat IV
iv_flat <- make_iv_flat(0.109)
pnl_flat <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r, q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_flat,
  steps = 200
)

# Plot both
plot(pnl_flat$spot, pnl_flat$pnl, type = "l", col = "red",
     ylim = range(pnl_flat$pnl, pnl_calendar$pnl),
     main = "TLT Double Diagonal: Flat IV (red) vs Calendar IV (blue)",
     xlab = "Spot", ylab = "PnL")
lines(pnl_calendar$spot, pnl_calendar$pnl, col = "blue")
abline(h = 0, lty = 2)
grid()
legend("topright", c("Flat IV 10.9%", "Calendar IV"), 
       col = c("red", "blue"), lty = 1)

# summary_t1 <- analyze_strategy_at(pnl_calendar)
# 
# summary_t1$breakevens
# summary_t1$max_gain
# summary_t1$max_loss
# 
# plot(pnl_calendar$spot, pnl_flat$pnl, type = "l", col = "blue",
#      main = "Calendar Spread: Flat IV vs Term Structure",
#      xlab = "Spot", ylab = "PnL", ylim = range(c(pnl_flat$pnl, pnl_calendar$pnl)))
# 
# plot_pnl_at_plotly(pnl_calendar)
# 
# # Add this to your TLT_DD.R script to check
# 
# # Calculate IV for each option from its market premium
# 
# calculate_implied_vol <- function(option, S, r, q, style = "american") {
#   # Use your pricing model to back out IV
#   # This is a simplified version - you'd use a root-finder in practice
#   
#   # For now, let's see what IV would make the model match the premium
#   target_premium <- option$premium
#   
#   # Quick approximation (you'd use uniroot for precision)
#   iv_test <- seq(0.05, 0.50, by = 0.001)
#   
#   if(option$type == "call") {
#     prices <- sapply(iv_test, function(iv) {
#       # Call your pricing function here
#       # price_option(option, S, r, q, iv, style)
#     })
#   }
#   
#   # Find iv that gives price closest to target_premium
# }
# 
# 
# 
# greeks_curve <- greeks_strategy_curve_at(
#   strategy       = TLT_dd,
#   S              = S_eval,
#   r              = r,
#   q              = q,
#   valuation_date = valuation_date,
#   model          = "binomial",
#   steps          = 200,
#   iv_model       = iv_flat
# )
# 
# head(greeks_curve)
# 
# plot_greek_curve_plotly(greeks_curve, greek = "delta")
# plot_greek_curve_plotly(greeks_curve, greek = "gamma")
# plot_greek_curve_plotly(greeks_curve, greek = "vega")
# 
# #unlinked IV
# iv_scn <- iv_calendar_scenario(
#   expiry_short   = expiry_short,
#   expiry_long    = expiry_long,
#   iv_short       = 0.109,
#   iv_long        = 0.28,
#   skew_long      = 0.10   #e.g. +0.10 vol per +100% moneyness (scaled)
# )
# 
# pnl_cal_t1 <- pnl_strategy_at (
#   strategy       = TLT_dd,
#   S              = S_eval,
#   r              = r,
#   q              = q,
#   valuation_date = valuation_date,
#   model          = "binomial",
#   iv_model       = iv_scn
# )
# 
# summary_cal_t1 <- analyze_strategy_at(pnl_cal_t1)
# 
# summary_cal_t1$breakevens
# summary_cal_t1$max_gain
# summary_cal_t1$max_loss
# 
# plot_pnl_at_plotly(pnl_cal_t1)
# 
# greeks_curve <- greeks_strategy_curve_at(
#   strategy       = TLT_dd,
#   S              = S_eval,
#   r              = r,
#   q              = q,
#   valuation_date = valuation_date,
#   model          = "binomial",
#   steps          = 200,
#   iv_model       = iv_scn
# )
# 
# head(greeks_curve)
# 
# plot_greek_curve_plotly(greeks_curve, greek = "delta")
# plot_greek_curve_plotly(greeks_curve, greek = "gamma")
# plot_greek_curve_plotly(greeks_curve, greek = "vega")
# 
# 
