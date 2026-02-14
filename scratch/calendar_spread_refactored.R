# scratch/calendar_spread_refactored.R
# Calendar spread example using refactored code

# source("R/optionsquantlab.R")  # This now sets up project_root
# 
# # Now source everything relative to project root
# source(file.path(project_root(), "R/instruments.R"))
# source(file.path(project_root(), "R/legs.R"))
# source(file.path(project_root(), "R/volatility.R"))
# source(file.path(project_root(), "R/pricing.R"))
# source(file.path(project_root(), "R/valuation.R"))
# source(file.path(project_root(), "R/plotting.R"))

# Market parameters
spot <- 60
r <- 0.01
q <- 0.00

# Expiry dates
expiry_short <- as.Date("2026-01-20")
expiry_long <- as.Date("2026-02-20")

# Create options with entry prices
call_near <- make_option(
  type = "call",
  strike = 60,
  expiry = expiry_short,
  style = "european",
  entry_price = 0.20
)

call_far <- make_option(
  type = "call",
  strike = 60,
  expiry = expiry_long,
  style = "european",
  entry_price = 1.00
)

# Create legs (quantity sign indicates direction)
leg_short <- make_leg(call_near, quantity = -1)  # short
leg_long <- make_leg(call_far, quantity = 1)     # long

# Create strategy
calendar_spread <- list(
  name = "Calendar Spread",
  legs = list(leg_short, leg_long)
)

# Valuation date (at short expiry)
valuation_date <- expiry_short
spot_range <- seq(30, 90, by = 1)

# Case 1: Flat IV
iv_flat <- make_iv_flat(0.20)

pnl_flat <- pnl_strategy_curve(
  strategy = calendar_spread,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "bs",
  iv_surface = iv_flat
)

# Plot
plot(pnl_flat$spot, pnl_flat$pnl, type = "l",
     main = "Calendar Spread at Short Expiry (Flat IV)",
     xlab = "Spot", ylab = "PnL")
abline(h = 0, lty = 2, col = "red")

# Case 2: Calendar-specific IV (different vols for different expiries)
iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = 0.22,      # Higher IV for short-dated
  iv_long = 0.18,       # Lower IV for long-dated (inverted term structure)
  skew_long = 0.05      # Small skew for long-dated options
)

pnl_calendar <- pnl_strategy_curve(
  strategy = calendar_spread,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "bs",
  iv_surface = iv_calendar
)

# Compare both curves
plot(pnl_flat$spot, pnl_flat$pnl, type = "l", col = "blue",
     main = "Calendar Spread: Flat IV vs Term Structure",
     xlab = "Spot", ylab = "PnL", ylim = range(c(pnl_flat$pnl, pnl_calendar$pnl)))
lines(pnl_calendar$spot, pnl_calendar$pnl, col = "red")
abline(h = 0, lty = 2, col = "gray")
legend("topright", legend = c("Flat IV (20%)", "Term Structure"), 
       col = c("blue", "red"), lty = 1)

# Calculate some key points
max_pnl_flat <- max(pnl_flat$pnl)
max_pnl_calendar <- max(pnl_calendar$pnl)
cat("Max PnL (Flat IV):", max_pnl_flat, "\n")
cat("Max PnL (Term Structure):", max_pnl_calendar, "\n")