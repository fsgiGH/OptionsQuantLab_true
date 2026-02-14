# Example using new structure
source("R/instruments.R")
source("R/legs.R")
source("R/volatility.R")
source("R/pricing.R")
source("R/valuation.R")
source("R/plotting.R")

# Market data
spot <- 89.23
r <- 0.036
q <- 0.00

# Create options with entry prices
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = as.Date("2026-03-20"),
  style = "american",
  entry_price = 0.43
)

put_short <- make_option(
  type = "put",
  strike = 86,
  expiry = as.Date("2026-03-20"),
  style = "american",
  entry_price = 0.29
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = as.Date("2026-06-18"),
  style = "american",
  entry_price = 2.61
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = as.Date("2026-06-18"),
  style = "american",
  entry_price = 2.50
)

# Create legs (quantity sign = direction)
leg1 <- make_leg(call_short, quantity = -1)  # short
leg2 <- make_leg(put_short, quantity = -1)   # short
leg3 <- make_leg(call_long, quantity = 1)    # long
leg4 <- make_leg(put_long, quantity = 1)     # long

# Create strategy
strategy <- list(
  name = "TLT double diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

# Create realistic IV surface for this strategy
iv_surface <- make_iv_calendar(
  expiry_short = as.Date("2026-03-20"),
  expiry_long = as.Date("2026-06-18"),
  iv_short = 0.11,
  iv_long = 0.13,
  skew_long = 0.10  # Skew for long-dated options
)

# Calculate PnL curve at short expiry
valuation_date <- as.Date("2026-03-20")
spot_range <- seq(50, 120, by = 1)

pnl_curve <- pnl_strategy_curve(
  strategy = strategy,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_surface,
  steps = 200
)

# Plot
plot_pnl(pnl_curve)
