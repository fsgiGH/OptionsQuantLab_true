# scratch/TLT_DD.R
# TLT Double Diagonal analysis with numeric expiry

# Load required files
source("R/optionsquantlab.R")
source("R/instruments.R")
source("R/legs.R")
source("R/volatility.R")
source("R/pricing.R")
source("R/valuation.R")

# Market parameters
spot <- 89.23
r <- 0.036
q <- 0.00

# Use numeric expiry (time in years)
# From 2026-03-20 to 2026-06-18 is about 0.246575 years
expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Create options with entry prices
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = expiry_short,
  style = "american",
  entry_price = 0.46
)

put_short <- make_option(
  type = "put",
  strike = 86,
  expiry = expiry_short,
  style = "american",
  entry_price = 0.20
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = 2.20
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = 2.80
)

# Create legs (quantity sign indicates direction)
leg1 <- make_leg(call_short, quantity = -1)  # short call
leg2 <- make_leg(put_short, quantity = -1)   # short put
leg3 <- make_leg(call_long, quantity = 1)    # long call
leg4 <- make_leg(put_long, quantity = 1)     # long put

# Create strategy
TLT_dd <- list(
  name = "TLT Double Diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

# Valuation date - with numeric expiry, valuation_date is still needed 
# for consistency but ttm is fixed in options
valuation_date <- as.Date("2026-03-20")  # Still need this for time_to_maturity
spot_range <- seq(70, 110, by = 1)

# Case 1: Flat IV (all options same vol)
iv_flat <- make_iv_flat(0.109)

pnl_flat <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_flat,
  steps = 200
)

# Case 2: Calendar IV - need to adapt for numeric expiry
# For numeric expiry, we need a different approach
# Let's create a custom IV function that uses ttm directly
iv_calendar <- function(instrument, spot, valuation_date) {
  ttm <- instrument$expiry
  if (ttm == 0) {
    return(0.22)  # Short-dated
  } else {
    # Long-dated with small skew based on moneyness
    moneyness <- spot / instrument$strike
    return(0.18 + 0.05 * (moneyness - 1))
  }
}

pnl_calendar <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_calendar,
  steps = 200
)

# Display results
cat("\n=== TLT Double Diagonal Analysis ===\n")
cat("Valuation date:", as.character(valuation_date), "\n")
cat("Spot range:", min(spot_range), "to", max(spot_range), "\n\n")

# Plot comparison
plot(pnl_flat$spot, pnl_flat$pnl, 
     type = "l", col = "red", lwd = 2,
     ylim = range(pnl_flat$pnl, pnl_calendar$pnl),
     main = "TLT Double Diagonal: Flat IV vs Calendar IV",
      xlab = "Spot Price", ylab = "PnL")
 lines(pnl_calendar$spot, pnl_calendar$pnl, col = "blue", lwd = 2)
abline(h = 0, lty = 2, col = "gray")
abline(v = c(86, 89, 92), lty = 3, col = "darkgreen")
grid()

# legend("topright", 
#        legend = c(
#          paste("Flat IV (", 0.109, ")", sep=""),
#          "Calendar IV (22%/18%)"
#        ),
#        col = c("red", "blue"), lty = 1, lwd = 2)