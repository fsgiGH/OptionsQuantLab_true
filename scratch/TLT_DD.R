# scratch/TLT_DD.R
# TLT Double Diagonal analysis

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

# Expiry dates
expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Create options with entry prices
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = expiry_short,
  style = "american",
  entry_price = 0.43
)

put_short <- make_option(
  type = "put",
  strike = 86,
  expiry = expiry_short,
  style = "american",
  entry_price = 0.29
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = 2.61
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = 2.50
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

# Valuation date (at short expiry)
valuation_date <- expiry_short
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

# Case 2: Calendar IV (different vols for different expiries)
iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = 0.22,      # Higher IV for short-dated
  iv_long = 0.18,       # Lower IV for long-dated
  skew_long = 0.05      # Small skew for long-dated options
)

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

legend("topright", 
       legend = c(
         paste("Flat IV (", 0.109, ")", sep=""),
         "Calendar IV (22%/18%)"
       ),
       col = c("red", "blue"), lty = 1, lwd = 2)

# Add text for key strikes
text(86, min(pnl_flat$pnl), "86P", pos = 1, col = "darkgreen")
text(89, min(pnl_flat$pnl), "ATM", pos = 1, col = "darkgreen")
text(92, min(pnl_flat$pnl), "92C", pos = 1, col = "darkgreen")

# Find peaks for flat IV
flat_peaks <- which(diff(sign(diff(pnl_flat$pnl))) == -2) + 1
if(length(flat_peaks) >= 2) {
  cat("\nFlat IV peaks at:\n")
  cat("  Left peak: spot =", pnl_flat$spot[flat_peaks[1]], 
      ", PnL =", round(pnl_flat$pnl[flat_peaks[1]], 2), "\n")
  cat("  Right peak: spot =", pnl_flat$spot[flat_peaks[2]], 
      ", PnL =", round(pnl_flat$pnl[flat_peaks[2]], 2), "\n")
  cat("  Symmetry: left dist =", 89 - pnl_flat$spot[flat_peaks[1]],
      ", right dist =", pnl_flat$spot[flat_peaks[2]] - 89, "\n")
}

# Find peaks for calendar IV
cal_peaks <- which(diff(sign(diff(pnl_calendar$pnl))) == -2) + 1
if(length(cal_peaks) >= 2) {
  cat("\nCalendar IV peaks at:\n")
  cat("  Left peak: spot =", pnl_calendar$spot[cal_peaks[1]], 
      ", PnL =", round(pnl_calendar$pnl[cal_peaks[1]], 2), "\n")
  cat("  Right peak: spot =", pnl_calendar$spot[cal_peaks[2]], 
      ", PnL =", round(pnl_calendar$pnl[cal_peaks[2]], 2), "\n")
  cat("  Symmetry: left dist =", 89 - pnl_calendar$spot[cal_peaks[1]],
      ", right dist =", pnl_calendar$spot[cal_peaks[2]] - 89, "\n")
}

# Return the PnL data invisibly
invisible(list(flat = pnl_flat, calendar = pnl_calendar))