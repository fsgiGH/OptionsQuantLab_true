# scratch/TLT_DD_enhanced.R
# TLT Double Diagonal with multiple volatility models for comparison

# Load required files
source("R/optionsquantlab.R")
source("R/instruments.R")
source("R/legs.R")
source("R/volatility.R")
source("R/pricing.R")
source("R/valuation.R")

# ============================================================================
# MARKET DATA (from ToS)
# ============================================================================
current_date <- as.Date("2026-01-16")
spot <- 89.72
r <- 0.045      # Interest rate from ToS
q <- 0.0444     # Dividend yield from ToS

expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Option prices (mid prices)
call_short_price <- 0.465   # 92 strike - mid of 0.46/0.47
put_short_price <- 0.295    # 86 strike - mid of 0.29/0.30 (estimate)
call_long_price <- 2.80      # 89 strike - mid of 2.78/2.82
put_long_price <- 2.68       # 89 strike - mid estimate

# ============================================================================
# CREATE OPTIONS WITH ENTRY PRICES
# ============================================================================
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = expiry_short,
  style = "american",
  entry_price = call_short_price
)

put_short <- make_option(
  type = "put",
  strike = 86,
  expiry = expiry_short,
  style = "american",
  entry_price = put_short_price
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = call_long_price
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  entry_price = put_long_price
)

# ============================================================================
# CALCULATE IMPLIED VOLATILITIES FROM MARKET PRICES
# ============================================================================
cat("\n=== CALCULATING IMPLIED VOLATILITIES ===\n")

# Short-dated options
ttm_short <- time_to_maturity(expiry_short, current_date)
iv_call_short <- calculate_iv(call_short, spot, r, q, ttm_short, call_short_price)
iv_put_short <- calculate_iv(put_short, spot, r, q, ttm_short, put_short_price)

# Long-dated options
ttm_long <- time_to_maturity(expiry_long, current_date)
iv_call_long <- calculate_iv(call_long, spot, r, q, ttm_long, call_long_price)
iv_put_long <- calculate_iv(put_long, spot, r, q, ttm_long, put_long_price)

cat(sprintf("Short call (92): IV = %.2f%%\n", iv_call_short * 100))
cat(sprintf("Short put  (86): IV = %.2f%%\n", iv_put_short * 100))
cat(sprintf("Long call  (89): IV = %.2f%%\n", iv_call_long * 100))
cat(sprintf("Long put   (89): IV = %.2f%%\n", iv_put_long * 100))

# Add market IVs to options
call_short <- add_market_iv(call_short, spot, r, q, current_date)
put_short <- add_market_iv(put_short, spot, r, q, current_date)
call_long <- add_market_iv(call_long, spot, r, q, current_date)
put_long <- add_market_iv(put_long, spot, r, q, current_date)

# ============================================================================
# CREATE LEGS AND STRATEGY
# ============================================================================
leg1 <- make_leg(call_short, quantity = -1)  # short call
leg2 <- make_leg(put_short, quantity = -1)   # short put
leg3 <- make_leg(call_long, quantity = 1)    # long call
leg4 <- make_leg(put_long, quantity = 1)     # long put

TLT_dd <- list(
  name = "TLT Double Diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

# ============================================================================
# DEFINE THREE VOLATILITY MODELS FOR COMPARISON
# ============================================================================

# Model 1: Flat IV (all options same vol - simplest)
iv_flat <- make_iv_flat(0.109)  # 10.9% from TWS chart

# Model 2: Market IV (use IVs backed out from premiums)
iv_market <- function(instrument, spot, date) {
  instrument$market_iv %||% 0.20  # fallback
}

# Model 3: Term structure + skew (more sophisticated)
# Short-dated: use average of short call/put IVs
short_iv_mean <- (iv_call_short + iv_put_short) / 2
# Long-dated: use average of long call/put IVs  
long_iv_mean <- (iv_call_long + iv_put_long) / 2
# Skew factor from long options
skew_factor <- (iv_call_long - iv_put_long) / 2  # Approximate

iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = short_iv_mean,
  iv_long = long_iv_mean,
  skew_long = skew_factor * 10  # Scale appropriately
)

# ============================================================================
# CALCULATE PnL CURVES FOR EACH MODEL
# ============================================================================
valuation_date <- expiry_short  # At short expiry
spot_range <- seq(70, 110, by = 1)

cat("\n=== CALCULATING PnL CURVES ===\n")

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

pnl_market <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_market,
  steps = 200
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

# ============================================================================
# FIND PEAKS FOR SYMMETRY ANALYSIS
# ============================================================================
find_peaks <- function(x, y) {
  # Simple peak detection (local maxima)
  peaks <- which(diff(sign(diff(y))) == -2) + 1
  data.frame(spot = x[peaks], pnl = y[peaks])
}

peaks_flat <- find_peaks(pnl_flat$spot, pnl_flat$pnl)
peaks_market <- find_peaks(pnl_market$spot, pnl_market$pnl)
peaks_calendar <- find_peaks(pnl_calendar$spot, pnl_calendar$pnl)

cat("\n=== PEAK SYMMETRY ANALYSIS ===\n")
cat("ATM strike: 89\n\n")

if(nrow(peaks_flat) >= 2) {
  cat("FLAT IV MODEL:\n")
  cat(sprintf("  Left peak:  spot = %.1f, PnL = %.2f (dist = %.1f)\n", 
              peaks_flat$spot[1], peaks_flat$pnl[1], 89 - peaks_flat$spot[1]))
  cat(sprintf("  Right peak: spot = %.1f, PnL = %.2f (dist = %.1f)\n", 
              peaks_flat$spot[2], peaks_flat$pnl[2], peaks_flat$spot[2] - 89))
  cat(sprintf("  Symmetry: %.1f vs %.1f - %s\n\n",
              89 - peaks_flat$spot[1],
              peaks_flat$spot[2] - 89,
              ifelse(abs((89 - peaks_flat$spot[1]) - (peaks_flat$spot[2] - 89)) < 1,
                     "SYMMETRIC", "ASYMMETRIC")))
}

if(nrow(peaks_market) >= 2) {
  cat("MARKET IV MODEL:\n")
  cat(sprintf("  Left peak:  spot = %.1f, PnL = %.2f (dist = %.1f)\n", 
              peaks_market$spot[1], peaks_market$pnl[1], 89 - peaks_market$spot[1]))
  cat(sprintf("  Right peak: spot = %.1f, PnL = %.2f (dist = %.1f)\n", 
              peaks_market$spot[2], peaks_market$pnl[2], peaks_market$spot[2] - 89))
  cat(sprintf("  Symmetry: %.1f vs %.1f - %s\n\n",
              89 - peaks_market$spot[1],
              peaks_market$spot[2] - 89,
              ifelse(abs((89 - peaks_market$spot[1]) - (peaks_market$spot[2] - 89)) < 1,
                     "SYMMETRIC", "ASYMMETRIC")))
}

if(nrow(peaks_calendar) >= 2) {
  cat("CALENDAR IV MODEL:\n")
  cat(sprintf("  Left peak:  spot = %.1f, PnL = %.2f (dist = %.1f)\n", 
              peaks_calendar$spot[1], peaks_calendar$pnl[1], 89 - peaks_calendar$spot[1]))
  cat(sprintf("  Right peak: spot = %.1f, PnL = %.2f (dist = %.1f)\n", 
              peaks_calendar$spot[2], peaks_calendar$pnl[2], peaks_calendar$spot[2] - 89))
  cat(sprintf("  Symmetry: %.1f vs %.1f - %s\n\n",
              89 - peaks_calendar$spot[1],
              peaks_calendar$spot[2] - 89,
              ifelse(abs((89 - peaks_calendar$spot[1]) - (peaks_calendar$spot[2] - 89)) < 1,
                     "SYMMETRIC", "ASYMMETRIC")))
}

# ============================================================================
# VISUALIZATION
# ============================================================================
# Plot all three models for comparison
plot(pnl_flat$spot, pnl_flat$pnl, 
     type = "l", col = "gray", lwd = 2, lty = 2,
     ylim = range(pnl_flat$pnl, pnl_market$pnl, pnl_calendar$pnl),
     main = "TLT Double Diagonal: Three Volatility Models",
     xlab = "Spot Price at Short Expiry", ylab = "PnL ($)")
lines(pnl_market$spot, pnl_market$pnl, col = "blue", lwd = 2)
lines(pnl_calendar$spot, pnl_calendar$pnl, col = "red", lwd = 2)
abline(h = 0, lty = 1, col = "black", lwd = 0.5)
abline(v = c(86, 89, 92), lty = 3, col = "darkgreen")
grid()

legend("bottomright",  # Changed from "topright" to "topleft"
       legend = c(
         "Flat IV (10.9%)",
         "Market IV",  # Shorter text
         "Calendar IV"
       ),
       col = c("gray", "blue", "red"), 
       lty = c(2, 1, 1), 
       lwd = 2,
       cex = 0.8,  # Smaller text
       bg = "white",  # White background for readability
       box.lty = 0)  # No box border

# Add peak markers
if(nrow(peaks_market) >= 2) {
  points(peaks_market$spot[1], peaks_market$pnl[1], col = "blue", pch = 19, cex = 1.5)
  points(peaks_market$spot[2], peaks_market$pnl[2], col = "blue", pch = 19, cex = 1.5)
}
if(nrow(peaks_calendar) >= 2) {
  points(peaks_calendar$spot[1], peaks_calendar$pnl[1], col = "red", pch = 19, cex = 1.5)
  points(peaks_calendar$spot[2], peaks_calendar$pnl[2], col = "red", pch = 19, cex = 1.5)
}

# ============================================================================
# MAX PROFIT/LOSS ANALYSIS
# ============================================================================
cat("\n=== MAX PROFIT/LOSS ANALYSIS ===\n")

analyze_pnl <- function(pnl_data, model_name) {
  max_gain <- max(pnl_data$pnl)
  max_loss <- min(pnl_data$pnl)
  cat(sprintf("%s:\n", model_name))
  cat(sprintf("  Max Gain: $%.2f at spot %.1f\n", max_gain, pnl_data$spot[which.max(pnl_data$pnl)]))
  cat(sprintf("  Max Loss: $%.2f at spot %.1f\n", max_loss, pnl_data$spot[which.min(pnl_data$pnl)]))
}

analyze_pnl(pnl_flat, "Flat IV")
analyze_pnl(pnl_market, "Market IV")
analyze_pnl(pnl_calendar, "Calendar IV")

# ============================================================================
# RETURN RESULTS INVISIBLY
# ============================================================================
invisible(list(
  flat = pnl_flat,
  market = pnl_market,
  calendar = pnl_calendar,
  peaks = list(
    flat = peaks_flat,
    market = peaks_market,
    calendar = peaks_calendar
  ),
  ivs = list(
    call_short = iv_call_short,
    put_short = iv_put_short,
    call_long = iv_call_long,
    put_long = iv_put_long
  )
))