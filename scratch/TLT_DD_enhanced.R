# scratch/TLT_DD_enhanced.R
# TLT Double Diagonal with multiple volatility models for comparison
# Uses RQuantLib Crank-Nicolson for American options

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
put_short_price <- 0.295    # 86 strike - mid of 0.29/0.30
call_long_price <- 2.80      # 89 strike - mid of 2.78/2.82
put_long_price <- 2.68       # 89 strike - mid estimate

# ============================================================================
# CREATE OPTIONS WITH ENTRY PRICES AND MULTIPLIER
# ============================================================================
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = expiry_short,
  style = "american",
  symbol = "TLT",
  entry_price = call_short_price,
  multiplier = 100
)

put_short <- make_option(
  type = "put",
  strike = 86,
  expiry = expiry_short,
  style = "american",
  symbol = "TLT",
  entry_price = put_short_price,
  multiplier = 100
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  symbol = "TLT",
  entry_price = call_long_price,
  multiplier = 100
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  symbol = "TLT",
  entry_price = put_long_price,
  multiplier = 100
)

# ============================================================================
# CALCULATE IMPLIED VOLATILITIES FROM MARKET PRICES (using RQuantLib)
# ============================================================================
cat("\n=== CALCULATING IMPLIED VOLATILITIES ===\n")

ttm_short <- time_to_maturity(expiry_short, current_date)
ttm_long <- time_to_maturity(expiry_long, current_date)

# Optional: change engine parameters if desired
# set_rquantlib_params(engine = "CrankNicolson", timeSteps = 200, gridPoints = 199)

options_list <- list(call_short, put_short, call_long, put_long)
options_with_iv <- add_market_iv_batch(options_list, spot, r, q, current_date)
call_short <- options_with_iv[[1]]
put_short <- options_with_iv[[2]]
call_long <- options_with_iv[[3]]
put_long <- options_with_iv[[4]]

cat(sprintf("Short call (92): IV = %.2f%%\n", call_short$market_iv * 100))
cat(sprintf("Short put  (86): IV = %.2f%%\n", put_short$market_iv * 100))
cat(sprintf("Long call  (89): IV = %.2f%%\n", call_long$market_iv * 100))
cat(sprintf("Long put   (89): IV = %.2f%%\n", put_long$market_iv * 100))

iv_call_short <- call_short$market_iv
iv_put_short <- put_short$market_iv
iv_call_long <- call_long$market_iv
iv_put_long <- put_long$market_iv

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

# Model 3: Term structure + skew (using calculated IVs)
short_iv_mean <- (iv_call_short + iv_put_short) / 2
long_iv_mean <- (iv_call_long + iv_put_long) / 2
skew_factor <- (iv_call_long - iv_put_long) / 2

iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = short_iv_mean,
  iv_long = long_iv_mean,
  skew_long = skew_factor * 10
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
  pricing_model = "american",  # Use RQuantLib American pricing
  iv_surface = iv_flat
)

pnl_market <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "american",
  iv_surface = iv_market
)

pnl_calendar <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "american",
  iv_surface = iv_calendar
)

# Debug: show first few values
cat("DEBUG: First 5 pnl_flat values:\n")
print(head(pnl_flat$pnl, 5))
cat("Option multiplier:", call_short$multiplier, "\n\n")

# ============================================================================
# PEAK DETECTION FUNCTION
# ============================================================================
find_peaks <- function(x, y) {
  peaks <- which(diff(sign(diff(y))) == -2) + 1
  data.frame(spot = x[peaks], pnl = y[peaks])
}

# ============================================================================
# DETAILED OPTION VALUES AT KEY SPOT PRICES
# ============================================================================
cat("\n=== DETAILED OPTION VALUES AT KEY SPOT PRICES ===\n")

key_spots <- c(70, 86, 89, 92, 110)
for (s in key_spots) {
  cat(sprintf("\n----- SPOT = %.0f -----\n", s))
  
  # Calculate each option's value at this spot
  val_call_short <- value_leg(leg1, spot = s, r = r, q = q,
                              valuation_date = valuation_date,
                              pricing_model = "american",
                              iv_surface = iv_market)
  
  val_put_short <- value_leg(leg2, spot = s, r = r, q = q,
                             valuation_date = valuation_date,
                             pricing_model = "american",
                             iv_surface = iv_market)
  
  val_call_long <- value_leg(leg3, spot = s, r = r, q = q,
                             valuation_date = valuation_date,
                             pricing_model = "american",
                             iv_surface = iv_market)
  
  val_put_long <- value_leg(leg4, spot = s, r = r, q = q,
                            valuation_date = valuation_date,
                            pricing_model = "american",
                            iv_surface = iv_market)
  
  cat(sprintf("Short call (92): $%.2f\n", val_call_short))
  cat(sprintf("Short put  (86): $%.2f\n", val_put_short))
  cat(sprintf("Long call  (89): $%.2f\n", val_call_long))
  cat(sprintf("Long put   (89): $%.2f\n", val_put_long))
  
  # Calculate entry costs
  cost1 <- entry_cost(leg1)
  cost2 <- entry_cost(leg2)
  cost3 <- entry_cost(leg3)
  cost4 <- entry_cost(leg4)
  
  cat(sprintf("\nEntry costs:\n"))
  cat(sprintf("Short call (92): $%.2f\n", cost1))
  cat(sprintf("Short put  (86): $%.2f\n", cost2))
  cat(sprintf("Long call  (89): $%.2f\n", cost3))
  cat(sprintf("Long put   (89): $%.2f\n", cost4))
  cat(sprintf("Total debit: $%.2f\n", sum(cost1, cost2, cost3, cost4)))
  
  # Calculate leg PnLs
  pnl1 <- pnl_leg(leg1, spot = s, r = r, q = q,
                  valuation_date = valuation_date,
                  pricing_model = "american",
                  iv_surface = iv_market)
  
  pnl2 <- pnl_leg(leg2, spot = s, r = r, q = q,
                  valuation_date = valuation_date,
                  pricing_model = "american",
                  iv_surface = iv_market)
  
  pnl3 <- pnl_leg(leg3, spot = s, r = r, q = q,
                  valuation_date = valuation_date,
                  pricing_model = "american",
                  iv_surface = iv_market)
  
  pnl4 <- pnl_leg(leg4, spot = s, r = r, q = q,
                  valuation_date = valuation_date,
                  pricing_model = "american",
                  iv_surface = iv_market)
  
  cat(sprintf("\nLeg PnL:\n"))
  cat(sprintf("Leg 1 (short call 92): $%.2f\n", pnl1))
  cat(sprintf("Leg 2 (short put 86):  $%.2f\n", pnl2))
  cat(sprintf("Leg 3 (long call 89):  $%.2f\n", pnl3))
  cat(sprintf("Leg 4 (long put 89):   $%.2f\n", pnl4))
  cat(sprintf("TOTAL PnL: $%.2f\n", sum(pnl1, pnl2, pnl3, pnl4)))
}

# ============================================================================
# PEAK SYMMETRY ANALYSIS
# ============================================================================
cat("\n=== PEAK SYMMETRY ANALYSIS (PER CONTRACT) ===\n")
cat("ATM strike: 89\n\n")

peaks_market <- find_peaks(pnl_market$spot, pnl_market$pnl)

if(nrow(peaks_market) >= 2) {
  cat("MARKET IV MODEL:\n")
  cat(sprintf("  Left peak:  spot = %.1f, PnL = $%.2f (dist = %.1f)\n", 
              peaks_market$spot[1], peaks_market$pnl[1], 
              89 - peaks_market$spot[1]))
  cat(sprintf("  Right peak: spot = %.1f, PnL = $%.2f (dist = %.1f)\n", 
              peaks_market$spot[2], peaks_market$pnl[2], 
              peaks_market$spot[2] - 89))
}

# ============================================================================
# MAX PROFIT/LOSS ANALYSIS
# ============================================================================
cat("\n=== MAX PROFIT/LOSS ANALYSIS (PER CONTRACT) ===\n")

analyze_pnl <- function(pnl_data, model_name) {
  max_gain <- max(pnl_data$pnl)
  max_loss <- min(pnl_data$pnl)
  cat(sprintf("%s:\n", model_name))
  cat(sprintf("  Max Gain: $%.2f at spot %.1f\n", 
              max_gain, pnl_data$spot[which.max(pnl_data$pnl)]))
  cat(sprintf("  Max Loss: $%.2f at spot %.1f\n", 
              max_loss, pnl_data$spot[which.min(pnl_data$pnl)]))
}

analyze_pnl(pnl_flat, "Flat IV")
analyze_pnl(pnl_market, "Market IV")
analyze_pnl(pnl_calendar, "Calendar IV")

# ============================================================================
# VISUALIZATION
# ============================================================================
# Plot all three models for comparison
plot(pnl_flat$spot, pnl_flat$pnl, 
     type = "l", col = "gray", lwd = 2, lty = 2,
     ylim = range(pnl_flat$pnl, pnl_market$pnl, pnl_calendar$pnl),
     main = "TLT Double Diagonal: Three Volatility Models ($)",
     xlab = "Spot Price at Short Expiry", ylab = "PnL ($)")
lines(pnl_market$spot, pnl_market$pnl, col = "blue", lwd = 2)
lines(pnl_calendar$spot, pnl_calendar$pnl, col = "red", lwd = 2)
abline(h = 0, lty = 1, col = "black", lwd = 0.5)
abline(v = c(86, 89, 92), lty = 3, col = "darkgreen")
grid()

legend("bottomleft", 
       legend = c(
         "Flat IV (10.9%)",
         "Market IV (from premiums)",
         "Calendar IV (term + skew)"
       ),
       col = c("gray", "blue", "red"), 
       lty = c(2, 1, 1), 
       lwd = 2,
       cex = 0.8,
       bg = "white",
       box.lty = 0)

# Add peak markers
if(nrow(peaks_market) >= 2) {
  points(peaks_market$spot[1], peaks_market$pnl[1], col = "blue", pch = 19, cex = 1.5)
  points(peaks_market$spot[2], peaks_market$pnl[2], col = "blue", pch = 19, cex = 1.5)
}

# ============================================================================
# RETURN RESULTS INVISIBLY
# ============================================================================
invisible(list(
  flat = pnl_flat,
  market = pnl_market,
  calendar = pnl_calendar,
  peaks = list(market = peaks_market),
  ivs = list(
    call_short = iv_call_short,
    put_short = iv_put_short,
    call_long = iv_call_long,
    put_long = iv_put_long
  )
))