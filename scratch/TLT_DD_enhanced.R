# scratch/TLT_DD_enhanced.R
# TLT Double Diagonal - Example of using OptionsQuantLab API
# This script demonstrates proper usage of the library without defining custom functions

# Load the library (in a real package, this would be library(OptionsQuantLab))
source("R/optionsquantlab.R")
source("R/instruments.R")
source("R/legs.R")
source("R/volatility.R")
source("R/pricing.R")
source("R/valuation.R")
source("R/analysis.R")
source("R/plotting.R")

# ============================================================================
# MARKET DATA (from ToS)
# ============================================================================
current_date <- as.Date("2026-01-16")
spot <- 89.72
r <- 0.045      # Interest rate from ToS
q <- 0.0444     # Dividend yield from ToS

expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Option prices (mid prices from market)
call_short_price <- 0.465   # 92 strike
put_short_price <- 0.295    # 86 strike
call_long_price <- 2.80     # 89 strike
put_long_price <- 2.68      # 89 strike

# ============================================================================
# CREATE OPTIONS WITH ENTRY PRICES
# ============================================================================
# Note: multiplier defaults to 100 for options - this is handled at the leg level
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = expiry_short,
  style = "american",
  symbol = "TLT",
  entry_price = call_short_price
)

put_short <- make_option(
  type = "put",
  strike = 86,
  expiry = expiry_short,
  style = "american",
  symbol = "TLT",
  entry_price = put_short_price
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  symbol = "TLT",
  entry_price = call_long_price
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  style = "american",
  symbol = "TLT",
  entry_price = put_long_price
)

# ============================================================================
# CALCULATE IMPLIED VOLATILITIES FROM MARKET PRICES
# ============================================================================
cat("\n=== CALCULATING IMPLIED VOLATILITIES ===\n")

# Calculate IVs and store them in the option objects
# This adds the 'market_iv' field to each option
call_short <- add_market_iv(call_short, spot, r, q, current_date)
put_short <- add_market_iv(put_short, spot, r, q, current_date)
call_long <- add_market_iv(call_long, spot, r, q, current_date)
put_long <- add_market_iv(put_long, spot, r, q, current_date)

cat(sprintf("Short call (92): IV = %.2f%%\n", call_short$market_iv * 100))
cat(sprintf("Short put  (86): IV = %.2f%%\n", put_short$market_iv * 100))
cat(sprintf("Long call  (89): IV = %.2f%%\n", call_long$market_iv * 100))
cat(sprintf("Long put   (89): IV = %.2f%%\n", put_long$market_iv * 100))

# ============================================================================
# CREATE LEGS AND STRATEGY
# ============================================================================
# Quantity sign indicates direction: positive = long, negative = short
leg1 <- make_leg(call_short, quantity = -1)  # short call
leg2 <- make_leg(put_short, quantity = -1)   # short put
leg3 <- make_leg(call_long, quantity = 1)    # long call
leg4 <- make_leg(put_long, quantity = 1)     # long put

# Create strategy as a simple list with legs
TLT_dd <- list(
  name = "TLT Double Diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

# Calculate total entry cost (should be negative = net debit)
total_entry_cost <- sum(sapply(TLT_dd$legs, entry_cost))
cat(sprintf("\nTotal entry cost (net debit): $%.2f\n", total_entry_cost))

# ============================================================================
# DEFINE THREE VOLATILITY MODELS FOR COMPARISON
# ============================================================================

# Model 1: Flat IV (all options same vol - simplest)
iv_flat <- make_iv_flat(0.109)  # 10.9% from TWS chart

# Model 2: Market IV (use IVs backed out from premiums)
# This creates a custom IV surface that returns each option's stored market_iv
iv_market <- function(instrument, spot, date) {
  if (instrument$type == "option") {
    instrument$market_iv %||% 0.20  # fallback
  } else {
    0  # non-options don't need IV
  }
}

# Model 3: Term structure + skew (using calculated IVs)
short_iv_mean <- (call_short$market_iv + put_short$market_iv) / 2
long_iv_mean <- (call_long$market_iv + put_long$market_iv) / 2
# Approximate skew factor from the difference between call and put IVs
skew_factor <- (call_long$market_iv - put_long$market_iv) * 10  # Scale for moneyness sensitivity

iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = short_iv_mean,
  iv_long = long_iv_mean,
  skew_long = skew_factor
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

# ============================================================================
# ANALYZE EACH MODEL USING LIBRARY FUNCTIONS
# ============================================================================
cat("\n=== ANALYZING STRATEGIES ===\n")

# Calculate average IV for probability calculations
# This is a simplification - ideally we'd use a weighted average by vega
avg_iv <- (call_short$market_iv + put_short$market_iv + 
             call_long$market_iv + put_long$market_iv) / 4
ttm_to_short <- time_to_maturity(expiry_short, current_date)

# Analyze each model
analysis_flat <- analyze_strategy_at(
  pnl_at = pnl_flat,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv
)

analysis_market <- analyze_strategy_at(
  pnl_at = pnl_market,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv
)

analysis_calendar <- analyze_strategy_at(
  pnl_at = pnl_calendar,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv
)

# ============================================================================
# DISPLAY RESULTS
# ============================================================================
cat("\n", paste(rep("=", 60), collapse = ""), "\n")
cat("                    TLT DOUBLE DIAGONAL ANALYSIS\n")
cat(paste(rep("=", 60), collapse = ""), "\n\n")

cat(sprintf("Valuation Date: %s (short expiry)\n", valuation_date))
cat(sprintf("Current Spot: $%.2f\n", spot))
cat(sprintf("Risk-free rate: %.2f%%\n", r * 100))
cat(sprintf("Dividend yield: %.2f%%\n", q * 100))
cat(sprintf("Net Debit (Entry Cost): $%.2f\n\n", total_entry_cost))

cat("=== BREAKEVEN ANALYSIS ===\n")
cat("Flat IV breakevens:", 
    if(length(analysis_flat$breakevens) > 0) 
      paste(sprintf("$%.2f", analysis_flat$breakevens), collapse=", ") 
    else "None", "\n")
cat("Market IV breakevens:", 
    if(length(analysis_market$breakevens) > 0) 
      paste(sprintf("$%.2f", analysis_market$breakevens), collapse=", ") 
    else "None", "\n")
cat("Calendar IV breakevens:", 
    if(length(analysis_calendar$breakevens) > 0) 
      paste(sprintf("$%.2f", analysis_calendar$breakevens), collapse=", ") 
    else "None", "\n\n")

cat("=== PROBABILITY OF PROFIT ===\n")
cat(sprintf("Flat IV POP: %.1f%%\n", analysis_flat$pop * 100))
cat(sprintf("Market IV POP: %.1f%%\n", analysis_market$pop * 100))
cat(sprintf("Calendar IV POP: %.1f%%\n\n", analysis_calendar$pop * 100))

cat("=== MAX PROFIT/LOSS ANALYSIS ===\n")
cat(sprintf("Flat IV:\n  Max Gain: $%.2f at spot $%.1f\n  Max Loss: $%.2f at spot $%.1f\n",
            analysis_flat$max_gain$value, analysis_flat$max_gain$S,
            analysis_flat$max_loss$value, analysis_flat$max_loss$S))

cat(sprintf("\nMarket IV:\n  Max Gain: $%.2f at spot $%.1f\n  Max Loss: $%.2f at spot $%.1f\n",
            analysis_market$max_gain$value, analysis_market$max_gain$S,
            analysis_market$max_loss$value, analysis_market$max_loss$S))

cat(sprintf("\nCalendar IV:\n  Max Gain: $%.2f at spot $%.1f\n  Max Loss: $%.2f at spot $%.1f\n\n",
            analysis_calendar$max_gain$value, analysis_calendar$max_gain$S,
            analysis_calendar$max_loss$value, analysis_calendar$max_loss$S))

# ============================================================================
# VALIDATION AGAINST EXPECTED VALUES
# ============================================================================
cat("=== VALIDATION ===\n")
cat("Expected values (from ToS):\n")
cat("  Max Gain: ~$20\n")
cat("  Max Loss: ~-$172\n")
cat("  Net Debit: -$472 (4 contracts × ~$1.18 average premium × 100)\n\n")

cat("After refactoring, PnL values should now be in the correct dollar range.\n")

# ============================================================================
# VISUALIZATION
# ============================================================================
# Plot all three models for comparison
plot(pnl_flat$spot, pnl_flat$pnl, 
     type = "l", col = "gray", lwd = 2, lty = 2,
     ylim = range(c(pnl_flat$pnl, pnl_market$pnl, pnl_calendar$pnl)),
     main = "TLT Double Diagonal: Three Volatility Models",
     xlab = "Spot Price at Short Expiry ($)", ylab = "PnL ($)")
lines(pnl_market$spot, pnl_market$pnl, col = "blue", lwd = 2)
lines(pnl_calendar$spot, pnl_calendar$pnl, col = "red", lwd = 2)
abline(h = 0, lty = 1, col = "black", lwd = 0.5)
abline(v = c(86, 89, 92), lty = 3, col = "darkgreen")
grid()

legend("bottomright", 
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

# Add text annotations for strikes
text(86, min(pnl_flat$pnl), "86", pos = 1, col = "darkgreen", cex = 0.8)
text(89, min(pnl_flat$pnl), "89", pos = 1, col = "darkgreen", cex = 0.8)
text(92, min(pnl_flat$pnl), "92", pos = 1, col = "darkgreen", cex = 0.8)

# ============================================================================
# ADDITIONAL ANALYSIS: BACKTEST WITH CONSTANT IV
# ============================================================================
# This shows what PnL would be if IV hadn't changed since entry
cat("\n=== BACKTEST ANALYSIS (Constant IV) ===\n")
cat("This shows PnL if implied volatilities had remained at entry levels.\n")

pnl_backtest <- pnl_strategy_backtest(
  strategy = TLT_dd,
  spot_range = spot_range,
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "american"
)

analysis_backtest <- analyze_strategy_at(
  pnl_at = pnl_backtest,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv
)

cat(sprintf("Backtest Max Gain: $%.2f\n", analysis_backtest$max_gain$value))
cat(sprintf("Backtest Max Loss: $%.2f\n", analysis_backtest$max_loss$value))

# Add backtest line to plot (optional - uncomment to add)
# lines(pnl_backtest$spot, pnl_backtest$pnl, col = "purple", lwd = 2, lty = 3)
# legend("bottomleft", legend = "Backtest (constant IV)", col = "purple", lty = 3, lwd = 2, cex = 0.8, bg = "white")

# ============================================================================
# RETURN RESULTS INVISIBLY
# ============================================================================
cat("\n=== SCRIPT COMPLETE ===\n")

# Return results invisibly for further analysis if needed
invisible(list(
  strategy = TLT_dd,
  pnl = list(
    flat = pnl_flat,
    market = pnl_market,
    calendar = pnl_calendar,
    backtest = pnl_backtest
  ),
  analysis = list(
    flat = analysis_flat,
    market = analysis_market,
    calendar = analysis_calendar,
    backtest = analysis_backtest
  ),
  ivs = list(
    call_short = call_short$market_iv,
    put_short = put_short$market_iv,
    call_long = call_long$market_iv,
    put_long = put_long$market_iv
  ),
  entry_cost = total_entry_cost
))

# In TLT_DD_enhanced.R, replace the convexity section with:

# ============================================================================
# CONVEXITY ANALYSIS
# ============================================================================
cat("\n", paste(rep("=", 60), collapse = ""), "\n")
cat("                    CONVEXITY ANALYSIS\n")
cat(paste(rep("=", 60), collapse = ""), "\n\n")

# Run enhanced analysis with convexity metrics (gamma curve auto-calculated)
analysis_market <- analyze_strategy_at(
  pnl_at = pnl_market,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv,
  strategy = TLT_dd,              # Provide strategy for gamma calculation
  valuation_date = valuation_date,  # Needed for gamma
  pricing_model = "american",
  iv_surface = iv_market,
  steps = 500                      # More steps for accurate gamma near expiry
)

# Display convexity metrics
cat("\n=== CONVEXITY METRICS ===\n")
cat(sprintf("Total Convexity Index (TCI): %.4f\n", analysis_market$convexity$tci))
cat(sprintf("Center Concavity Index (CCI): %.4f\n", analysis_market$convexity$cci))
cat(sprintf("Max Gamma: %.4f\n", analysis_market$convexity$max_gamma))
cat(sprintf("Min Gamma: %.4f\n", analysis_market$convexity$min_gamma))
cat(sprintf("Average Absolute Gamma: %.4f\n", analysis_market$convexity$avg_abs_gamma))
cat(sprintf("Convexity Range: %.4f\n", analysis_market$convexity$convexity_range))

if(length(analysis_market$convexity$gamma_neutral_points) > 0) {
  cat("Gamma-neutral points:", 
      paste(sprintf("$%.2f", analysis_market$convexity$gamma_neutral_points), 
            collapse=", "), "\n")
}