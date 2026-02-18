# scratch/TLT_DD_enhanced.R
# TLT Double Diagonal with multiple volatility models for comparison
# All analysis now uses library functions from analysis.R

# Load required files
source("R/optionsquantlab.R")
source("R/instruments.R")
source("R/legs.R")
source("R/volatility.R")
source("R/pricing.R")
source("R/valuation.R")
source("R/analysis.R")  # Now using analyze_strategy_at for all metrics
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
# CALCULATE IMPLIED VOLATILITIES FROM MARKET PRICES
# ============================================================================
cat("\n=== CALCULATING IMPLIED VOLATILITIES ===\n")

# Calculate IVs and store in option objects
call_short$market_iv <- calculate_iv(call_short, spot, r, q, current_date)
put_short$market_iv <- calculate_iv(put_short, spot, r, q, current_date)
call_long$market_iv <- calculate_iv(call_long, spot, r, q, current_date)
put_long$market_iv <- calculate_iv(put_long, spot, r, q, current_date)

cat(sprintf("Short call (92): IV = %.2f%%\n", call_short$market_iv * 100))
cat(sprintf("Short put  (86): IV = %.2f%%\n", put_short$market_iv * 100))
cat(sprintf("Long call  (89): IV = %.2f%%\n", call_long$market_iv * 100))
cat(sprintf("Long put   (89): IV = %.2f%%\n", put_long$market_iv * 100))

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
short_iv_mean <- (call_short$market_iv + put_short$market_iv) / 2
long_iv_mean <- (call_long$market_iv + put_long$market_iv) / 2
skew_factor <- (call_long$market_iv - put_long$market_iv) / 2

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
# ANALYZE EACH MODEL USING LIBRARY FUNCTIONS
# ============================================================================
cat("\n=== ANALYZING STRATEGIES ===\n")

# Calculate average IV for probability calculations
avg_iv <- (call_short$market_iv + put_short$market_iv + 
             call_long$market_iv + put_long$market_iv) / 4
ttm_to_short <- time_to_maturity(expiry_short, current_date)

# Analyze each model with multiplier = 100
analysis_flat <- analyze_strategy_at(
  pnl_at = pnl_flat,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv,
  multiplier = 100
)

analysis_market <- analyze_strategy_at(
  pnl_at = pnl_market,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv,
  multiplier = 100
)

analysis_calendar <- analyze_strategy_at(
  pnl_at = pnl_calendar,
  spot = spot,
  r = r,
  q = q,
  ttm = ttm_to_short,
  iv = avg_iv,
  multiplier = 100
)

# ============================================================================
# DISPLAY RESULTS
# ============================================================================
cat("\n=== BREAKEVEN ANALYSIS ===\n")
cat("Flat IV breakevens:", paste(round(analysis_flat$breakevens, 2), collapse=", "), "\n")
cat("Market IV breakevens:", paste(round(analysis_market$breakevens, 2), collapse=", "), "\n")
cat("Calendar IV breakevens:", paste(round(analysis_calendar$breakevens, 2), collapse=", "), "\n\n")

cat("\n=== PROBABILITY OF PROFIT ===\n")
cat(sprintf("Flat IV POP: %.1f%%\n", analysis_flat$pop * 100))
cat(sprintf("Market IV POP: %.1f%%\n", analysis_market$pop * 100))
cat(sprintf("Calendar IV POP: %.1f%%\n", analysis_calendar$pop * 100))

cat("\n=== BREAKEVEN PROBABILITIES ===\n")
if(length(analysis_market$breakevens) > 0) {
  cat("Market IV:\n")
  for(i in seq_along(analysis_market$breakevens)) {
    cat(sprintf("  S ≤ %.2f: %.1f%%\n", 
                analysis_market$breakevens[i], 
                analysis_market$breakeven_probabilities[i] * 100))
  }
}

cat("\n=== MAX PROFIT/LOSS ANALYSIS (PER CONTRACT) ===\n")
cat(sprintf("Flat IV:\n  Max Gain: $%.2f at spot %.1f\n  Max Loss: $%.2f at spot %.1f\n",
            analysis_flat$max_gain$value, analysis_flat$max_gain$S,
            analysis_flat$max_loss$value, analysis_flat$max_loss$S))

cat(sprintf("\nMarket IV:\n  Max Gain: $%.2f at spot %.1f\n  Max Loss: $%.2f at spot %.1f\n",
            analysis_market$max_gain$value, analysis_market$max_gain$S,
            analysis_market$max_loss$value, analysis_market$max_loss$S))

cat(sprintf("\nCalendar IV:\n  Max Gain: $%.2f at spot %.1f\n  Max Loss: $%.2f at spot %.1f\n",
            analysis_calendar$max_gain$value, analysis_calendar$max_gain$S,
            analysis_calendar$max_loss$value, analysis_calendar$max_loss$S))

# ============================================================================
# VISUALIZATION
# ============================================================================
# Plot all three models for comparison
plot(pnl_flat$spot, pnl_flat$pnl * 100, 
     type = "l", col = "gray", lwd = 2, lty = 2,
     ylim = range(c(pnl_flat$pnl * 100, pnl_market$pnl * 100, pnl_calendar$pnl * 100)),
     main = "TLT Double Diagonal: Three Volatility Models ($)",
     xlab = "Spot Price at Short Expiry", ylab = "PnL ($)")
lines(pnl_market$spot, pnl_market$pnl * 100, col = "blue", lwd = 2)
lines(pnl_calendar$spot, pnl_calendar$pnl * 100, col = "red", lwd = 2)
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

# ============================================================================
# RETURN RESULTS INVISIBLY
# ============================================================================
invisible(list(
  flat = pnl_flat,
  market = pnl_market,
  calendar = pnl_calendar,
  analysis = list(
    flat = analysis_flat,
    market = analysis_market,
    calendar = analysis_calendar
  ),
  ivs = list(
    call_short = call_short$market_iv,
    put_short = put_short$market_iv,
    call_long = call_long$market_iv,
    put_long = put_long$market_iv
  )
))