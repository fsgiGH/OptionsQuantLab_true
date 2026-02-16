# scratch/iv_calculation_example.R
# Example of IV back-calculation

source("R/optionsquantlab.R")
source("R/instruments.R")
source("R/legs.R")
source("R/volatility.R")
source("R/pricing.R")
source("R/valuation.R")

# Market data at entry
entry_date <- as.Date("2026-01-16")
spot_entry <- 89.72
r <- 0.045
q <- 0.0444

# Create option with entry price (no IV specified)
call_short <- make_option(
  type = "call",
  strike = 92,
  expiry = as.Date("2026-03-20"),
  style = "american",
  entry_price = .465
)

# Calculate implied volatility from entry price
call_short_with_iv <- add_market_iv(
  option = call_short,
  spot = spot_entry,
  r = r,
  q = q,
  valuation_date = entry_date,
  model = "binomial",
  steps = 200
)

print(paste("Current date:", entry_date))
print(paste("Underlying spot price: ", spot_entry))
print(paste("Interest rate: ", r))
print(paste("Dividend yield: ", q))
print("---------------------------------------")
print(paste("option type: ", call_short$type))
print(paste("stike: ", call_short$strike))
print(paste("expiry: ", call_short$expiry))
print(paste("Entry price:", call_short$entry_price))
print(paste("Calculated IV:", call_short_with_iv$market_iv))

# Now you can use this for backtesting

# After your existing code, add:

# Calculate TTM precisely
days_to_expiry <- as.numeric(difftime(call_short$expiry, entry_date, units = "days"))
ttm <- days_to_expiry / 365
cat("\nDays to expiry:", days_to_expiry)
cat("\nTTM in years:", ttm, "\n")

# Test what IV would give exactly 0.46
test_ivs <- seq(0.08, 0.13, by = 0.005)
prices <- sapply(test_ivs, function(iv) {
  price_option(
    instrument = call_short,
    spot = spot_entry,
    vol = iv,
    r = r,
    q = q,
    ttm = ttm,  # Now ttm is defined
    model = "binomial",
    steps = 200
  )
})

results <- data.frame(
  iv = test_ivs,
  price = prices,
  target_diff = prices - 0.46
)
print(results)

# Find which IV gives closest to 0.46
best_idx <- which.min(abs(prices - 0.46))
cat("\nBest IV:", test_ivs[best_idx], "gives price:", prices[best_idx], "\n")

# Test sensitivity to r and q
r_values <- seq(0.04, 0.06, by = 0.005)
q_values <- seq(0.04, 0.05, by = 0.002)

results <- expand.grid(r = r_values, q = q_values)
results$iv <- NA

for(i in 1:nrow(results)) {
  results$iv[i] <- calculate_iv(
    option = call_short,
    spot = 89.72,
    r = results$r[i],
    q = results$q[i],
    ttm = 63/365,
    target_price = 0.465
  )
}

print(results)