# scratch/debug_leg_values.R
# Debug script to trace value_leg calculations

source("R/optionsquantlab.R")

# Your market parameters
spot <- 89.23
r <- 0.036
q <- 0.00

expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Create options (copy from your TLT_DD.R)
call_short <- make_option(
  type = "call", strike = 92, expiry = expiry_short,
  style = "american", entry_price = 0.43
)
put_short <- make_option(
  type = "put", strike = 86, expiry = expiry_short,
  style = "american", entry_price = 0.29
)
call_long <- make_option(
  type = "call", strike = 89, expiry = expiry_long,
  style = "american", entry_price = 2.61
)
put_long <- make_option(
  type = "put", strike = 89, expiry = expiry_long,
  style = "american", entry_price = 2.50
)

# Create legs
leg1 <- make_leg(call_short, quantity = -1)
leg2 <- make_leg(put_short, quantity = -1)
leg3 <- make_leg(call_long, quantity = 1)
leg4 <- make_leg(put_long, quantity = 1)

TLT_dd <- list(
  name = "TLT double diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

valuation_date <- expiry_short

# IV surface
iv_calendar <- make_iv_calendar(
  expiry_short = expiry_short,
  expiry_long = expiry_long,
  iv_short = 0.22,
  iv_long = 0.18,
  skew_long = 0.05
)

# DEBUG: Check each leg's pricing
cat("\n=== DEBUGGING LEG VALUES ===\n")
cat("Valuation date:", as.character(valuation_date), "\n")
cat("Spot = 89\n\n")

for(i in seq_along(TLT_dd$legs)) {
  leg <- TLT_dd$legs[[i]]
  leg_names <- c("short call 92", "short put 86", "long call 89", "long put 89")
  
  cat("\n---", leg_names[i], "---\n")
  
  instr <- leg$instrument
  ttm <- time_to_maturity(instr$expiry, valuation_date)
  vol <- iv_calendar(instr, spot = 89, valuation_date = valuation_date)
  
  cat(sprintf("ttm: %f years\n", ttm))
  cat(sprintf("vol from surface: %f\n", vol))
  
  # Price directly
  direct_price <- price_option(
    instrument = instr,
    spot = 89,
    vol = vol,
    r = r,
    q = q,
    ttm = ttm,
    model = "binomial",
    steps = 200
  )
  cat(sprintf("Direct price_option: %f\n", direct_price))
  
  # Get value_leg
  val <- value_leg(
    leg = leg,
    spot = 89,
    r = r,
    q = q,
    valuation_date = valuation_date,
    pricing_model = "binomial",
    iv_surface = iv_calendar,
    steps = 200
  )
  cat(sprintf("value_leg returns: %f\n", val))
  cat(sprintf("Should be: quantity(%d) * price(%f) = %f\n", 
              leg$quantity, direct_price, leg$quantity * direct_price))
  
  cost <- entry_cost(leg)
  cat(sprintf("entry_cost: %f\n", cost))
  cat(sprintf("pnl_leg: %f\n", val + cost))
}

# Also check total strategy PnL
pnl_calendar <- pnl_strategy_curve(
  strategy = TLT_dd,
  spot_range = seq(70, 90, by = 1),
  r = r,
  q = q,
  valuation_date = valuation_date,
  pricing_model = "binomial",
  iv_surface = iv_calendar,
  steps = 200
)

cat("\n=== STRATEGY PnL ===\n")
print(head(pnl_calendar))