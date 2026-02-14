source("R/utils.R")
source("R/instruments.R")
source("R/legs.R")
source("R/strategy.R")
source("R/pricing.R")
source("R/greeks.R")
source("R/analysis.R")
source("R/plotting.R")
source("R/time.R")
source("R/scenarios.R")
source("R/greeks_dispatcher.R")

spot <- 89.23
vol  <- 0.109
r    <- 0.036
q    <- 0.00

expiry_short <- as.Date("2026-03-20")
expiry_long <- as.Date("2026-06-18")

# Use
call_short <- make_option(
  type   = "call",
  strike = 92,
  expiry = expiry_short,
  premium = 0.43,
  style   = "american"
)

# Use
put_short <- make_option(
  type   = "put",
  strike = 86,
  expiry = expiry_short,
  premium = .29,
  style   = "american"
)

call_long <- make_option(
  type = "call",
  strike = 89,
  expiry = expiry_long,
  premium = 2.61,
  style = "american"
)

put_long <- make_option(
  type = "put",
  strike = 89,
  expiry = expiry_long,
  premium = 2.50,
  style = "american"
)

valuation_date <- expiry_short

S_eval <- seq(50, 120, by = 1)

leg1 <- make_leg(call_short, quantity = 1, side = "short")
leg2 <- make_leg(put_short,  quantity = 1, side = "short")
leg3 <- make_leg(call_long, quantity = 1, side = "long")
leg4 <- make_leg(put_long, quantity = 1, side = "long")

TLT_dd <- make_strategy(
  name = "TLT double diagonal",
  legs = list(leg1, leg2, leg3, leg4)
)

iv_flat <- iv_flat_wrapper(0.109)

pnl_t1 <- pnl_strategy_at (
  strategy       = TLT_dd,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "binomial",
  iv_model       = iv_flat
)

summary_t1 <- analyze_strategy_at(pnl_t1)

summary_t1$breakevens
summary_t1$max_gain
summary_t1$max_loss

plot_pnl_at_plotly(pnl_t1)

# Add this to your TLT_DD.R script to check

# Calculate IV for each option from its market premium

calculate_implied_vol <- function(option, S, r, q, style = "american") {
  # Use your pricing model to back out IV
  # This is a simplified version - you'd use a root-finder in practice
  
  # For now, let's see what IV would make the model match the premium
  target_premium <- option$premium
  
  # Quick approximation (you'd use uniroot for precision)
  iv_test <- seq(0.05, 0.50, by = 0.001)
  
  if(option$type == "call") {
    prices <- sapply(iv_test, function(iv) {
      # Call your pricing function here
      # price_option(option, S, r, q, iv, style)
    })
  }
  
  # Find iv that gives price closest to target_premium
}



greeks_curve <- greeks_strategy_curve_at(
  strategy       = TLT_dd,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "binomial",
  steps          = 200,
  iv_model       = iv_flat
)

head(greeks_curve)

plot_greek_curve_plotly(greeks_curve, greek = "delta")
plot_greek_curve_plotly(greeks_curve, greek = "gamma")
plot_greek_curve_plotly(greeks_curve, greek = "vega")

#unlinked IV
iv_scn <- iv_calendar_scenario(
  expiry_short   = expiry_short,
  expiry_long    = expiry_long,
  iv_short       = 0.109,
  iv_long        = 0.28,
  skew_long      = 0.10   #e.g. +0.10 vol per +100% moneyness (scaled)
)

pnl_cal_t1 <- pnl_strategy_at (
  strategy       = TLT_dd,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "binomial",
  iv_model       = iv_scn
)

summary_cal_t1 <- analyze_strategy_at(pnl_cal_t1)

summary_cal_t1$breakevens
summary_cal_t1$max_gain
summary_cal_t1$max_loss

plot_pnl_at_plotly(pnl_cal_t1)

greeks_curve <- greeks_strategy_curve_at(
  strategy       = TLT_dd,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "binomial",
  steps          = 200,
  iv_model       = iv_scn
)

head(greeks_curve)

plot_greek_curve_plotly(greeks_curve, greek = "delta")
plot_greek_curve_plotly(greeks_curve, greek = "gamma")
plot_greek_curve_plotly(greeks_curve, greek = "vega")


