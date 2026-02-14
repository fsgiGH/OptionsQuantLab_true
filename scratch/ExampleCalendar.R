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

spot <- 60
vol  <- 0.20
r    <- 0.01
q    <- 0.00

expiry_short <- as.Date("2026-01-20")
expiry_long <- as.Date("2026-02-20")

# Use the ATM calls
call_60_near <- make_option(
  type   = "call",
  strike = 60,
  expiry = expiry_short,
  premium = 0.2,
  style   = "european"
)

# Use the ATM calls
call_60_far <- make_option(
  type   = "call",
  strike = 60,
  expiry = expiry_long,
  premium = 1.0,
  style   = "european"
)

valuation_date <- expiry_short

S_eval <- seq(30, 90, by = 1)

leg_short <- make_leg(call_60_near, quantity = 1, side = "short")
leg_long <- make_leg(call_60_far,  quantity = 1, side = "long")

calendar_spread <- make_strategy(
  name = "Calendar spread",
  legs = list(leg_short, leg_long)
)

iv_flat <- iv_flat_wrapper(0.20)

pnl_cal_t1 <- pnl_strategy_at (
  strategy       = calendar_spread,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "bs",
  iv_model       = iv_flat
)

summary_cal_t1 <- analyze_strategy_at(pnl_cal_t1)

summary_cal_t1$breakevens
summary_cal_t1$max_gain
summary_cal_t1$max_loss

plot_pnl_at_plotly(pnl_cal_t1)

greeks_curve <- greeks_strategy_curve_at(
  strategy       = calendar_spread,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "bs",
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
  iv_short       = 0.22,
  iv_long        = 0.28,
  skew_long      = 0.10   #e.g. +0.10 vol per +100% moneyness (scaled)
)

pnl_cal_t1 <- pnl_strategy_at (
  strategy       = calendar_spread,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "bs",
  iv_model       = iv_scn
)

summary_cal_t1 <- analyze_strategy_at(pnl_cal_t1)

summary_cal_t1$breakevens
summary_cal_t1$max_gain
summary_cal_t1$max_loss

plot_pnl_at_plotly(pnl_cal_t1)

greeks_curve <- greeks_strategy_curve_at(
  strategy       = calendar_spread,
  S              = S_eval,
  r              = r,
  q              = q,
  valuation_date = valuation_date,
  model          = "bs",
  steps          = 200,
  iv_model       = iv_scn
)

head(greeks_curve)

plot_greek_curve_plotly(greeks_curve, greek = "delta")
plot_greek_curve_plotly(greeks_curve, greek = "gamma")
plot_greek_curve_plotly(greeks_curve, greek = "vega")


