source("R/utils.R")
source("R/instruments.R")
source("R/legs.R")
source("R/strategy.R")
source("R/pricing.R")
source("R/greeks.R")
source("R/analysis.R")
source("R/plotting.R")
source("R/time.R")
source("R/greeks_dispatcher.R")

spot <- 60
vol  <- 0.20
r    <- 0.01
q    <- 0.00
ttm  <- 1.0

expiry <- as.Date("2026-12-31")


S_T_display <- seq(50, 150, by = 1)
S_T_analysis <- build_ST_analysis(spot)

# Suppose the ATM call and put each cost 10
call_60 <- make_option(
  type   = "call",
  strike = 60,
  expiry = expiry,
  premium = 12,
  style   = "european"
)

put_60 <- make_option(
  type   = "put",
  strike = 60,
  expiry = expiry,
  premium = 8,
  style   = "european"
)


leg_long_call <- make_leg(call_60, quantity = 1, side = "long")
leg_short_put <- make_leg(put_60,  quantity = 1, side = "short")

strategy_syn_long <- make_strategy(
  name = "Synthetic long with premiums",
  legs = list(leg_long_call, leg_short_put)
)

full <- analyze_strategy_full(
  strategy      = strategy_syn_long,
  spot          = spot,
  vol           = vol,
  r             = r,
  q             = q,
  ttm           = ttm,
  S_T_display   = S_T_display,
  S_T_analysis  = S_T_analysis,
  model         = "bs"
)

full$summary
full$greek_summary

plot_strategy_expiry(full, type = "payoff")
plot_strategy_expiry(full, type = "pnl") 
plot_strategy_expiry(full, type = "greeks", greek = "delta")

