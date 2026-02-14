source("R/utils.R")
source("R/instruments.R")
source("R/legs.R")
source("R/strategy.R")
source("R/pricing.R")
source("R/greeks.R")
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

print(leg_short_put$instrument$K)
print(leg_short_put$instrument$premium)
print(leg_short_put$side)


strategy_syn_long <- make_strategy(
  name = "Synthetic long with premiums",
  legs = list(leg_long_call, leg_short_put)
)

res_payoff <- payoff_strategy_expiry(S_T_display, strategy_syn_long)
res_pnl    <- pnl_strategy_expiry(S_T_display, strategy_syn_long)

par(mfrow = c(1, 2))

plot(S_T_display, res_payoff$total, type = "l",
     main = "Payoff at expiry",
     xlab = "S_T", ylab = "Payoff")
abline(h = 0, col = "grey")

plot(S_T_display, res_pnl$total, type = "l",
     main = "P&L (incl. premiums)",
     xlab = "S_T", ylab = "P&L")
abline(h = 0, col = "grey")

res <- analyze_strategy_expiry(
  strategy = strategy_syn_long,
  S_T_display = S_T_display,
  S_T_analysis = S_T_analysis
)

res$summary

call_60$premium
put_60$premium

pnl_call <- pnl_leg_expiry(S_T_display, leg_long_call)
pnl_put  <- pnl_leg_expiry(S_T_display, leg_short_put)

min(pnl_call)
min(pnl_put)

g <- greeks_strategy_general (
  strategy       = strategy_syn_long,
  spot           = spot,
  r              = r,
  q              = q,
  valuation_date = expiry,
  model          = "bs",
  iv_model       = iv_flat
)

g$total

g_bs <- greeks_strategy(
  strategy = strategy_syn_long,
  spot     = spot,
  vol      = vol,
  r        = r,
  q        = q,
  ttm      = ttm,
  model    = "bs"
)

g_binom <- greeks_strategy(
  strategy = strategy_syn_long,
  spot     = spot,
  vol      = vol,
  r        = r,
  q        = q,
  ttm      = ttm,
  model    = "binomial",
  steps    = 500
)

g_bs$total
g_binom$total

put_AM <- make_option("put", 50, expiry, premium = 0, style = "american")
leg_am <- make_leg(put_AM, 1, "long")
strat  <- make_strategy("Long American put", list(leg_am))

g_am <- greeks_strategy(
  strategy = strat,
  spot     = spot,
  vol      = vol,
  r        = r,
  q        = q,
  ttm      = ttm,
  model    = "binomial"
)

g_am

