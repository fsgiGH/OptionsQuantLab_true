# valuation.R
# Strategy valuation at any point in time

#' Value a complete strategy
value_strategy <- function(strategy, spot, r, q, valuation_date,
                           pricing_model = "bs", iv_surface, steps = 200) {
  leg_values <- sapply(strategy$legs, function(leg) {
    value_leg(
      leg = leg,
      spot = spot,
      r = r,
      q = q,
      valuation_date = valuation_date,
      pricing_model = pricing_model,
      iv_surface = iv_surface,
      steps = steps
    )
  })
  
  list(
    by_leg = leg_values,
    total = sum(leg_values)
  )
}

#' PnL of a strategy
pnl_strategy <- function(strategy, spot, r, q, valuation_date,
                         pricing_model = "bs", iv_surface, steps = 200) {
  current_value <- value_strategy(
    strategy = strategy,
    spot = spot,
    r = r,
    q = q,
    valuation_date = valuation_date,
    pricing_model = pricing_model,
    iv_surface = iv_surface,
    steps = steps
  )
  
  entry_costs <- sum(sapply(strategy$legs, entry_cost))
  
  list(
    value = current_value,
    entry_cost = entry_costs,
    pnl = current_value$total + entry_costs  # entry_costs is negative for long positions
  )
}

#' PnL curve across spot prices
pnl_strategy_curve <- function(strategy, spot_range, r, q, valuation_date,
                               pricing_model = "bs", iv_surface, steps = 200) {
  results <- sapply(spot_range, function(s) {
    pnl_strategy(
      strategy = strategy,
      spot = s,
      r = r,
      q = q,
      valuation_date = valuation_date,
      pricing_model = pricing_model,
      iv_surface = iv_surface,
      steps = steps
    )$pnl
  })
  
  data.frame(
    spot = spot_range,
    pnl = results
  )
}

#' Backtesting valuation using stored market IV
#' 
#' Values a strategy using the implied volatilities that were
#' backed out from entry prices. Useful for "what if IV hadn't changed"
#' scenarios.
#' 
#' @param strategy Strategy object with options containing market_iv
#' @param spot_range Spot prices to evaluate
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Valuation date
#' @param pricing_model Pricing model
#' @param steps Steps for binomial
#' @return PnL curve data frame
#' @export
pnl_strategy_backtest <- function(
    strategy,
    spot_range,
    r,
    q,
    valuation_date,
    pricing_model = "binomial",
    steps = 200
) {
  # Create an IV surface that returns stored market IV
  backtest_iv <- function(instrument, spot, date) {
    instrument$market_iv %||% {
      warning("No market_iv found for option, using 0.2")
      0.2
    }
  }
  
  pnl_strategy_curve(
    strategy = strategy,
    spot_range = spot_range,
    r = r,
    q = q,
    valuation_date = valuation_date,
    pricing_model = pricing_model,
    iv_surface = backtest_iv,
    steps = steps
  )
}