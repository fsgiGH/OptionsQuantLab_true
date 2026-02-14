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