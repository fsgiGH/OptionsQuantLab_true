# legs.R
# Position wrapper - quantity sign indicates long/short

#' Create a trading leg
#' @param instrument Instrument object
#' @param quantity Numeric, positive = long, negative = short
make_leg <- function(instrument, quantity = 1) {
  if (!is.numeric(quantity) || length(quantity) != 1) {
    stop("quantity must be a single number")
  }
  
  # Add validation that instrument is actually an instrument object
  if (!inherits(instrument, "instrument")) {
    stop("instrument must be an instrument object created by make_option(), make_underlying(), or make_cash()")
  }
  
  structure(
    list(
      instrument = instrument,
      quantity = quantity
    ),
    class = "leg"
  )
}

#' Entry cost for a leg
#' @param leg Leg object
#' @param valuation_date Optional date for time-value adjustments
#' Entry cost for a leg
#' @param leg Leg object
#' @param valuation_date Optional date for time-value adjustments
entry_cost <- function(leg, valuation_date = NULL) {
  instr <- leg$instrument
  entry_price <- instr$entry_price %||% 0
  
  # Base cost per share
  cost_per_share <- -leg$quantity * entry_price  # Negative = money out (long pays)
  
  # Scale by multiplier if option
  multiplier <- if (instr$type == "option") instr$multiplier else 1
  
  cost_per_share * multiplier
}

#' PnL for a leg
pnl_leg <- function(leg, spot, r, q, valuation_date,
                    pricing_model, iv_surface, ...) {
  current_value <- value_leg(leg, spot, r, q, valuation_date,
                             pricing_model, iv_surface, ...)
  cost <- entry_cost(leg, valuation_date)
  
  current_value + cost  # Both already in dollars
}
#' Current value of a leg
value_leg <- function(leg, spot, r, q, valuation_date, 
                      pricing_model, iv_surface, ...) {
  instr <- leg$instrument
  
  if (is_expired(instr, valuation_date)) {
    value <- payoff.instrument(instr, spot)
  } else {
    ttm <- time_to_maturity(instr$expiry, valuation_date)
    vol <- iv_surface(instr, spot, valuation_date)
    
    value <- price_option(
      instrument = instr,
      spot = spot,
      vol = vol,
      r = r,
      q = q,
      ttm = ttm,
      model = pricing_model,
      ...
    )
  }
  
  # Scale by multiplier HERE
  multiplier <- if (instr$type == "option") instr$multiplier else 1
  leg$quantity * value * multiplier
}
