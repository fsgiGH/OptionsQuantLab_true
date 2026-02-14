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
entry_cost <- function(leg, valuation_date = NULL) {
  instr <- leg$instrument
  entry_price <- instr$entry_price %||% 0
  
  # Could add time value of money here if entry_date stored
  # For now, simple:
  -leg$quantity * entry_price  # Negative = money out (long pays)
}

#' Current value of a leg
value_leg <- function(leg, spot, r, q, valuation_date, 
                      pricing_model, iv_surface, ...) {
  instr <- leg$instrument
  
  if (is_expired(instr, valuation_date)) {
    # Use payoff at expiry
    value <- payoff.instrument(instr, spot)
  } else {
    # Use pricing model
    ttm <- time_to_maturity(instr$expiry, valuation_date)
    
    # Get volatility from surface (now takes instrument directly)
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
  
  leg$quantity * value
}

#' PnL for a leg
pnl_leg <- function(leg, spot, r, q, valuation_date,
                    pricing_model, iv_surface, ...) {
  current_value <- value_leg(leg, spot, r, q, valuation_date,
                             pricing_model, iv_surface, ...)
  cost <- entry_cost(leg, valuation_date)
  
  current_value + cost  # PnL = current_value - entry_cost
}