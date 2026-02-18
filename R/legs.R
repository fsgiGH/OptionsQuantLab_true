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

#' Entry cost for a leg including commissions
#' @param leg Leg object
#' @param valuation_date Optional date for time-value adjustments
#' @param include_commissions If TRUE, add broker commissions
#' @return Total entry cost in dollars
entry_cost <- function(leg, valuation_date = NULL, include_commissions = TRUE) {
  instr <- leg$instrument
  entry_price <- instr$entry_price %||% 0
  
  # Base cost per share
  cost_per_share <- -leg$quantity * entry_price
  
  # Scale by multiplier if option
  multiplier <- if (instr$type == "option") instr$multiplier else 1
  base_cost <- cost_per_share * multiplier
  
  if (!include_commissions || instr$type != "option") {
    return(base_cost)
  }
  
  # Add commissions
  comm <- get_commissions()
  contracts <- abs(leg$quantity)
  commission <- contracts * comm$per_contract
  
  # Apply per-trade minimum if this is the only leg
  # Note: This is simplified - real per-trade minimum applies to whole order
  if (contracts > 0 && commission < comm$per_trade) {
    commission <- comm$per_trade
  }
  
  # For round trip, commission applied at both entry and exit
  # We add it at entry, and it will be subtracted again at exit
  # So effectively 2× commission for round trip
  if (comm$round_trip) {
    commission <- commission * 2
  }
  
  base_cost - commission  # Commission increases cost (more negative for long, less positive for short)
}

#' PnL for a leg including commissions
#' @param leg Leg object
#' @param spot Current spot price
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Valuation date
#' @param pricing_model Pricing model
#' @param iv_surface Volatility surface
#' @param include_commissions If TRUE, include both entry and exit commissions
#' @return PnL in dollars
pnl_leg <- function(leg, spot, r, q, valuation_date,
                    pricing_model, iv_surface, ...,
                    include_commissions = TRUE) {
  
  current_value <- value_leg(leg, spot, r, q, valuation_date,
                             pricing_model, iv_surface, ...)
  
  # Entry cost already includes entry commissions
  cost <- entry_cost(leg, valuation_date, include_commissions)
  
  if (!include_commissions || leg$instrument$type != "option") {
    return(current_value + cost)
  }
  
  # Add exit commission (another half of round trip)
  comm <- get_commissions()
  contracts <- abs(leg$quantity)
  exit_commission <- contracts * comm$per_contract
  
  if (contracts > 0 && exit_commission < comm$per_trade) {
    exit_commission <- comm$per_trade
  }
  
  # Total PnL = current_value + entry_cost - exit_commission
  current_value + cost - exit_commission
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
  
  # Scale by multiplier
  multiplier <- if (instr$type == "option") instr$multiplier else 1
  leg$quantity * value * multiplier
}