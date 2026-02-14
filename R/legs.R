# legs.R
# Leg wrapper: instrument + quantity + long/short + payoff.

# -------------------------------
# Leg constructor
# -------------------------------


make_leg <- function(
    instrument,
    quantity = 1,
    side     = "long"  # "long" or "short"
) {
  if (!side %in% c("long", "short")) {
    stop("side must be 'long' or 'short'")
  }
  
  list(
    instrument = instrument,
    quantity   = quantity,
    side       = side
  )
}

# -------------------------------
# Generic leg payoff
# -------------------------------

payoff_leg_expiry <- function(S_T, leg) {
  instr <- leg$instrument
  
  raw_payoff <- switch(
    instr$type,
    "underlying" = payoff_underlying(S_T, instr),
    "option"     = payoff_option_expiry(S_T, instr),
    "cash"       = payoff_cash(S_T, instr),
    stop("Unknown instrument type: ", instr$type)
  )
  
  sign <- if (leg$side == "long") 1 else -1
  sign * leg$quantity * raw_payoff
}

pnl_leg_expiry <- function(S_T, leg) {
  instr <- leg$instrument
  
  payoff <- payoff_leg_expiry(S_T, leg)
  
  # premium per unit; default to 0 if missing
  premium <- instr$premium %||% 0  # the %||% helper is in utils.R
  
  # cash flow at entry: long pays, short receives
  entry_cf      <- -entry_cost_leg(leg)
  
  # P&L is payoff + entry cash flow (entry_cf is constant over S_T)
  pnl <- payoff + entry_cf
  
  pnl
}

