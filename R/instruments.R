# instruments.R
# Constructors and payoff functions for underlying, options, and cash instruments.

# -------------------------------
# Underlying instrument
# -------------------------------

make_underlying <- function(symbol = "UNDERLYING", premium = 0) {
  list(
    type   = "underlying",
    symbol = symbol,
    premium = premium # price per unit at entry (if relevant)
  )
}

payoff_underlying <- function(S_T, instrument) {
  # S_T: numeric vector of prices at expiry
  # instrument: output of make_underlying()
  stopifnot(instrument$type == "underlying")
  S_T #the payoff of an underlying is simply the S_T values
}

# -------------------------------
# Option instrument (European)
# -------------------------------

make_option <- function(
    type,          # "call" or "put"
    strike,
    expiry,        # can be a Date or numeric (time to expiry)
    symbol = "UNDERLYING",
    premium = 0,  # option price per unit at entry
    style = "european" # "european" or "american"
) {
  if (!type %in% c("call", "put")) {
    stop("type must be 'call' or 'put'")
  }
  
  if (!style %in% c("european", "american")) {
    stop("style must be 'european' or 'american'")
  }
  
  list(
    type   = "option",
    right  = type,
    K      = strike,
    expiry = expiry,
    symbol = symbol,
    premium = premium,
    style  = style
  )
}

payoff_option_expiry <- function(S_T, instrument) {
  # S_T: numeric vector of prices at expiry
  # instrument: output of make_option()
  stopifnot(instrument$type == "option")
  
  K     <- instrument$K
  right <- instrument$right
  
  if (right == "call") {
    p <- pmax(S_T - K, 0)
  } else if (right == "put") {
    p <- pmax(K - S_T, 0)
  } else {
    stop("Unknown option right: ", right)
  }
  
  p
}

# -------------------------------
# Cash instrument
# -------------------------------

make_cash <- function(amount) {
  list(
    type   = "cash",
    amount = amount
  )
}

payoff_cash <- function(S_T, instrument) {
  # S_T present only for interface consistency; not used
  rep(instrument$amount, length(S_T))
}
