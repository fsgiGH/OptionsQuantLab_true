# instruments.R
# Pure instrument definitions - no trading context

#' Create an option instrument
#' @param type "call" or "put"
#' @param strike Strike price
#' @param expiry Expiry date or time-to-expiry in years
#' @param style "european" or "american"
#' @param symbol Optional symbol
#' @param entry_price Price paid/received at trade inception (optional)
#' @param market_iv Implied volatiltiy from market at entry
#' @param multiplier the number of underlying shares controlled by an option, default = 100
make_option <- function(
    type,
    strike,
    expiry,
    style = "european",
    symbol = "UNDERLYING",
    entry_price = NULL,
    market_iv = NULL,
    multiplier = 100
) {
  if (!type %in% c("call", "put")) {
    stop("type must be 'call' or 'put'")
  }
  
  if (!style %in% c("european", "american")) {
    stop("style must be 'european' or 'american'")
  }
  
  # Validate expiry
  if (!inherits(expiry, "Date") && !is.numeric(expiry)) {
    stop("expiry must be Date or numeric (time in years)")
  }
  
  structure(
    list(
      type = "option",
      right = type,
      strike = strike,
      expiry = expiry,
      style = style,
      symbol = symbol,
      entry_price = entry_price,
      market_iv = market_iv, #store market IV if provided
      multiplier = multiplier
    ),
    class = c("option", "instrument")
  )
}

#' Create an underlying instrument
make_underlying <- function(symbol = "UNDERLYING", entry_price = NULL) {
  structure(
    list(
      type = "underlying",
      symbol = symbol,
      entry_price = entry_price
    ),
    class = c("underlying", "instrument")
  )
}

#' Create a cash instrument
make_cash <- function(amount) {
  structure(
    list(
      type = "cash",
      amount = amount
    ),
    class = c("cash", "instrument")
  )
}

#' Check if instrument is expired
#' @param instrument Instrument object
#' @param valuation_date Date to check against
is_expired <- function(instrument, valuation_date) {
  if (!inherits(instrument$expiry, "Date")) {
    return(FALSE)  # Numeric expiry handled in time-to-maturity
  }
  return(valuation_date >= instrument$expiry)
}

# Payoff functions (at expiry)
payoff.instrument <- function(instrument, S_T) {
  UseMethod("payoff.instrument")
}

payoff.instrument.option <- function(instrument, S_T) {
  K <- instrument$strike
  
  if (instrument$right == "call") {
    pmax(S_T - K, 0)
  } else {
    pmax(K - S_T, 0)
  }
}

payoff.instrument.underlying <- function(instrument, S_T) {
  S_T
}

payoff.instrument.cash <- function(instrument, S_T) {
  rep(instrument$amount, length(S_T))
}