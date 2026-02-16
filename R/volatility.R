# volatility.R
# Volatility surface constructors
# All return functions with signature: function(instrument, spot, valuation_date)

#' Flat volatility (constant across all)
make_iv_flat <- function(vol) {
  function(instrument, spot, valuation_date) {
    vol
  }
}

#' Term structure only (vol varies by expiry)
make_iv_term_structure <- function(base_vol, term_function) {
  function(instrument, spot, valuation_date) {
    ttm <- time_to_maturity(instrument$expiry, valuation_date)
    base_vol + term_function(ttm)
  }
}

#' Simple moneyness-based skew
make_iv_skew <- function(atm_vol, skew_factor) {
  function(instrument, spot, valuation_date) {
    moneyness <- instrument$strike / spot
    atm_vol + skew_factor * (moneyness - 1)
  }
}

#' Calendar spread scenario (like your iv_calendar_scenario)
make_iv_calendar <- function(expiry_short, expiry_long, 
                             iv_short, iv_long, skew_long = 0) {
  function(instrument, spot, valuation_date) {
    # Handle both Date and numeric expiry
    this_expiry <- instrument$expiry
    
    if (identical(this_expiry, expiry_short)) {
      return(iv_short)
    } else if (identical(this_expiry, expiry_long)) {
      moneyness <- (spot / instrument$strike) - 1
      return(iv_long + skew_long * moneyness)
    } else {
      # Default to long IV for other expiries
      return(iv_long)
    }
  }
}

#' Full surface from market data (for later)
make_iv_from_market <- function(market_quotes) {
  # Will implement with interpolation later
  function(instrument, spot, valuation_date) {
    # Interpolate from market data
  }
}

# volatility.R - Add this section

# ============================================================================
# IMPLIED VOLATILITY CALCULATION
# ============================================================================

#' Calculate implied volatility from option price
#' 
#' Uses Brent's method to find the volatility that makes the model price
#' match the target market price.
#' 
#' @param option Option instrument (without market_iv)
#' @param spot Current spot price at entry
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param ttm Time to maturity in years
#' @param target_price Market price of the option (usually entry_price)
#' @param model Pricing model ("bs" or "binomial")
#' @param steps Steps for binomial model
#' @param tol Tolerance for root-finding
#' @param max_iter Maximum iterations
#' @return Implied volatility
#' @export
calculate_iv <- function(
    option,
    spot,
    r,
    q,
    ttm,
    target_price,
    model = "binomial",
    steps = 200,
    tol = 1e-6,
    max_iter = 100
) {
  # Objective function: price difference
  price_diff <- function(vol) {
    price_option(
      instrument = option,
      spot = spot,
      vol = vol,
      r = r,
      q = q,
      ttm = ttm,
      model = model,
      steps = steps
    ) - target_price
  }
  
  # Brent's method via uniroot
  # Search bounds: 0.001% to 500% volatility
  result <- uniroot(
    price_diff,
    interval = c(0.0001, 5.0),
    tol = tol,
    maxiter = max_iter
  )
  
  result$root
}

#' Add market IV to an option object
#' 
#' Calculates and stores the implied volatility from the option's entry price.
#' 
#' @param option Option instrument (must have entry_price)
#' @param spot Spot price at entry
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Entry date
#' @param model Pricing model
#' @param steps Steps for binomial
#' @return Option with market_iv field added
#' @export
add_market_iv <- function(
    option,
    spot,
    r,
    q,
    valuation_date,
    model = "binomial",
    steps = 200
) {
  if (is.null(option$entry_price)) {
    stop("Option must have entry_price to calculate implied volatility")
  }
  
  ttm <- time_to_maturity(option$expiry, valuation_date)
  
  iv <- calculate_iv(
    option = option,
    spot = spot,
    r = r,
    q = q,
    ttm = ttm,
    target_price = option$entry_price,
    model = model,
    steps = steps
  )
  
  # Add market_iv to option
  option$market_iv <- iv
  option
}

#' Batch add market IV to multiple options
#' 
#' @param options List of option instruments
#' @param spot Spot price at entry
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Entry date
#' @param model Pricing model
#' @param steps Steps for binomial
#' @return List of options with market_iv added
#' @export
add_market_iv_batch <- function(
    options,
    spot,
    r,
    q,
    valuation_date,
    model = "binomial",
    steps = 200
) {
  lapply(options, function(opt) {
    add_market_iv(opt, spot, r, q, valuation_date, model, steps)
  })
}