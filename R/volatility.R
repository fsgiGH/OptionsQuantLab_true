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