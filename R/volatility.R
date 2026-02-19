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

# ============================================================================
# IMPLIED VOLATILITY CALCULATION
# ============================================================================

#' Set global RQuantLib pricing engine parameters
#' @param engine Pricing engine ("CrankNicolson" or "BaroneAdesiWhaley")
#' @param timeSteps Number of time steps for CrankNicolson
#' @param gridPoints Number of grid points for CrankNicolson
#' @export
set_rquantlib_params <- function(engine = "CrankNicolson", 
                                 timeSteps = 150, 
                                 gridPoints = 149) {
  options(
    rquantlib.engine = engine,
    rquantlib.timeSteps = timeSteps,
    rquantlib.gridPoints = gridPoints
  )
  
  # For CrankNicolson, we need to set the parameters differently
  if (engine == "CrankNicolson") {
    # There's no direct setCrankNicolsonParameters export
    # Instead, we'll handle this in the pricing functions
    # For now, just store the parameters
    options(
      rquantlib.cranknicolson.timeSteps = timeSteps,
      rquantlib.cranknicolson.gridPoints = gridPoints
    )
  }
  
  invisible()
}

# Initialize with defaults
set_rquantlib_params()

# R/volatility.R

# R/volatility.R (from your actual codebase)

#' Calculate implied volatility (simplified user interface)
#' @param option Option instrument
#' @param spot Current spot price
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Entry date
#' @return Implied volatility
#' @export
calculate_iv <- function(option, spot, r, q, valuation_date) {
  if (is.null(option$entry_price)) {
    stop("Option must have entry_price to calculate implied volatility")
  }
  
  ttm <- time_to_maturity(option$expiry, valuation_date)
  
  if (option$style == "european") {
    result <- RQuantLib::EuropeanOptionImpliedVolatility(
      type = option$right,
      value = option$entry_price,
      underlying = spot,
      strike = option$strike,
      dividendYield = q,
      riskFreeRate = r,
      maturity = ttm,
      volatility = 0.2
    )
    return(result)
    
  } else {
    # American option - uses engine params from set_rquantlib_params()
    result <- RQuantLib::AmericanOptionImpliedVolatility(
      type = option$right,
      value = option$entry_price,
      underlying = spot,
      strike = option$strike,
      dividendYield = q,
      riskFreeRate = r,
      maturity = ttm,
      volatility = 0.2
    )
    return(result)
  }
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
#' @param model Deprecated. Kept for backward compatibility.
#' @param steps Deprecated. Kept for backward compatibility.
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
  if (!missing(model) || !missing(steps)) {
    warning("The 'model' and 'steps' parameters are deprecated and ignored.")
  }
  
  if (is.null(option$entry_price)) {
    stop("Option must have entry_price to calculate implied volatility")
  }
  
  iv <- calculate_iv(
    option = option,
    spot = spot,
    r = r,
    q = q,
    valuation_date = valuation_date
  )
  
  # Add market_iv to option
  option$market_iv <- iv
  option
}

#' Add market IV to multiple options (batch version)
#' @param options List of option instruments
#' @param spot Spot price at entry
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Entry date
#' @return List of options with market_iv added
#' @export
add_market_iv_batch <- function(options, spot, r, q, valuation_date) {
  lapply(options, function(opt) {
    opt$market_iv <- calculate_iv(opt, spot, r, q, valuation_date)
    opt
  })
}