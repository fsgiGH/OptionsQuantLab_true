# scenarios.R
# Scenario generators for volatility surfaces and price grids
# These functions create scenarios that can be used with our IV surface architecture

# ============================================================================
# VOLATILITY SCENARIOS (Compatibility layer with old code)
# ============================================================================

#' Create a flat volatility scenario (compatibility wrapper)
#' @param vol Constant volatility value
#' @return A volatility surface function compatible with new architecture
#' @export
scenario_iv_flat <- function(vol) {
  make_iv_flat(vol)
}

#' Create a term structure volatility scenario
#' @param base_vol Base volatility level
#' @param term_function Function of time-to-maturity returning adjustment
#' @return A volatility surface function
#' @export
scenario_iv_term <- function(base_vol, term_function) {
  make_iv_term_structure(base_vol, term_function)
}

#' Create a skew volatility scenario
#' @param atm_vol At-the-money volatility
#' @param skew_factor Sensitivity to moneyness (negative for typical equity skew)
#' @return A volatility surface function
#' @export
scenario_iv_skew <- function(atm_vol, skew_factor) {
  make_iv_skew(atm_vol, skew_factor)
}

#' Create a calendar spread volatility scenario
#' @param expiry_short Short expiry date
#' @param expiry_long Long expiry date
#' @param iv_short Volatility for short-dated options
#' @param iv_long Base volatility for long-dated options
#' @param skew_long Skew adjustment for long-dated options
#' @return A volatility surface function specialized for calendar spreads
#' @export
scenario_iv_calendar <- function(expiry_short, expiry_long, 
                                 iv_short, iv_long, skew_long = 0) {
  make_iv_calendar(expiry_short, expiry_long, iv_short, iv_long, skew_long)
}

#' Create a scenario with different IVs for each leg (from market data)
#' @param leg_ivs List of (leg_index, iv) pairs
#' @return A volatility surface function that returns specific IVs for specific legs
#' @export
scenario_iv_leg_specific <- function(leg_ivs) {
  function(instrument, spot, valuation_date) {
    # This is a simplified version - in practice you'd need to identify
    # which leg this instrument belongs to
    warning("leg-specific IV requires instrument identification - using flat 0.2")
    0.2
  }
}

# ============================================================================
# PRICE GRID SCENARIOS
# ============================================================================

#' Create a spot price grid for analysis
#' @param spot Current spot price
#' @param range_pct Percentage range around spot (e.g., 0.3 = ±30%)
#' @param n_points Number of points in grid
#' @return Numeric vector of spot prices
#' @export
grid_spot_relative <- function(spot, range_pct = 0.3, n_points = 100) {
  seq(spot * (1 - range_pct), spot * (1 + range_pct), length.out = n_points)
}

#' Create a spot price grid with fixed bounds
#' @param min_spot Minimum spot price
#' @param max_spot Maximum spot price
#' @param n_points Number of points in grid
#' @return Numeric vector of spot prices
#' @export
grid_spot_absolute <- function(min_spot, max_spot, n_points = 100) {
  seq(min_spot, max_spot, length.out = n_points)
}

# ============================================================================
# TIME SCENARIOS
# ============================================================================

#' Create a sequence of valuation dates for time decay analysis
#' @param from_date Start date
#' @param to_date End date
#' @param by Step size (e.g., "1 day", "1 week", "1 month")
#' @return Vector of Date objects
#' @export
scenario_dates <- function(from_date, to_date, by = "1 day") {
  seq.Date(from_date, to_date, by = by)
}

#' Create a theta decay scenario (time decay with fixed spot)
#' @param strategy Strategy to analyze
#' @param spot Fixed spot price
#' @param dates Vector of valuation dates
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param pricing_model "bs" or "binomial"
#' @param iv_surface Volatility surface
#' @param steps Steps for binomial
#' @return Data frame with dates and PnL
#' @export
scenario_theta_decay <- function(strategy, spot, dates, r, q,
                                 pricing_model = "binomial",
                                 iv_surface, steps = 200) {
  
  pnl_over_time <- sapply(dates, function(d) {
    pnl_strategy_curve(
      strategy = strategy,
      spot_range = spot,
      r = r,
      q = q,
      valuation_date = d,
      pricing_model = pricing_model,
      iv_surface = iv_surface,
      steps = steps
    )$pnl[1]  # Only one spot value
  })
  
  data.frame(
    date = dates,
    pnl = pnl_over_time,
    theta = c(NA, diff(pnl_over_time))  # Approximate theta as daily change
  )
}

# ============================================================================
# VOLATILITY SHOCK SCENARIOS
# ============================================================================

#' Apply a parallel shift to a volatility surface
#' @param base_surface Original volatility surface
#' @param shift Amount to add to all volatilities
#' @return New volatility surface with shift applied
#' @export
scenario_vol_shift <- function(base_surface, shift) {
  function(instrument, spot, valuation_date) {
    base_surface(instrument, spot, valuation_date) + shift
  }
}

#' Apply a volatility ramp (vol increases with spot move)
#' @param base_surface Original volatility surface
#' @param ramp_factor Sensitivity: vol change per 1% spot move
#' @return New volatility surface with ramp
#' @export
scenario_vol_ramp <- function(base_surface, ramp_factor) {
  function(instrument, spot, valuation_date) {
    base_vol <- base_surface(instrument, spot, valuation_date)
    # This is simplified - you'd need a reference spot
    base_vol + ramp_factor * (spot / 100 - 1)  # Example: 1% spot move → ramp_factor change
  }
}

# ============================================================================
# BACKWARD COMPATIBILITY (for old scripts)
# ============================================================================

# These functions match the old interface from original scenarios.R
# but delegate to the new implementations

#' Old-style flat IV wrapper (kept for backward compatibility)
#' @param vol Constant volatility
#' @return Function with old signature (leg, S, valuation_date)
#' @export
iv_flat_wrapper <- function(vol) {
  iv_surface <- make_iv_flat(vol)
  function(leg, S, valuation_date) {
    iv_surface(leg$instrument, S, valuation_date)
  }
}

#' Old-style calendar scenario (kept for backward compatibility)
#' @param expiry_short Short expiry
#' @param expiry_long Long expiry
#' @param iv_short Short-dated IV
#' @param iv_long Long-dated IV
#' @param skew_long Skew for long-dated
#' @return Function with old signature
#' @export
iv_calendar_scenario <- function(expiry_short, expiry_long,
                                 iv_short, iv_long, skew_long = 0) {
  iv_surface <- make_iv_calendar(expiry_short, expiry_long,
                                 iv_short, iv_long, skew_long)
  function(leg, S, valuation_date) {
    iv_surface(leg$instrument, S, valuation_date)
  }
}