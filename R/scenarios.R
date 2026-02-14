# scenarios.R
# Price grids, IV shocks, time sweeps (to be implemented).

# Returns a function iv_model(leg, S, valuation_date) that always returns 'vol'
iv_flat_wrapper <- function(vol) {
  function(leg, S, valuation_date) {
    vol
  }
}

iv_calendar_scenario <- function(
    expiry_short,
    expiry_long,
    iv_short,
    iv_long,
    skew_long = 0  # vol change per 10% moneyness, for example
) {
  function(leg, S, valuation_date) {
    option <- leg$instrument
    stopifnot(option$type == "option")
    
    K <- option$K
    T <- option$expiry
    
    if (T == expiry_short) {
      # Front leg IV at valuation_date (even if at expiry, used only before)
      iv_short
    } else if (T == expiry_long) {
      # Back leg IV, possibly skewed by moneyness
      moneyness <- (S / K) - 1
      iv_long + skew_long * moneyness
    } else {
      # Fallback: flat or some default
      iv_long
    }
  }
}
