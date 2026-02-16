# greeks_dispatcher.R
# Dispatcher between single-expiry and time-dependent Greeks

#' General Greek calculator that dispatches to appropriate method
#' 
#' @param strategy Strategy object
#' @param spot Spot price
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Optional valuation date (if NULL, uses single expiry)
#' @param model Pricing model ("bs" or "binomial")
#' @param steps Steps for binomial
#' @param iv_surface Volatility surface function
#' @return List with leg Greeks and totals
greeks_strategy_general <- function(
    strategy,
    spot,
    r,
    q = 0,
    valuation_date = NULL,
    model = "bs",
    steps = 200,
    iv_surface = NULL
) {
  # Extract expiries of option legs
  expiries <- sapply(strategy$legs, function(leg) {
    instr <- leg$instrument
    if (instr$type == "option") instr$expiry else NA
  })
  
  unique_exp <- unique(na.omit(expiries))
  
  # CASE 1: All legs share the same expiry AND no valuation_date
  if (length(unique_exp) == 1 && is.null(valuation_date)) {
    # Single expiry Greeks - use flat IV from surface at ATM
    ttm <- time_to_maturity(unique_exp[[1]], Sys.Date())
    
    # Get a representative volatility
    rep_leg <- strategy$legs[[1]]
    vol <- iv_surface(rep_leg$instrument, spot, Sys.Date())
    
    return(greeks_strategy(
      strategy = strategy,
      spot     = spot,
      vol      = vol,
      r        = r,
      q        = q,
      ttm      = ttm,
      model    = model,
      steps    = steps
    ))
  }
  
  # CASE 2: Multi-expiry OR valuation_date provided
  if (!is.null(valuation_date) || length(unique_exp) > 1) {
    return(greeks_strategy_at(
      strategy       = strategy,
      spot           = spot,
      r              = r,
      q              = q,
      valuation_date = valuation_date %||% Sys.Date(),
      model          = model,
      steps          = steps,
      iv_surface     = iv_surface
    ))
  }
  
  stop("Cannot determine appropriate Greek model. Provide valuation_date or ensure single expiry.")
}