# dispatcher of greeks between the exact single-expiry greeks and the modeled
# time-dependent greeks

greeks_strategy_general <- function(
    strategy,
    spot,
    r,
    q = 0,
    valuation_date = NULL,
    model = "bs",
    steps = 200,
    iv_model = NULL
) {
  # Extract expiries of option legs
  expiries <- sapply(strategy$legs, function(leg) {
    instr <- leg$instrument
    if (instr$type == "option") instr$expiry else NA
  })
  
  unique_exp <- unique(na.omit(expiries))
  
  # CASE 1: All legs share the same expiry AND valuation_date is NULL
  if (length(unique_exp) == 1 && is.null(valuation_date)) {
    # Exact single-expiry Greeks
    ttm <- time_to_maturity(unique_exp, Sys.Date())
    
    if (is.null(iv_model)) {
      stop("For single-expiry Greeks, provide iv_model or vol.")
    }
    
    vol_eff <- iv_model(strategy$legs[[1]], spot, Sys.Date())
    
    return(greeks_strategy(
      strategy = strategy,
      spot     = spot,
      vol      = vol_eff,
      r        = r,
      q        = q,
      ttm      = ttm,
      model    = model,
      steps    = steps
    ))
  }
  
  # CASE 2: Multi-expiry OR valuation_date provided
  if (!is.null(valuation_date)) {
    return(greeks_strategy_at(
      strategy       = strategy,
      spot           = spot,
      r              = r,
      q              = q,
      valuation_date = valuation_date,
      model          = model,
      steps          = steps,
      iv_model       = iv_model
    ))
  }
  
  stop("Cannot determine appropriate Greek model. Provide valuation_date or ensure single expiry.")
}
