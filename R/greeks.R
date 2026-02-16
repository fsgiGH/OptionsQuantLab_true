library(RQuantLib)

## A. GREEKS CALCULATIONS for exact calculation (single-expiry)

greeks_option <- function(
    option,
    spot,
    vol,
    r,
    q    = 0,
    ttm,
    model = "bs",
    steps = 200,
    h_S   = spot * 0.01,
    h_vol = 0.01,
    h_r   = 0.0001,
    h_t   = 1 / 365
) {
  model <- match.arg(model, c("bs", "binomial"))
  
  if (model == "bs") {
    # RQuantLib analytical Greeks (European only)
    if (option$style == "american") {
      stop("Model 'bs' does not support American options. Use model = 'binomial'.")
    }
    
    res <- RQuantLib::EuropeanOption(
      type          = option$right,
      underlying    = spot,
      strike        = option$K,
      dividendYield = q,
      riskFreeRate  = r,
      maturity      = ttm,
      volatility    = vol
    )
    
    return(list(
      delta = res$delta,
      gamma = res$gamma,
      theta = res$theta,
      vega  = res$vega,
      rho   = res$rho
    ))
  }
  
  # model == "binomial" → finite differences on CRR price
  # Delta
  C_up   <- price_option_binomial_crr(option, spot + h_S, vol, r, q, ttm, steps)
  C_down <- price_option_binomial_crr(option, spot - h_S, vol, r, q, ttm, steps)
  C_0    <- price_option_binomial_crr(option, spot,       vol, r, q, ttm, steps)
  
  delta <- (C_up - C_down) / (2 * h_S)
  gamma <- (C_up - 2 * C_0 + C_down) / (h_S^2)
  
  # Vega (vol bump)
  C_vol_up   <- price_option_binomial_crr(option, spot, vol + h_vol, r, q, ttm, steps)
  C_vol_down <- price_option_binomial_crr(option, spot, vol - h_vol, r, q, ttm, steps)
  vega       <- (C_vol_up - C_vol_down) / (2 * h_vol)
  
  # Rho (rate bump)
  C_r_up   <- price_option_binomial_crr(option, spot, vol, r + h_r, q, ttm, steps)
  C_r_down <- price_option_binomial_crr(option, spot, vol, r - h_r, q, ttm, steps)
  rho      <- (C_r_up - C_r_down) / (2 * h_r)
  
  # Theta (time decay — conventionally ∂C/∂t, often reported as negative)
  C_t_up <- price_option_binomial_crr(option, spot, vol, r, q, ttm + h_t, steps)
  theta  <- (C_t_up - C_0) / h_t
  
  list(
    delta = delta,
    gamma = gamma,
    theta = theta,
    vega  = vega,
    rho   = rho
  )
}

greeks_leg <- function(
    leg,
    spot,
    vol,
    r    = 0,
    q    = 0,
    ttm,
    model = "bs",
    steps = 200
) {
  instr <- leg$instrument
  
  if (instr$type == "option") {
    g <- greeks_option(instr, spot, vol, r, q, ttm, model = model, steps = steps)
  } else if (instr$type == "underlying") {
    # Underlying: delta = quantity, other Greeks = 0
    g <- list(
      delta = leg$quantity,  # quantity already has sign
      gamma = 0,
      theta = 0,
      vega  = 0,
      rho   = 0
    )
  } else {
    stop("Greeks not implemented for instrument type: ", instr$type)
  }
  
  # Apply quantity scaling (no separate sign needed)
  lapply(g, function(x) leg$quantity * x)
}


greeks_strategy <- function(
    strategy,
    spot,
    vol,
    r    = 0,
    q    = 0,
    ttm,
    model = "bs",
    steps = 200
) {
  leg_greeks <- lapply(
    strategy$legs,
    greeks_leg,
    spot  = spot,
    vol   = vol,
    r     = r,
    q     = q,
    ttm   = ttm,
    model = model,
    steps = steps
  )
  
  totals <- list(
    delta = sum(sapply(leg_greeks, `[[`, "delta")),
    gamma = sum(sapply(leg_greeks, `[[`, "gamma")),
    theta = sum(sapply(leg_greeks, `[[`, "theta")),
    vega  = sum(sapply(leg_greeks, `[[`, "vega")),
    rho   = sum(sapply(leg_greeks, `[[`, "rho"))
  )
  
  list(
    legs  = leg_greeks,
    total = totals
  )
}

# Summary
summary_strategy_greeks <- function(greeks) {
  total <- greeks$total
  
  data.frame(
    Greek = c("Delta", "Gamma", "Theta", "Vega", "Rho"),
    Value = c(
      total$delta,
      total$gamma,
      total$theta,
      total$vega,
      total$rho
    )
  )
}




