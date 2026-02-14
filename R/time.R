## Options values and greeks for time-dependent calculations (multiple expirations,
## time before expiration) based on models and not simple exact algebra.

value_option_at <- function(
    option,
    S,                  # numeric vector of underlying prices at evaluation time
    r,
    q = 0,
    valuation_date,
    model = "bs",
    steps = 200,
    iv_model
) {
  stopifnot(option$type == "option")
  
  ttm <- time_to_maturity(option$expiry, valuation_date)
  
  # If option has expired, its value is intrinsic payoff
  if (ttm == 0) {
    # reuse your existing payoff at expiry
    return(payoff_option_expiry(S, option))
  }
  
  # Otherwise, price it as a live option using your existing pricing engine
  sapply(
    S,
    function(s) {
      vol <- iv_model(option, s, valuation_date)
      price_option(
        option = option,
        spot   = s,
        vol    = vol,
        r      = r,
        q      = q,
        ttm    = ttm,
        model  = model,
        steps  = steps
      )
    }
  )
}

value_leg_at <- function(
    leg,
    S,
    r,
    q = 0,
    valuation_date,
    model = "bs",
    steps = 200,
    iv_model
) {
  instr <- leg$instrument
  sign  <- if (leg$side == "long") 1 else -1
  
  if (instr$type == "option") {
    v <- value_option_at(
      option         = instr,
      S              = S,
      r              = r,
      q              = q,
      valuation_date = valuation_date,
      model          = model,
      steps          = steps,
      iv_model       = function(option, s, date) iv_model(leg, s, date)
    )
  } else if (instr$type == "underlying") {
    # For now, assume underlying entry price is 0 (or you can add an entry price later)
    v <- S
  } else {
    stop("Valuation not implemented for instrument type: ", instr$type)
  }
  
  sign * leg$quantity * v
}

value_strategy_at <- function(
    strategy,
    S,
    r,
    q = 0,
    valuation_date,
    model = "bs",
    steps = 200,
    iv_model
) {
  leg_values <- lapply(
    strategy$legs,
    value_leg_at,
    S              = S,
    r              = r,
    q              = q,
    valuation_date = valuation_date,
    model          = model,
    steps          = steps,
    iv_model       = iv_model
  )
  
  total <- Reduce(`+`, leg_values)
  
  list(
    S     = S,
    legs  = leg_values,
    total = total
  )
}

pnl_strategy_at <- function(
    strategy,
    S,
    r,
    q = 0,
    valuation_date,
    model = "bs",
    steps = 200,
    iv_model
) {
  value <- value_strategy_at(
    strategy      = strategy,
    S             = S,
    r             = r,
    q             = q,
    valuation_date = valuation_date,
    model         = model,
    steps         = steps,
    iv_model      = iv_model
  )
  
  # Entry cost is S‑independent (same across the curve)
  leg_costs <- sapply(strategy$legs, entry_cost_leg)
  total_entry_cost <- sum(leg_costs)
  
  total_pnl <- value$total - total_entry_cost
  
  list(
    S     = S,
    total = total_pnl,
    value = value,
    entry_cost = total_entry_cost
  )
}

greeks_strategy_curve_at <- function(
    strategy,
    S,
    r,
    q = 0,
    valuation_date,
    model = "bs",
    steps = 200,
    iv_model
) {
  results <- lapply(
    S,
    function(s) {
      g <- greeks_strategy_at(
        strategy       = strategy,
        spot           = s,
        r              = r,
        q              = q,
        valuation_date = valuation_date,
        model          = model,
        steps          = steps,
        iv_model       = iv_model
      )
      
      c(
        delta = g$total$delta,
        gamma = g$total$gamma,
        theta = g$total$theta,
        vega  = g$total$vega,
        rho   = g$total$rho
      )
    }
  )
  
  mat <- do.call(rbind, results)
  
  data.frame(
    S     = S,
    delta = mat[, "delta"],
    gamma = mat[, "gamma"],
    theta = mat[, "theta"],
    vega  = mat[, "vega"],
    rho   = mat[, "rho"]
  )
}


greeks_strategy_at <- function(
    strategy,
    spot,
    r,
    q = 0,
    valuation_date,
    model = "bs",
    steps = 200,
    iv_model
) {
  leg_greeks <- lapply(
    strategy$legs,
    function(leg) {
      instr <- leg$instrument
      
      if (instr$type == "option") {
        ttm_leg <- time_to_maturity(instr$expiry, valuation_date)
        
        if (ttm_leg == 0) {
          # Expired option: Greeks are zero
          return(list(
            delta = 0,
            gamma = 0,
            theta = 0,
            vega  = 0,
            rho   = 0
          ))
        }
        
        vol_leg <- iv_model(leg, spot, valuation_date)
        
        greeks_leg(
          leg  = leg,
          spot = spot,
          vol  = vol_leg,
          r    = r,
          q    = q,
          ttm  = ttm_leg,
          model = model,
          steps = steps
        )
      } else if (instr$type == "underlying") {
        greeks_leg(
          leg  = leg,
          spot = spot,
          vol  = NA,      # ignored for underlying
          r    = r,
          q    = q,
          ttm  = 0,       # irrelevant for underlying
          model = model,
          steps = steps
        )
      } else {
        stop("Greeks not implemented for instrument type: ", instr$type)
      }
    }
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

