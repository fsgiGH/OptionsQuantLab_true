# Wrapper function for full analysis

analyze_strategy_full <- function(
    strategy,
    spot,
    vol,
    r,
    q,
    ttm,
    S_T_display,
    S_T_analysis,
    model = "bs",
    steps = 200
) {
  # Payoff and P&L
  payoff <- payoff_strategy_expiry(S_T_display, strategy)
  pnl    <- pnl_strategy_expiry(S_T_display, strategy)
  
  # Summary (breakeven, max gain/loss)
  summary <- summary_strategy(S_T_analysis, strategy)
  
  # Greeks
  greeks <- greeks_strategy(
    strategy = strategy,
    spot     = spot,
    vol      = vol,
    r        = r,
    q        = q,
    ttm      = ttm,
    model    = model,
    steps    = steps
  )
  
  greek_summary <- summary_strategy_greeks(greeks)
  
  list(
    payoff         = payoff,
    pnl            = pnl,
    summary        = summary,
    greeks         = greeks,
    greek_summary  = greek_summary,
    inputs = list(
      spot = spot,
      vol  = vol,
      r    = r,
      q    = q,
      ttm  = ttm,
      model = model,
      steps = steps
    )
  )
}

# R/analysis.R - Updated analyze_strategy_at with convexity metrics

#' Analyze PnL curve from pnl_strategy_curve output with convexity metrics
#' @param pnl_at Output from pnl_strategy_curve (PnL already in dollars)
#' @param spot Current spot price (for probability calculation)
#' @param r Risk-free rate (for probability calculation)
#' @param q Dividend yield (for probability calculation)
#' @param ttm Time to maturity in years (for probability calculation)
#' @param iv Implied volatility (for probability calculation)
#' @param gamma_curve Optional pre-calculated gamma curve. If NULL and strategy is provided, will calculate.
#' @param strategy Optional strategy object (needed if gamma_curve not provided)
#' @param valuation_date Valuation date (needed if gamma_curve not provided)
#' @param pricing_model Pricing model (needed if gamma_curve not provided)
#' @param iv_surface Volatility surface (needed if gamma_curve not provided)
#' @param steps Steps for binomial model (needed if gamma_curve not provided)
#' @param left_tail_pct Percentile for left tail definition (default 0.25)
#' @param right_tail_pct Percentile for right tail definition (default 0.75)
#' @param center_pct Range around spot for center definition (default 0.10)
#' @return List with breakevens, max gain/loss, probability analysis, and convexity metrics
#' @export
analyze_strategy_at <- function(
    pnl_at, 
    spot = NULL, 
    r = NULL, 
    q = NULL, 
    ttm = NULL, 
    iv = NULL,
    gamma_curve = NULL,
    strategy = NULL,
    valuation_date = NULL,
    pricing_model = "bs",
    iv_surface = NULL,
    steps = 200,
    left_tail_pct = 0.25,
    right_tail_pct = 0.75,
    center_pct = 0.10
) {
  
  S   <- pnl_at$spot
  pnl <- pnl_at$pnl  # pnl is already in dollars
  
  # Max profit / loss on the grid
  max_gain_value <- max(pnl)
  max_gain_S     <- S[which.max(pnl)]
  
  max_loss_value <- min(pnl)
  max_loss_S     <- S[which.min(pnl)]
  
  # Breakevens (approximate): sign changes in pnl(S)
  be_points <- c()
  for (i in seq_along(S)[-length(S)]) {
    P1 <- pnl[i]
    P2 <- pnl[i + 1]
    if (P1 == 0) {
      be_points <- c(be_points, S[i])
    } else if (P1 * P2 < 0) {
      S1 <- S[i]; S2 <- S[i + 1]
      # linear interpolation for root
      S_be <- S1 + (0 - P1) * (S2 - S1) / (P2 - P1)
      be_points <- c(be_points, S_be)
    }
  }
  
  # Clean breakevens - remove any Inf/NA and sort
  be_points <- be_points[is.finite(be_points)]
  breakevens <- sort(unique(be_points))
  
  # ==========================================================================
  # PROBABILITY OF PROFIT CALCULATION
  # ==========================================================================
  pop <- NA
  breakeven_probs <- rep(NA, length(breakevens))
  
  # Only calculate probabilities if we have all required parameters AND valid breakevens
  if (!is.null(spot) && !is.null(r) && !is.null(q) && !is.null(ttm) && !is.null(iv) && 
      is.numeric(spot) && is.numeric(r) && is.numeric(q) && is.numeric(ttm) && is.numeric(iv)) {
    
    # Calculate lognormal distribution parameters
    mu <- (r - q - 0.5 * iv^2) * ttm
    sigma <- iv * sqrt(ttm)
    
    # Only proceed if we have valid breakevens
    if (length(breakevens) > 0) {
      # Calculate cumulative probabilities at breakeven points
      breakeven_probs <- plnorm(breakevens, meanlog = log(spot) + mu, sdlog = sigma)
      
      # Determine PnL sign pattern between breakevens
      if (length(breakevens) >= 2) {
        # Evaluate sign at the midpoint of each interval
        signs <- c()
        
        # Before first breakeven
        test_point <- (min(S) + breakevens[1]) / 2
        pnl_test <- approx(S, pnl, xout = test_point, rule = 2)$y
        signs <- c(signs, sign(pnl_test))
        
        # Between breakevens
        for (i in 1:(length(breakevens)-1)) {
          test_point <- (breakevens[i] + breakevens[i+1]) / 2
          pnl_test <- approx(S, pnl, xout = test_point, rule = 2)$y
          signs <- c(signs, sign(pnl_test))
        }
        
        # After last breakeven
        test_point <- (breakevens[length(breakevens)] + max(S)) / 2
        pnl_test <- approx(S, pnl, xout = test_point, rule = 2)$y
        signs <- c(signs, sign(pnl_test))
        
        # Calculate POP by summing probabilities of positive intervals
        pop <- 0
        
        # Interval before first breakeven
        if (signs[1] > 0) {
          pop <- pop + breakeven_probs[1]
        }
        
        # Intervals between breakevens
        for (i in 1:(length(breakevens)-1)) {
          if (signs[i+1] > 0) {
            pop <- pop + (breakeven_probs[i+1] - breakeven_probs[i])
          }
        }
        
        # Interval after last breakeven
        if (signs[length(signs)] > 0) {
          pop <- pop + (1 - breakeven_probs[length(breakevens)])
        }
      } else if (length(breakevens) == 1) {
        # Only one breakeven - check before and after
        test_before <- (min(S) + breakevens[1]) / 2
        test_after <- (breakevens[1] + max(S)) / 2
        
        pnl_before <- approx(S, pnl, xout = test_before, rule = 2)$y
        pnl_after <- approx(S, pnl, xout = test_after, rule = 2)$y
        
        pop <- 0
        if (pnl_before > 0) pop <- pop + breakeven_probs[1]
        if (pnl_after > 0) pop <- pop + (1 - breakeven_probs[1])
      }
    }
  }
  
  # ==========================================================================
  # CONVEXITY METRICS
  # ==========================================================================
  convexity <- list()
  
  # Calculate gamma curve if not provided but strategy is available
  if (is.null(gamma_curve) && !is.null(strategy) && !is.null(valuation_date) && !is.null(iv_surface)) {
    gamma_curve <- gamma_strategy_curve(
      strategy = strategy,
      spot_range = S,  # Use same spot range as pnl_at
      r = r,
      q = q,
      valuation_date = valuation_date,
      pricing_model = pricing_model,
      iv_surface = iv_surface,
      steps = steps
    )
  }
  
  if (!is.null(gamma_curve)) {
    G <- gamma_curve$gamma
    S_gamma <- gamma_curve$spot
    
    # Define tail regions based on percentiles of the spot range
    left_tail_threshold <- quantile(S_gamma, left_tail_pct)
    right_tail_threshold <- quantile(S_gamma, right_tail_pct)
    
    # Define center region around current spot (if provided)
    if (!is.null(spot)) {
      center_lower <- spot * (1 - center_pct)
      center_upper <- spot * (1 + center_pct)
      center_idx <- which(S_gamma >= center_lower & S_gamma <= center_upper)
    } else {
      # If no spot provided, use middle 10% of range
      center_lower <- quantile(S_gamma, 0.45)
      center_upper <- quantile(S_gamma, 0.55)
      center_idx <- which(S_gamma >= center_lower & S_gamma <= center_upper)
    }
    
    # Extract gamma values for each region
    left_tail_idx <- which(S_gamma <= left_tail_threshold)
    right_tail_idx <- which(S_gamma >= right_tail_threshold)
    
    # Calculate metrics
    gamma_left_tail <- if(length(left_tail_idx) > 0) mean(G[left_tail_idx], na.rm = TRUE) else NA
    gamma_right_tail <- if(length(right_tail_idx) > 0) mean(G[right_tail_idx], na.rm = TRUE) else NA
    gamma_center <- if(length(center_idx) > 0) G[center_idx] else NA
    
    # Total Convexity Index (TCI) = average of tail gammas
    tci <- (gamma_left_tail + gamma_right_tail) / 2
    
    # Center Concavity Index (CCI) = absolute minimum gamma in center region
    cci <- if(length(center_idx) > 0) abs(min(gamma_center, na.rm = TRUE)) else NA
    
    # Additional convexity metrics
    max_gamma <- max(G, na.rm = TRUE)
    min_gamma <- min(G, na.rm = TRUE)
    avg_abs_gamma <- mean(abs(G), na.rm = TRUE)
    convexity_range <- max_gamma - min_gamma
    
    # Gamma-neutral points (where gamma crosses zero)
    gamma_neutral <- c()
    for (i in seq_along(S_gamma)[-length(S_gamma)]) {
      g1 <- G[i]
      g2 <- G[i + 1]
      
      if (g1 == 0) {
        gamma_neutral <- c(gamma_neutral, S_gamma[i])
      } else if (g1 * g2 < 0) {
        S_neutral <- S_gamma[i] + (0 - g1) * (S_gamma[i + 1] - S_gamma[i]) / (g2 - g1)
        gamma_neutral <- c(gamma_neutral, S_neutral)
      }
    }
    
    convexity <- list(
      tci = tci,                                  # Total Convexity Index
      cci = cci,                                  # Center Concavity Index
      gamma_left_tail = gamma_left_tail,           # Average gamma in left tail
      gamma_right_tail = gamma_right_tail,         # Average gamma in right tail
      gamma_center_min = if(length(center_idx) > 0) min(gamma_center) else NA,
      gamma_center_max = if(length(center_idx) > 0) max(gamma_center) else NA,
      gamma_center_mean = if(length(center_idx) > 0) mean(gamma_center) else NA,
      max_gamma = max_gamma,
      min_gamma = min_gamma,
      avg_abs_gamma = avg_abs_gamma,
      convexity_range = convexity_range,
      gamma_neutral_points = sort(unique(gamma_neutral))
    )
  }
  
  if (length(breakevens) == 0) {
    breakevens <- numeric(0)
  }
  
  list(
    breakevens = breakevens,
    breakeven_probabilities = breakeven_probs,  # P(S ≤ breakeven)
    max_gain   = list(S = max_gain_S, value = max_gain_value),
    max_loss   = list(S = max_loss_S, value = max_loss_value),
    pop = pop,                                   # Probability of Profit
    convexity = convexity                        # Convexity metrics
  )
}

# R/analysis.R - Fixed gamma_strategy_curve function

#' Calculate gamma profile for a strategy across spot prices
#' 
#' @param strategy Strategy object
#' @param spot_range Vector of spot prices to evaluate
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param valuation_date Valuation date
#' @param pricing_model Pricing model ("bs", "binomial", or "american")
#' @param iv_surface Volatility surface function
#' @param steps Steps for binomial model
#' @return Data frame with spot prices and gamma values
#' @export
gamma_strategy_curve <- function(
    strategy,
    spot_range,
    r,
    q,
    valuation_date,
    pricing_model = "bs",
    iv_surface,
    steps = 200
) {
  # Calculate gamma for each spot price
  gamma_values <- sapply(spot_range, function(s) {
    # Use greeks_strategy_general which handles multi-expiry strategies
    greeks <- greeks_strategy_general(
      strategy = strategy,
      spot = s,
      r = r,
      q = q,
      valuation_date = valuation_date,
      model = pricing_model,
      steps = steps,
      iv_surface = iv_surface
    )
    
    greeks$total$gamma
  })
  
  data.frame(
    spot = spot_range,
    gamma = gamma_values
  )
}