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

#' Analyze PnL curve from pnl_strategy_curve output
#' @param pnl_at Output from pnl_strategy_curve (already in correct units)
#' @return List with breakevens, max gain/loss
#' @export
#' Analyze PnL curve from pnl_strategy_curve output
#' @param pnl_at Output from pnl_strategy_curve
#' @param spot Current spot price (for probability calculation)
#' @param r Risk-free rate (for probability calculation)
#' @param q Dividend yield (for probability calculation)
#' @param ttm Time to maturity in years (for probability calculation)
#' @param iv Implied volatility (for probability calculation)
#' @param multiplier Optional multiplier to convert to dollars (default 1)
#' @return List with breakevens, max gain/loss, and probability analysis
#' @export
#' Analyze PnL curve from pnl_strategy_curve output
#' @param pnl_at Output from pnl_strategy_curve
#' @param spot Current spot price (for probability calculation)
#' @param r Risk-free rate (for probability calculation)
#' @param q Dividend yield (for probability calculation)
#' @param ttm Time to maturity in years (for probability calculation)
#' @param iv Implied volatility (for probability calculation)
#' @param multiplier Optional multiplier to convert to dollars (default 1)
#' @return List with breakevens, max gain/loss, and probability analysis
#' @export
analyze_strategy_at <- function(pnl_at, 
                                spot = NULL, 
                                r = NULL, 
                                q = NULL, 
                                ttm = NULL, 
                                iv = NULL,
                                multiplier = 1) {
  
  S   <- pnl_at$spot
  pnl <- pnl_at$pnl * multiplier
  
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
  # PROBABILITY OF PROFIT CALCULATION (simplified version)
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
      # We need at least one point between breakevens to determine sign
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
  
  if (length(breakevens) == 0) {
    breakevens <- numeric(0)  # explicit empty numeric vector
  }
  
  list(
    breakevens = breakevens,
    breakeven_probabilities = breakeven_probs,  # P(S ≤ breakeven)
    max_gain   = list(S = max_gain_S, value = max_gain_value),
    max_loss   = list(S = max_loss_S, value = max_loss_value),
    pop = pop  # Probability of Profit
  )
}