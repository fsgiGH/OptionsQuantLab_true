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
analyze_strategy_at <- function(pnl_at) {
  S   <- pnl_at$spot
  pnl <- pnl_at$pnl  # Already scaled by each instrument's multiplier
  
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
      S_be <- S1 + (0 - P1) * (S2 - S1) / (P2 - P1)
      be_points <- c(be_points, S_be)
    }
  }
  
  list(
    breakevens = sort(unique(be_points)),
    max_gain   = list(S = max_gain_S, value = max_gain_value),
    max_loss   = list(S = max_loss_S, value = max_loss_value)
  )
}
