# strategy.R
# Strategy object: collection of legs + combined payoff.

# -------------------------------
# Strategy constructor
# -------------------------------

make_strategy <- function(name = "Unnamed strategy", legs = list()) {
  # legs: list of leg objects
  if (!is.list(legs)) {
    stop("legs must be a list of leg objects")
  }
  
  list(
    name = name,
    legs = legs
  )
}

# -------------------------------
# Strategy payoff
# -------------------------------

payoff_strategy_expiry <- function(S_T, strategy) {
  leg_payoffs <- lapply(strategy$legs, payoff_leg_expiry, S_T = S_T)
  # leg_payoffs: list of numeric vectors
  
  # Combine into a matrix: columns = legs, rows = S_T points
  payoff_mat <- do.call(cbind, leg_payoffs)
  colnames(payoff_mat) <- paste0("leg_", seq_along(strategy$legs))
  
  total <- rowSums(payoff_mat)
  
  list(
    S_T        = S_T,
    leg_matrix = payoff_mat,
    total      = total
  )
}

pnl_strategy_expiry <- function(S_T, strategy) {
  leg_pnls <- lapply(strategy$legs, pnl_leg_expiry, S_T = S_T)
  
  pnl_mat <- do.call(cbind, leg_pnls)
  colnames(pnl_mat) <- paste0("leg_", seq_along(strategy$legs))
  
  total <- rowSums(pnl_mat)
  
  list(
    S_T       = S_T,
    leg_matrix = pnl_mat,
    total     = total
  )
}

breakeven_strategy <- function(S_T, strategy) {
  pnl <- pnl_strategy_expiry(S_T, strategy)$total
  
  # Identify sign changes
  signs <- sign(pnl)
  idx <- which(diff(signs) != 0)
  
  # Linear interpolation for more accurate breakeven
  be_points <- c()
  for (i in idx) {
    x1 <- S_T[i]
    x2 <- S_T[i + 1]
    y1 <- pnl[i]
    y2 <- pnl[i + 1]
    
    # Solve for x where y = 0
    be <- x1 - y1 * (x2 - x1) / (y2 - y1)
    be_points <- c(be_points, be)
  }
  
  unique(round(be_points, 6))
}

max_gain_strategy <- function(S_T, strategy) {
  pnl <- pnl_strategy_expiry(S_T, strategy)$total
  max(pnl)
}

max_loss_strategy <- function(S_T, strategy) {
  pnl <- pnl_strategy_expiry(S_T, strategy)$total
  min(pnl)
}

summary_strategy <- function(S_T, strategy) {
  list(
    breakeven = breakeven_strategy(S_T, strategy),
    max_gain  = max_gain_strategy(S_T, strategy),
    max_loss  = max_loss_strategy(S_T, strategy)
  )
}

analyze_strategy_expiry <- function(
    strategy,
    S_T_display,
    S_T_analysis
) {
  list(
    payoff_display = payoff_strategy_expiry(S_T_display, strategy),
    pnl_display    = pnl_strategy_expiry(S_T_display, strategy),
    summary        = summary_strategy(S_T_analysis, strategy)
  )
}


