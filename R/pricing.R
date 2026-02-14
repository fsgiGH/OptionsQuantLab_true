## OPTIONS PRICING

price_option <- function(
    option,
    spot,
    vol,
    r,
    q    = 0,
    ttm,
    model = "bs",
    steps = 200
) {
  model <- match.arg(model, c("bs", "binomial"))
  
  if (model == "bs") {
    price_option_bs(option, spot, vol, r, q, ttm)
  } else if (model == "binomial") {
    price_option_binomial_crr(option, spot, vol, r, q, ttm, steps = steps)
  }
}

# Dispatcher

price_option_bs <- function(
    option,
    spot,
    vol,
    r,
    q   = 0,
    ttm
) {
  stopifnot(option$type == "option")
  
  if (option$style == "american") {
    stop("Black–Scholes (bs) model does not support American options. Use model = 'binomial' instead.")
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
  
  res$value
}

price_option_binomial_crr <- function(
    option,
    spot,
    vol,
    r,
    q   = 0,
    ttm,
    steps = 200
) {
  stopifnot(option$type == "option")
  
  K     <- option$K
  right <- option$right
  style <- option$style
  
  dt  <- ttm / steps
  u   <- exp(vol * sqrt(dt))
  d   <- 1 / u
  disc <- exp(-r * dt)
  pu  <- (exp((r - q) * dt) - d) / (u - d)
  pd  <- 1 - pu
  
  # Asset prices at maturity
  j       <- 0:steps
  S_T     <- spot * u^j * d^(steps - j)
  
  if (right == "call") {
    V <- pmax(S_T - K, 0)
  } else if (right == "put") {
    V <- pmax(K - S_T, 0)
  } else {
    stop("Unknown option right: ", right)
  }
  
  american <- (style == "american")
  
  # Backward induction
  for (i in steps:1) {
    V <- disc * (pu * V[-1] + pd * V[-length(V)])
    
    if (american) {
      # Intrinsic at this time step
      j       <- 0:(i - 1)
      S_i     <- spot * u^j * d^((i - 1) - j)
      if (right == "call") {
        intrinsic <- pmax(S_i - K, 0)
      } else {
        intrinsic <- pmax(K - S_i, 0)
      }
      V <- pmax(V, intrinsic)
    }
  }
  
  # V[1] is the price at the root
  V[1]
}
