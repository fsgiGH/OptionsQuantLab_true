# pricing.R
# Core pricing models

#' Price an option
#' @param instrument Option instrument
#' @param spot Current spot price
#' @param vol Volatility (numeric)
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param ttm Time to maturity in years
#' @param model Pricing model: "bs" or "binomial"
#' @param steps Number of steps for binomial
price_option <- function(instrument, spot, vol, r, q, ttm,
                         model = c("bs", "binomial"), steps = 200) {
  model <- match.arg(model)
  
  if (!inherits(instrument, "option")) {
    stop("instrument must be an option")
  }
  
  switch(model,
         "bs" = price_option_bs(instrument, spot, vol, r, q, ttm),
         "binomial" = price_option_binomial(instrument, spot, vol, r, q, ttm, steps)
  )
}

price_option_bs <- function(instrument, spot, vol, r, q, ttm) {
  if (instrument$style == "american") {
    stop("Black-Scholes does not support American options. Use binomial model.")
  }
  
  result <- RQuantLib::EuropeanOption(
    type = instrument$right,
    underlying = spot,
    strike = instrument$strike,
    dividendYield = q,
    riskFreeRate = r,
    maturity = ttm,
    volatility = vol
  )
  
  result$value
}

price_option_binomial <- function(instrument, spot, vol, r, q, ttm, steps = 200) {
  K <- instrument$strike
  right <- instrument$right
  style <- instrument$style
  
  dt <- ttm / steps
  u <- exp(vol * sqrt(dt))
  d <- 1 / u
  disc <- exp(-r * dt)
  pu <- (exp((r - q) * dt) - d) / (u - d)
  pd <- 1 - pu
  
  # Asset prices at maturity
  j <- 0:steps
  S_T <- spot * u^j * d^(steps - j)
  
  # Payoff at maturity
  if (right == "call") {
    V <- pmax(S_T - K, 0)
  } else {
    V <- pmax(K - S_T, 0)
  }
  
  # Backward induction
  for (i in steps:1) {
    V <- disc * (pu * V[-1] + pd * V[-length(V)])
    
    if (style == "american") {
      # Check early exercise
      j <- 0:(i - 1)
      S_i <- spot * u^j * d^((i - 1) - j)
      
      if (right == "call") {
        intrinsic <- pmax(S_i - K, 0)
      } else {
        intrinsic <- pmax(K - S_i, 0)
      }
      
      V <- pmax(V, intrinsic)
    }
  }
  
  V[1]
}