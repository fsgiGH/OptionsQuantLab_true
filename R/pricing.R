# pricing.R
# Core pricing models

#' Price an option - dispatches based on style and model
#' @param instrument Option instrument
#' @param spot Current spot price
#' @param vol Volatility (numeric)
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param ttm Time to maturity in years
#' @param model Pricing model: "bs", "binomial", or "american" (uses RQuantLib)
#' @param steps Number of steps for binomial (ignored for RQuantLib)
price_option <- function(
    instrument,
    spot,
    vol,
    r,
    q,
    ttm,
    model = c("bs", "binomial", "american"),
    steps = 200
) {
  model <- match.arg(model)
  
  if (!inherits(instrument, "option")) {
    stop("instrument must be an option")
  }
  
  # Dispatch based on option style and requested model
  if (instrument$style == "european") {
    # European options: always use Black-Scholes (RQuantLib)
    return(price_option_european(instrument, spot, vol, r, q, ttm))
    
  } else if (instrument$style == "american") {
    # American options: use requested model
    switch(model,
           "bs" = stop("Black-Scholes does not support American options"),
           "binomial" = price_option_binomial(instrument, spot, vol, r, q, ttm, steps),
           "american" = price_option_american(instrument, spot, vol, r, q, ttm)
    )
  }
}

#' Price European options using RQuantLib Black-Scholes
price_option_european <- function(instrument, spot, vol, r, q, ttm) {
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

#' Price American options using RQuantLib with Crank-Nicolson engine
#' @param instrument Option instrument
#' @param spot Current spot price
#' @param vol Volatility
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param ttm Time to maturity
#' @return Option price
price_option_american <- function(instrument, spot, vol, r, q, ttm) {
  engine <- getOption("rquantlib.engine", "CrankNicolson")
  
  params <- list(
    type = instrument$right,
    underlying = spot,
    strike = instrument$strike,
    dividendYield = q,
    riskFreeRate = r,
    maturity = ttm,
    volatility = vol
  )
  
  if (engine == "CrankNicolson") {
    params$engine <- "CrankNicolson"
    params$timeSteps <- getOption("rquantlib.cranknicolson.timeSteps", 150)
    params$gridPoints <- getOption("rquantlib.cranknicolson.gridPoints", 149)
  }
  
  result <- do.call(RQuantLib::AmericanOption, params)
  result$value
}

#' Price American options with adaptive steps based on time to maturity
#' @param instrument Option instrument
#' @param spot Current spot price
#' @param vol Volatility
#' @param r Risk-free rate
#' @param q Dividend yield
#' @param ttm Time to maturity
#' @param accuracy "low", "medium", or "high" (controls steps)
#' @return Option price
price_option_american_adaptive <- function(
    instrument,
    spot,
    vol,
    r,
    q,
    ttm,
    accuracy = "medium"
) {
  # Adjust steps based on desired accuracy and time to maturity
  steps_per_year <- switch(accuracy,
                           "low" = 100,
                           "medium" = 250,
                           "high" = 500
  )
  
  timeSteps <- max(round(ttm * steps_per_year), 50)  # Minimum 50 steps
  gridPoints <- timeSteps - 1  # Crank-Nicolson convention
  
  price_option_american(
    instrument = instrument,
    spot = spot,
    vol = vol,
    r = r,
    q = q,
    ttm = ttm,
    timeSteps = timeSteps,
    gridPoints = gridPoints,
    engine = "CrankNicolson"
  )
}

# Keep your existing price_option_binomial function as fallback/comparison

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