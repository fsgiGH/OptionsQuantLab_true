\name{value_strategy}
\alias{value_strategy}
\title{Value a Complete Strategy}
\description{
  Calculate the current market value of a multi-leg strategy.
}
\usage{
  value_strategy(strategy, spot, r, q, valuation_date, 
                 pricing_model = "bs", iv_surface, steps = 200)
}
\arguments{
  \item{strategy}{A list with component \code{legs} containing leg objects.}
  \item{spot}{Numeric, current spot price.}
  \item{r}{Numeric, risk-free interest rate.}
  \item{q}{Numeric, dividend yield.}
  \item{valuation_date}{Date object, valuation date.}
  \item{pricing_model}{Character, "bs" or "binomial".}
  \item{iv_surface}{Volatility surface function.}
  \item{steps}{Integer, steps for binomial model.}
}
\value{
  A list with components:
    \item{by_leg}{Numeric vector of values for each leg}
  \item{total}{Total strategy value}
}
\examples{
  opt1 <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"))
  opt2 <- make_option("put", strike = 100, expiry = as.Date("2025-12-31"))
  
  strategy <- list(
    legs = list(
      make_leg(opt1, quantity = 1),
      make_leg(opt2, quantity = 1)  # Long straddle
    )
  )
  
  iv_flat <- make_iv_flat(0.2)
  value <- value_strategy(strategy, spot = 100, r = 0.05, q = 0,
                          valuation_date = as.Date("2024-01-01"),
                          pricing_model = "bs", iv_surface = iv_flat)
}
\seealso{
  \code{\link{pnl_strategy}}, \code{\link{value_leg}}
}