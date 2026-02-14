\name{price_option_bs}
\alias{price_option_bs}
\title{Black-Scholes Option Pricing}
\description{
  Price European options using the Black-Scholes formula via RQuantLib.
}
\usage{
  price_option_bs(instrument, spot, vol, r, q, ttm)
}
\arguments{
  \item{instrument}{An option instrument (must be European style).}
  \item{spot}{Numeric, current spot price.}
  \item{vol}{Numeric, volatility (annualized).}
  \item{r}{Numeric, risk-free interest rate (annualized).}
  \item{q}{Numeric, dividend yield (annualized).}
  \item{ttm}{Numeric, time to maturity in years.}
}
\value{
  Numeric option price.
}
\examples{
  opt <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  price <- price_option_bs(opt, spot = 100, vol = 0.2, r = 0.05, q = 0, ttm = 1)
  
  # Will error for American options
  \dontrun{
    opt_am <- make_option("call", strike = 100, expiry = 1.0, style = "american")
    price_option_bs(opt_am, 100, 0.2, 0.05, 0, 1)  # Error
  }
}
\seealso{
  \code{\link{price_option}}, \code{\link{price_option_binomial}}
}