\name{price_option_binomial}
\alias{price_option_binomial}
\title{Binomial Tree Option Pricing}
\description{
  Price European or American options using the Cox-Ross-Rubinstein binomial tree.
}
\usage{
  price_option_binomial(instrument, spot, vol, r, q, ttm, steps = 200)
}
\arguments{
  \item{instrument}{An option instrument.}
  \item{spot}{Numeric, current spot price.}
  \item{vol}{Numeric, volatility (annualized).}
  \item{r}{Numeric, risk-free interest rate (annualized).}
  \item{q}{Numeric, dividend yield (annualized).}
  \item{ttm}{Numeric, time to maturity in years.}
  \item{steps}{Integer, number of steps in the binomial tree.}
}
\value{
  Numeric option price.
}
\examples{
  # European call
  opt_eu <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  price_eu <- price_option_binomial(opt_eu, spot = 100, vol = 0.2, 
                                    r = 0.05, q = 0, ttm = 1, steps = 200)
  
  # American put (can have early exercise premium)
  opt_am <- make_option("put", strike = 100, expiry = 1.0, style = "american")
  price_am <- price_option_binomial(opt_am, spot = 100, vol = 0.2,
                                    r = 0.05, q = 0, ttm = 1, steps = 200)
}
\seealso{
  \code{\link{price_option}}, \code{\link{price_option_bs}}
}