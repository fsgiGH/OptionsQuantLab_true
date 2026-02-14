\name{price_option}
\alias{price_option}
\title{Price an Option}
\description{
  Main dispatcher for option pricing using either Black-Scholes or binomial model.
}
\usage{
  price_option(instrument, spot, vol, r, q, ttm, 
               model = c("bs", "binomial"), steps = 200)
}
\arguments{
  \item{instrument}{An option instrument created by \code{make_option}.}
  \item{spot}{Numeric, current spot price.}
  \item{vol}{Numeric, volatility (annualized).}
  \item{r}{Numeric, risk-free interest rate (annualized).}
  \item{q}{Numeric, dividend yield (annualized).}
  \item{ttm}{Numeric, time to maturity in years.}
  \item{model}{Character, either "bs" for Black-Scholes or "binomial" for binomial tree.}
  \item{steps}{Integer, number of steps for binomial model (default 200).}
}
\value{
  Numeric option price.
}
\examples{
  opt <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  
  # Price with Black-Scholes
  price_bs <- price_option(opt, spot = 100, vol = 0.2, r = 0.05, 
                           q = 0, ttm = 1, model = "bs")
  
  # Price with binomial tree
  price_binom <- price_option(opt, spot = 100, vol = 0.2, r = 0.05,
                              q = 0, ttm = 1, model = "binomial", steps = 500)
}
\seealso{
  \code{\link{price_option_bs}}, \code{\link{price_option_binomial}}
}