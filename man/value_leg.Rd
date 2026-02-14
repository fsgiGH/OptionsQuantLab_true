\name{value_leg}
\alias{value_leg}
\title{Calculate Current Leg Value}
\description{
Calculate the current market value of a leg at a given valuation date.
}
\usage{
value_leg(leg, spot, r, q, valuation_date, pricing_model, iv_surface, ...)
}
\arguments{
  \item{leg}{A leg object created by \code{make_leg}.}
  \item{spot}{Numeric, current spot price of the underlying.}
  \item{r}{Numeric, risk-free interest rate (annualized).}
  \item{q}{Numeric, dividend yield (annualized).}
  \item{valuation_date}{Date object, the date at which to value the leg.}
  \item{pricing_model}{Character, either "bs" or "binomial".}
  \item{iv_surface}{A volatility surface function created by \code{make_iv_*} functions.}
  \item{...}{Additional arguments passed to pricing functions (e.g., \code{steps}).}
}
\value{
Numeric value of the leg (positive for long positions, negative for short).
}
\examples{
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"),
                   entry_price = 5.0)
leg <- make_leg(opt, quantity = 1)
iv_flat <- make_iv_flat(0.2)

value <- value_leg(leg, spot = 105, r = 0.05, q = 0,
                   valuation_date = as.Date("2025-01-01"),
                   pricing_model = "bs", iv_surface = iv_flat)
}
\seealso{
\code{\link{pnl_leg}}, \code{\link{price_option}}, \code{\link{make_iv_flat}}
}