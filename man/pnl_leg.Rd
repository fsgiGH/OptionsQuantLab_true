\name{pnl_leg}
\alias{pnl_leg}
\title{Calculate Leg PnL}
\description{
Calculate the profit/loss of a leg at a given valuation date.
}
\usage{
pnl_leg(leg, spot, r, q, valuation_date, pricing_model, iv_surface, ...)
}
\arguments{
  \item{leg}{A leg object created by \code{make_leg}.}
  \item{spot}{Numeric, current spot price of the underlying.}
  \item{r}{Numeric, risk-free interest rate (annualized).}
  \item{q}{Numeric, dividend yield (annualized).}
  \item{valuation_date}{Date object, the date at which to calculate PnL.}
  \item{pricing_model}{Character, either "bs" or "binomial".}
  \item{iv_surface}{A volatility surface function created by \code{make_iv_*} functions.}
  \item{...}{Additional arguments passed to pricing functions.}
}
\value{
Numeric PnL value (positive = profit, negative = loss).
}
\examples{
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"),
                   entry_price = 5.0)
leg <- make_leg(opt, quantity = 1)
iv_flat <- make_iv_flat(0.2)

# PnL at expiry if spot = 120: (20 - 5) = 15
pnl <- pnl_leg(leg, spot = 120, r = 0.05, q = 0,
               valuation_date = as.Date("2025-12-31"),
               pricing_model = "bs", iv_surface = iv_flat)
}
\seealso{
\code{\link{value_leg}}, \code{\link{entry_cost}}
}