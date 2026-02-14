\name{pnl_strategy_curve}
\alias{pnl_strategy_curve}
\title{Generate PnL Curve Across Spot Prices}
\description{
Calculate PnL for a strategy across a range of spot prices.
}
\usage{
pnl_strategy_curve(strategy, spot_range, r, q, valuation_date,
                   pricing_model = "bs", iv_surface, steps = 200)
}
\arguments{
  \item{strategy}{A list with component \code{legs} containing leg objects.}
  \item{spot_range}{Numeric vector of spot prices to evaluate.}
  \item{r}{Numeric, risk-free interest rate.}
  \item{q}{Numeric, dividend yield.}
  \item{valuation_date}{Date object, valuation date.}
  \item{pricing_model}{Character, "bs" or "binomial".}
  \item{iv_surface}{Volatility surface function.}
  \item{steps}{Integer, steps for binomial model.}
}
\value{
A data frame with columns:
\item{spot}{Spot price}
\item{pnl}{PnL at that spot price}
}
\examples{
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"),
                   entry_price = 5.0)
strategy <- list(legs = list(make_leg(opt, quantity = 1)))

iv_flat <- make_iv_flat(0.2)
spot_range <- seq(80, 120, by = 2)

curve <- pnl_strategy_curve(strategy, spot_range, r = 0.05, q = 0,
                            valuation_date = as.Date("2025-12-31"),
                            pricing_model = "bs", iv_surface = iv_flat)

plot(curve$spot, curve$pnl, type = "l", 
     xlab = "Spot", ylab = "PnL", main = "Long Call PnL at Expiry")
}
\seealso{
\code{\link{pnl_strategy}}, \code{\link{value_strategy}}
}