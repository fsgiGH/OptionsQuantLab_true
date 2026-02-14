\name{pnl_strategy}
\alias{pnl_strategy}
\title{Calculate Strategy PnL}
\description{
Calculate the profit/loss of a complete strategy at a given valuation date.
}
\usage{
pnl_strategy(strategy, spot, r, q, valuation_date, 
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
\item{value}{Result from \code{value_strategy}}
\item{entry_cost}{Total entry cost for all legs}
\item{pnl}{Profit/loss = value$total + entry_cost}
}
\examples{
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"),
                   entry_price = 5.0)
strategy <- list(legs = list(make_leg(opt, quantity = 1)))

iv_flat <- make_iv_flat(0.2)
result <- pnl_strategy(strategy, spot = 120, r = 0.05, q = 0,
                       valuation_date = as.Date("2025-12-31"),
                       pricing_model = "bs", iv_surface = iv_flat)

result$pnl  # Should be 15 (20 - 5)
}
\seealso{
\code{\link{value_strategy}}, \code{\link{pnl_strategy_curve}}
}