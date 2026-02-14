\name{entry_cost}
\alias{entry_cost}
\title{Calculate Leg Entry Cost}
\description{
Calculate the cost (negative) or credit (positive) from entering a leg position.
}
\usage{
entry_cost(leg, valuation_date = NULL)
}
\arguments{
  \item{leg}{A leg object created by \code{make_leg}.}
  \item{valuation_date}{Optional date for time-value adjustments (currently unused).}
}
\value{
Numeric value: negative for net payment (long positions), positive for net receipt (short positions).
}
\examples{
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"),
                   entry_price = 5.0)

# Long 2 calls: pay 10
leg_long <- make_leg(opt, quantity = 2)
entry_cost(leg_long)  # Returns -10

# Short 1 call: receive 5
leg_short <- make_leg(opt, quantity = -1)
entry_cost(leg_short)  # Returns 5
}
\seealso{
\code{\link{make_leg}}, \code{\link{pnl_leg}}
}