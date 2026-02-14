\name{make_leg}
\alias{make_leg}
\title{Create a Trading Leg}
\description{
Create a trading leg combining an instrument with a quantity (positive = long, negative = short).
}
\usage{
make_leg(instrument, quantity = 1)
}
\arguments{
  \item{instrument}{An instrument object created by \code{make_option}, \code{make_underlying}, or \code{make_cash}.}
  \item{quantity}{Numeric, positive for long positions, negative for short positions.}
}
\value{
An object of class \code{"leg"} with components:
\item{instrument}{The instrument object}
\item{quantity}{The signed quantity}
}
\examples{
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"),
                   entry_price = 5.0)

# Long 2 calls
leg_long <- make_leg(opt, quantity = 2)

# Short 1 call
leg_short <- make_leg(opt, quantity = -1)

# Create a spread
strategy <- list(
  legs = list(
    make_leg(opt, quantity = 1),
    make_leg(opt2, quantity = -1)
  )
)
}
\seealso{
\code{\link{entry_cost}}, \code{\link{value_leg}}, \code{\link{pnl_leg}}
}