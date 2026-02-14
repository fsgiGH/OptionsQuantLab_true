\name{payoff.instrument}
\alias{payoff.instrument}
\alias{payoff.instrument.option}
\alias{payoff.instrument.underlying}
\alias{payoff.instrument.cash}
\title{Calculate Instrument Payoff at Expiry}
\description{
Generic function and methods for calculating the payoff of instruments at expiry.
}
\usage{
\method{payoff}{instrument}(instrument, S_T)

\method{payoff}{instrument.option}(instrument, S_T)

\method{payoff}{instrument.underlying}(instrument, S_T)

\method{payoff}{instrument.cash}(instrument, S_T)
}
\arguments{
  \item{instrument}{An instrument object.}
  \item{S_T}{Numeric vector of underlying prices at expiry.}
}
\value{
Numeric vector of payoff values.
}
\examples{
# Option payoff
opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"))
payoff(opt, c(90, 100, 110))  # Returns c(0, 0, 10)

# Underlying payoff
u <- make_underlying("AAPL")
payoff(u, c(90, 100, 110))  # Returns c(90, 100, 110)

# Cash payoff
c <- make_cash(1000)
payoff(c, c(90, 100, 110))  # Returns c(1000, 1000, 1000)
}
\seealso{
\code{\link{make_option}}, \code{\link{make_underlying}}, \code{\link{make_cash}}
}