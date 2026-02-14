\name{make_underlying}
\alias{make_underlying}
\title{Create an Underlying Instrument}
\description{
Create a new underlying instrument (stock, ETF, etc.).
}
\usage{
make_underlying(symbol = "UNDERLYING", entry_price = NULL)
}
\arguments{
  \item{symbol}{Character string, identifier for the underlying.}
  \item{entry_price}{Numeric, optional entry price for PnL calculations.}
}
\value{
An object of class \code{c("underlying", "instrument")} with components:
\item{type}{Fixed as "underlying"}
\item{symbol}{Symbol identifier}
\item{entry_price}{Entry price (if provided)}
}
\examples{
# Simple underlying
u1 <- make_underlying("AAPL")

# Underlying with entry price for PnL tracking
u2 <- make_underlying("SPY", entry_price = 450.50)
}
\seealso{
\code{\link{make_option}}, \code{\link{make_cash}}
}