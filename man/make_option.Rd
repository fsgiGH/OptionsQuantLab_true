\name{make_option}
\alias{make_option}
\title{Create an Option Instrument}
\description{
Create a new option instrument with specified parameters.
}
\usage{
make_option(type, strike, expiry, style = "european", 
           symbol = "UNDERLYING", entry_price = NULL)
}
\arguments{
  \item{type}{Character string, either "call" or "put".}
  \item{strike}{Numeric, the strike price of the option.}
  \item{expiry}{Either a Date object or numeric time-to-expiry in years.}
  \item{style}{Character string, either "european" or "american". Default "european".}
  \item{symbol}{Character string, optional symbol for the underlying. Default "UNDERLYING".}
  \item{entry_price}{Numeric, optional price paid/received at trade inception.}
}
\value{
An object of class \code{c("option", "instrument")} with components:
\item{type}{Fixed as "option"}
\item{right}{Either "call" or "put"}
\item{strike}{Strike price}
\item{expiry}{Expiry date or time}
\item{style}{Exercise style}
\item{symbol}{Underlying symbol}
\item{entry_price}{Entry price (if provided)}
}
\examples{
# European call option expiring on a specific date
opt1 <- make_option("call", strike = 100, 
                   expiry = as.Date("2025-12-31"))

# American put with entry price
opt2 <- make_option("put", strike = 95, 
                   expiry = as.Date("2025-06-15"),
                   style = "american", entry_price = 2.50)

# Option with numeric expiry (0.5 years)
opt3 <- make_option("call", strike = 100, expiry = 0.5)
}
\seealso{
\code{\link{make_underlying}}, \code{\link{make_cash}}, \code{\link{time_to_maturity}}
}