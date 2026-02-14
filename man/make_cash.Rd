\name{make_cash}
\alias{make_cash}
\title{Create a Cash Instrument}
\description{
Create a cash instrument representing a fixed amount of money.
}
\usage{
make_cash(amount)
}
\arguments{
  \item{amount}{Numeric, the fixed cash amount.}
}
\value{
An object of class \code{c("cash", "instrument")} with components:
\item{type}{Fixed as "cash"}
\item{amount}{The cash amount}
}
\examples{
# Create $1000 cash position
cash1 <- make_cash(1000)

# Useful for modeling strategies with cash reserves
strategy_cash <- make_cash(5000)
}
\seealso{
\code{\link{make_option}}, \code{\link{make_underlying}}
}