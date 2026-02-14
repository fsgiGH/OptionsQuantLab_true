\name{time_to_maturity}
\alias{time_to_maturity}
\title{Calculate Time to Maturity}
\description{
Calculate the time to maturity in years for an instrument.
}
\usage{
time_to_maturity(instrument, valuation_date)
}
\arguments{
  \item{instrument}{An instrument object created by \code{make_option} or similar.}
  \item{valuation_date}{Date object, the date at which to calculate time to maturity.}
}
\value{
Numeric value representing years to maturity.
}
\examples{
opt <- make_option("call", strike = 100, 
                   expiry = as.Date("2025-12-31"))
ttm <- time_to_maturity(opt, as.Date("2025-01-01"))
# ttm is approximately 0.997 (365 days)

# For numeric expiry, valuation_date is ignored
opt_num <- make_option("call", strike = 100, expiry = 1.5)
ttm <- time_to_maturity(opt_num, as.Date("2025-01-01"))
# ttm = 1.5
}
\seealso{
\code{\link{is_expired}}
}