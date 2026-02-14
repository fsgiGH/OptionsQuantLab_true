\name{is_expired}
\alias{is_expired}
\title{Check if Instrument is Expired}
\description{
Determine whether an option has expired as of a given valuation date.
}
\usage{
is_expired(instrument, valuation_date)
}
\arguments{
  \item{instrument}{An instrument object created by \code{make_option}.}
  \item{valuation_date}{Date object, the date to check.}
}
\value{
Logical: TRUE if expired, FALSE otherwise.
}
\examples{
opt <- make_option("call", strike = 100, 
                   expiry = as.Date("2025-12-31"))

is_expired(opt, as.Date("2025-12-30"))  # FALSE
is_expired(opt, as.Date("2025-12-31"))  # TRUE
is_expired(opt, as.Date("2026-01-01"))  # TRUE

# Numeric expiry always returns FALSE
opt_num <- make_option("call", strike = 100, expiry = 0.5)
is_expired(opt_num, as.Date("2025-01-01"))  # FALSE
}
\seealso{
\code{\link{time_to_maturity}}
}