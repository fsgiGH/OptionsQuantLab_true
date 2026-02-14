\name{make_iv_flat}
\alias{make_iv_flat}
\title{Create Flat Volatility Surface}
\description{
Create a volatility surface function that returns a constant volatility regardless of instrument, spot, or date.
}
\usage{
make_iv_flat(vol)
}
\arguments{
  \item{vol}{Numeric, the constant volatility value.}
}
\value{
A function with signature \code{function(instrument, spot, valuation_date)} that always returns \code{vol}.
}
\examples{
iv_flat <- make_iv_flat(0.2)

opt <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"))

# Always returns 0.2 regardless of inputs
iv_flat(opt, spot = 100, valuation_date = as.Date("2025-01-01"))  # 0.2
iv_flat(opt, spot = 110, valuation_date = as.Date("2025-06-01"))  # 0.2
}
\seealso{
\code{\link{make_iv_term_structure}}, \code{\link{make_iv_skew}}, \code{\link{make_iv_calendar}}
}