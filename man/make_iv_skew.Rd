\name{make_iv_skew}
\alias{make_iv_skew}
\title{Create Skewed Volatility Surface}
\description{
Create a volatility surface where volatility varies with moneyness (strike/spot).
}
\usage{
make_iv_skew(atm_vol, skew_factor)
}
\arguments{
  \item{atm_vol}{Numeric, volatility for at-the-money options (moneyness = 1).}
  \item{skew_factor}{Numeric, sensitivity of volatility to moneyness. Negative for typical equity skew.}
}
\value{
A function with signature \code{function(instrument, spot, valuation_date)} that returns volatility based on moneyness.
}
\examples{
# Typical equity skew: OTM calls have lower IV, OTM puts have higher IV
iv_skew <- make_iv_skew(atm_vol = 0.2, skew_factor = -0.1)

opt_call <- make_option("call", strike = 110, expiry = as.Date("2025-12-31"))
opt_put <- make_option("put", strike = 90, expiry = as.Date("2025-12-31"))
opt_atm <- make_option("call", strike = 100, expiry = as.Date("2025-12-31"))

val_date <- as.Date("2024-01-01")
spot <- 100

iv_skew(opt_atm, spot, val_date)   # 0.2
iv_skew(opt_call, spot, val_date)  # < 0.2 (OTM call)
iv_skew(opt_put, spot, val_date)   # > 0.2 (OTM put)
}
\seealso{
\code{\link{make_iv_flat}}, \code{\link{make_iv_term_structure}}, \code{\link{make_iv_calendar}}
}