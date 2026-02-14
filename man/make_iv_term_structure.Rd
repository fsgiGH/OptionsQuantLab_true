\name{make_iv_term_structure}
\alias{make_iv_term_structure}
\title{Create Term Structure Volatility Surface}
\description{
Create a volatility surface where volatility varies with time to maturity.
}
\usage{
make_iv_term_structure(base_vol, term_function)
}
\arguments{
  \item{base_vol}{Numeric, base volatility level.}
  \item{term_function}{Function that takes time-to-maturity (in years) and returns a volatility adjustment.}
}
\value{
A function with signature \code{function(instrument, spot, valuation_date)} that returns volatility based on time to maturity.
}
\examples{
# Increasing term structure: vol increases with time
term_func <- function(ttm) 0.05 * ttm
iv_term <- make_iv_term_structure(base_vol = 0.2, term_function = term_func)

opt_short <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
opt_long <- make_option("call", strike = 100, expiry = as.Date("2026-01-01"))

val_date <- as.Date("2024-01-01")
iv_term(opt_short, 100, val_date)  # Lower vol
iv_term(opt_long, 100, val_date)   # Higher vol
}
\seealso{
\code{\link{make_iv_flat}}, \code{\link{make_iv_skew}}, \code{\link{make_iv_calendar}}
}