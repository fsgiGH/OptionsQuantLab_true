\name{make_iv_calendar}
\alias{make_iv_calendar}
\title{Create Calendar Spread Volatility Surface}
\description{
  Create a volatility surface specifically for calendar spread analysis with different volatilities for short and long expiries.
}
\usage{
  make_iv_calendar(expiry_short, expiry_long, iv_short, iv_long, skew_long = 0)
}
\arguments{
  \item{expiry_short}{Date object, expiry date of short-term options.}
  \item{expiry_long}{Date object, expiry date of long-term options.}
  \item{iv_short}{Numeric, volatility for short-term options.}
  \item{iv_long}{Numeric, base volatility for long-term options.}
  \item{skew_long}{Numeric, volatility adjustment per unit moneyness deviation for long-term options.}
}
\value{
  A function with signature \code{function(instrument, spot, valuation_date)} that returns:
    \itemize{
      \item \code{iv_short} for instruments expiring on \code{expiry_short}
      \item \code{iv_long + skew_long * (spot/strike - 1)} for instruments expiring on \code{expiry_long}
      \item \code{iv_long} for all other expiries
    }
}
\examples{
  short_exp <- as.Date("2024-06-01")
  long_exp <- as.Date("2024-12-01")
  
  iv_cal <- make_iv_calendar(
    expiry_short = short_exp,
    expiry_long = long_exp,
    iv_short = 0.15,
    iv_long = 0.25,
    skew_long = 0.05
  )
  
  opt_short <- make_option("call", strike = 100, expiry = short_exp)
  opt_long <- make_option("call", strike = 100, expiry = long_exp)
  
  val_date <- as.Date("2024-01-01")
  
  iv_cal(opt_short, spot = 100, val_date)  # 0.15
  iv_cal(opt_long, spot = 100, val_date)   # 0.25
  iv_cal(opt_long, spot = 110, val_date)   # 0.255 (skew applied)
}
\seealso{
  \code{\link{make_iv_flat}}, \code{\link{make_iv_skew}}
}