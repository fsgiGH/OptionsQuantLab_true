# Common utilities

# helper function
`%||%` <- function(a, b) {
  if (is.null(a)) b else a
}

build_ST_analysis <- function(
    spot,
    S_min = 0,
    S_max_factor = 1000,
    n = 2000
) {
  S_max <- spot * S_max_factor
  seq(S_min, S_max, length.out = n)
}

time_to_maturity <- function(expiry, valuation_date) {
  ttm <- as.numeric(expiry - valuation_date) / 365
  pmax(ttm, 0)
}

entry_cost_leg <- function(leg) {
  instr <- leg$instrument
  
  if (instr$type == "option") {
    sign <- if (leg$side == "long") 1 else -1
    sign * leg$quantity * instr$premium
  } else if (instr$type == "underlying") {
    # To be extended later if you store entry price for underlying
    0
  } else {
    0
  }
}