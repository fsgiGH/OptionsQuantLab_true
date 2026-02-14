test_that("Flat IV returns constant for all inputs", {
  iv_flat <- make_iv_flat(0.25)
  
  opt1 <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  opt2 <- make_option("put", strike = 110, expiry = as.Date("2025-06-01"))
  
  val_date <- as.Date("2024-01-01")
  
  expect_equal(iv_flat(opt1, spot = 100, valuation_date = val_date), 0.25)
  expect_equal(iv_flat(opt2, spot = 95, valuation_date = val_date), 0.25)
  expect_equal(iv_flat(opt1, spot = 105, valuation_date = val_date + 100), 0.25)
})

test_that("Term structure varies by time to maturity", {
  term_func <- function(ttm) 0.1 * ttm  # Increasing with time
  iv_term <- make_iv_term_structure(base_vol = 0.2, term_function = term_func)
  
  opt_short <- make_option("call", strike = 100, expiry = as.Date("2024-06-01"))
  opt_long <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  
  val_date <- as.Date("2024-01-01")
  
  vol_short <- iv_term(opt_short, spot = 100, valuation_date = val_date)
  vol_long <- iv_term(opt_long, spot = 100, valuation_date = val_date)
  
  # Long should have higher vol if term_func is increasing
  expect_true(vol_long > vol_short)
})

test_that("Skew model gives lower IV for OTM calls, higher for OTM puts", {
  iv_skew <- make_iv_skew(atm_vol = 0.2, skew_factor = -0.1)
  
  opt_atm_call <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  opt_otm_call <- make_option("call", strike = 110, expiry = as.Date("2025-01-01"))
  opt_otm_put <- make_option("put", strike = 90, expiry = as.Date("2025-01-01"))
  
  val_date <- as.Date("2024-01-01")
  spot <- 100
  
  vol_atm <- iv_skew(opt_atm_call, spot, val_date)
  vol_otm_call <- iv_skew(opt_otm_call, spot, val_date)
  vol_otm_put <- iv_skew(opt_otm_put, spot, val_date)
  
  expect_equal(vol_atm, 0.2)
  expect_true(vol_otm_call < 0.2)  # OTM call lower IV
  expect_true(vol_otm_put > 0.2)   # OTM put higher IV
})

test_that("Calendar scenario distinguishes expiries correctly", {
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
  opt_other <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  
  val_date <- as.Date("2024-01-01")
  
  # Short expiry should get iv_short
  expect_equal(iv_cal(opt_short, spot = 100, valuation_date = val_date), 0.15)
  
  # Long expiry with spot = strike (ATM) should get iv_long
  expect_equal(iv_cal(opt_long, spot = 100, valuation_date = val_date), 0.25)
  
  # Long expiry OTM call should get iv_long + skew (spot < strike)
  # For OTM call: spot=90, strike=100, moneyness = 90/100-1 = -0.1
  # skew adjustment = 0.05 * (-0.1) = -0.005, so IV = 0.245
  iv_otm_call <- iv_cal(opt_long, spot = 90, valuation_date = val_date)
  expect_equal(iv_otm_call, 0.245, tolerance = 0.001)
  
  # Long expiry ITM call should get iv_long + positive skew
  # spot=110, moneyness = 0.1, skew adj = 0.005, IV = 0.255
  iv_itm_call <- iv_cal(opt_long, spot = 110, valuation_date = val_date)
  expect_equal(iv_itm_call, 0.255, tolerance = 0.001)
  
  # Other expiry defaults to iv_long
  expect_equal(iv_cal(opt_other, spot = 100, valuation_date = val_date), 0.25)
})

test_that("IV functions handle both Date and numeric expiry", {
  iv_flat <- make_iv_flat(0.2)
  
  opt_date <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  opt_num <- make_option("call", strike = 100, expiry = 1.5)
  
  val_date <- as.Date("2024-01-01")
  
  # Should work for both
  expect_equal(iv_flat(opt_date, 100, val_date), 0.2)
  expect_equal(iv_flat(opt_num, 100, val_date), 0.2)  # valuation_date ignored
})