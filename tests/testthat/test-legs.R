test_that("Leg creation with signed quantity works", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  
  leg_long <- make_leg(opt, quantity = 2)
  expect_s3_class(leg_long, "leg")
  expect_equal(leg_long$quantity, 2)
  expect_equal(leg_long$instrument, opt)
  
  leg_short <- make_leg(opt, quantity = -1)
  expect_equal(leg_short$quantity, -1)
  
  # Zero quantity should be allowed (maybe for closed positions)
  leg_zero <- make_leg(opt, quantity = 0)
  expect_equal(leg_zero$quantity, 0)
})

test_that("Leg creation validates inputs", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  
  expect_error(make_leg(opt, quantity = "2"))
  expect_error(make_leg(opt, quantity = c(1, 2)))
  expect_error(make_leg("not an instrument", quantity = 1))
})

test_that("Entry cost calculation correct for long/short", {
  # Long call
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"), 
                     entry_price = 5.0)
  leg_long <- make_leg(opt, quantity = 2)
  expect_equal(entry_cost(leg_long), -10.0)  # Pays 10
  
  # Short call
  leg_short <- make_leg(opt, quantity = -3)
  expect_equal(entry_cost(leg_short), 15.0)  # Receives 15
  
  # Zero entry price
  opt_free <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  leg <- make_leg(opt_free, quantity = 1)
  expect_equal(entry_cost(leg), 0)
})

test_that("Entry cost with different instruments", {
  # Underlying
  u <- make_underlying(entry_price = 100)
  leg_u <- make_leg(u, quantity = 10)
  expect_equal(entry_cost(leg_u), -1000)  # Pays 1000
  
  # Cash (entry_price not applicable)
  c <- make_cash(500)
  leg_c <- make_leg(c, quantity = 1)
  expect_equal(entry_cost(leg_c), 0)  # Cash has no entry cost
})

test_that("Value leg for expired options uses payoff", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2024-01-01"))
  val_date <- as.Date("2024-01-02")  # After expiry
  
  leg <- make_leg(opt, quantity = 1)
  iv_flat <- make_iv_flat(0.2)
  
  value <- value_leg(leg, spot = 110, r = 0.05, q = 0, 
                     valuation_date = val_date,
                     pricing_model = "bs", iv_surface = iv_flat)
  
  # Should be intrinsic value: 110 - 100 = 10
  expect_equal(value, 10)
})

test_that("Value leg for live options uses pricing model", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  val_date <- as.Date("2024-01-01")  # 1 year before expiry
  
  leg <- make_leg(opt, quantity = 1)
  iv_flat <- make_iv_flat(0.2)
  
  value <- value_leg(leg, spot = 100, r = 0.05, q = 0,
                     valuation_date = val_date,
                     pricing_model = "bs", iv_surface = iv_flat)
  
  # ATM call with 1 year to expiry should be ~10.45
  expect_true(value > 10 && value < 11)
})

test_that("PnL leg combines value and entry cost", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"),
                     entry_price = 5.0)
  leg <- make_leg(opt, quantity = 2)  # Long 2 calls, paid 10 total
  val_date <- as.Date("2025-01-01")  # Expiry
  iv_flat <- make_iv_flat(0.2)
  
  # At expiry, spot = 120: value = 2 * 20 = 40, PnL = 40 - 10 = 30
  pnl <- pnl_leg(leg, spot = 120, r = 0.05, q = 0,
                 valuation_date = val_date,
                 pricing_model = "bs", iv_surface = iv_flat)
  expect_equal(pnl, 30)
  
  # At expiry, spot = 90: value = 0, PnL = 0 - 10 = -10
  pnl <- pnl_leg(leg, spot = 90, r = 0.05, q = 0,
                 valuation_date = val_date,
                 pricing_model = "bs", iv_surface = iv_flat)
  expect_equal(pnl, -10)
})