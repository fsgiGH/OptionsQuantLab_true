test_that("Value strategy aggregates legs correctly", {
  opt1 <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  opt2 <- make_option("put", strike = 100, expiry = as.Date("2025-01-01"))
  
  strategy <- list(
    legs = list(
      make_leg(opt1, quantity = 2),
      make_leg(opt2, quantity = -1)
    )
  )
  
  iv_flat <- make_iv_flat(0.2)
  val_date <- as.Date("2024-01-01")
  
  value <- value_strategy(strategy, spot = 100, r = 0.05, q = 0,
                          valuation_date = val_date,
                          pricing_model = "bs", iv_surface = iv_flat)
  
  expect_true(is.list(value))
  expect_equal(length(value$by_leg), 2)
  expect_true(is.numeric(value$total))
})

test_that("PnL strategy calculates correctly at expiry", {
  # Simple long call
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"),
                     entry_price = 5)
  strategy <- list(legs = list(make_leg(opt, quantity = 1)))
  
  iv_flat <- make_iv_flat(0.2)
  val_date <- as.Date("2025-01-01")  # Expiry
  
  # At expiry, spot = 120
  result <- pnl_strategy(strategy, spot = 120, r = 0.05, q = 0,
                         valuation_date = val_date,
                         pricing_model = "bs", iv_surface = iv_flat)
  
  # Value = intrinsic = 20, Entry cost = -5, PnL = 20 - 5 = 15
  expect_equal(result$pnl, 15)
  
  # At expiry, spot = 90
  result <- pnl_strategy(strategy, spot = 90, r = 0.05, q = 0,
                         valuation_date = val_date,
                         pricing_model = "bs", iv_surface = iv_flat)
  
  # Value = 0, Entry cost = -5, PnL = -5
  expect_equal(result$pnl, -5)
})

test_that("PnL strategy curve returns data frame", {
  opt1 <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"),
                      entry_price = 5)
  opt2 <- make_option("put", strike = 100, expiry = as.Date("2025-01-01"),
                      entry_price = 5)
  
  strategy <- list(
    legs = list(
      make_leg(opt1, quantity = 1),
      make_leg(opt2, quantity = 1)  # Long straddle
    )
  )
  
  iv_flat <- make_iv_flat(0.2)
  val_date <- as.Date("2024-01-01")
  spot_range <- seq(80, 120, by = 5)
  
  curve <- pnl_strategy_curve(strategy, spot_range = spot_range,
                              r = 0.05, q = 0,
                              valuation_date = val_date,
                              pricing_model = "bs", 
                              iv_surface = iv_flat)
  
  expect_s3_class(curve, "data.frame")
  expect_equal(nrow(curve), length(spot_range))
  expect_equal(names(curve), c("spot", "pnl"))
  expect_true(all(!is.na(curve$pnl)))
})

test_that("Zero quantity legs don't affect PnL", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"),
                     entry_price = 5)
  
  strategy1 <- list(legs = list(make_leg(opt, quantity = 1)))
  strategy2 <- list(legs = list(
    make_leg(opt, quantity = 1),
    make_leg(opt, quantity = 0)  # Zero quantity leg
  ))
  
  iv_flat <- make_iv_flat(0.2)
  val_date <- as.Date("2024-01-01")
  
  pnl1 <- pnl_strategy(strategy1, spot = 100, r = 0.05, q = 0,
                       valuation_date = val_date,
                       pricing_model = "bs", iv_surface = iv_flat)
  
  pnl2 <- pnl_strategy(strategy2, spot = 100, r = 0.05, q = 0,
                       valuation_date = val_date,
                       pricing_model = "bs", iv_surface = iv_flat)
  
  expect_equal(pnl2$pnl, pnl1$pnl)
})