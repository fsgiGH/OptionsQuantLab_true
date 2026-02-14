test_that("Bull call spread has correct payoff at expiry", {
  # Buy 100 call @ 5, sell 110 call @ 2
  call_long <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"),
                           entry_price = 5)
  call_short <- make_option("call", strike = 110, expiry = as.Date("2025-01-01"),
                            entry_price = 2)
  
  spread <- list(
    legs = list(
      make_leg(call_long, quantity = 1),
      make_leg(call_short, quantity = -1)
    )
  )
  
  iv_flat <- make_iv_flat(0.2)
  val_date <- as.Date("2025-01-01")  # Expiry
  
  # Below lower strike: both worthless, PnL = net debit = -3
  pnl_below <- pnl_strategy(spread, spot = 90, r = 0, q = 0,
                            valuation_date = val_date,
                            pricing_model = "bs", iv_surface = iv_flat)$pnl
  expect_equal(pnl_below, -3)
  
  # Between strikes: 105, long ITM 5, short worthless, PnL = 5 - 3 = 2
  pnl_mid <- pnl_strategy(spread, spot = 105, r = 0, q = 0,
                          valuation_date = val_date,
                          pricing_model = "bs", iv_surface = iv_flat)$pnl
  expect_equal(pnl_mid, 2)
  
  # Above higher strike: both ITM, long pays 5, short loses 5, net 0 + (5-2)? Wait
  # At 115: long value = 15, short value = -5, net = 10, minus cost 3 = 7
  pnl_above <- pnl_strategy(spread, spot = 115, r = 0, q = 0,
                            valuation_date = val_date,
                            pricing_model = "bs", iv_surface = iv_flat)$pnl
  expect_equal(pnl_above, 7)
})

# test_that("Iron condor has defined risk profile", {
#   # Short put 90 @ 2, long put 85 @ 1
#   # Short call 110 @ 2, long call 115 @ 1
#   put_short <- make_option("put", strike = 90, expiry = as.Date("2025-01-01"),
#                            entry_price = 2)
#   put_long <- make_option("put", strike = 85, expiry = as.Date("2025-01-01"),
#                           entry_price = 1)
#   call_short <- make_option("call", strike = 110, expiry = as.Date("2025-01-01"),
#                             entry_price = 2)
#   call_long <- make_option("call", strike = 115, expiry = as.Date("2025-01-01"),
#                            entry_price = 1)
#   
#   condor <- list(
#     legs = list(
#       make_leg(put_short, quantity = -1),
#       make_leg(put_long, quantity = 1),
#       make_leg(call_short, quantity = -1),
#       make_leg(call_long, quantity = 1)
#     )
#   )
#   
#   # Net credit: received (2+2) - paid (1+1) = 2
#   iv_flat <- make_iv_flat(0.2)
#   val_date <- as.Date("2025-01-01")
#   
#   # Test at various spots
#   test_points <- c(80, 87, 100, 113, 120)
#   results <- sapply(test_points, function(s) {
#     pnl_strategy(condor, spot = s, r = 0, q = 0,
#                  valuation_date = val_date,
#                  pricing_model = "bs", iv_surface = iv_flat)$pnl
#   })
#   
#   names(results) <- test_points
#   
#   # At 80: all puts ITM, max loss = strike diff - credit = 5 - 2 = -3
#   expect_equal(results["80"], -3)
#   
#   # At 87: short put ITM by 3, long put ITM by 2, net loss = -1 + credit 2 = 1
#   # Actually: short put loses 3, long put gains 2, net -1, +2 credit = 1
#   expect_equal(results["87"], 1)
#   
#   # At 100: all options worthless, keep credit = 2
#   expect_equal(results["100"], 2)
#   
#   # At 113: short call ITM by 3, long call ITM by 0, net -3 + 2 = -1
#   expect_equal(results["113"], -1)
#   
#   # At 120: max loss on call side = 5 - 2 = -3
#   expect_equal(results["120"], -3)
# })

test_that("Calendar spread has time-dependent PnL", {
  # Short near-term call, long same-strike longer-term call
  opt_short <- make_option("call", strike = 100, expiry = as.Date("2024-06-01"),
                           entry_price = 3)
  opt_long <- make_option("call", strike = 100, expiry = as.Date("2024-12-01"),
                          entry_price = 6)
  
  calendar <- list(
    legs = list(
      make_leg(opt_short, quantity = -1),
      make_leg(opt_long, quantity = 1)
    )
  )
  
  # Net debit: paid 6, received 3 = -3
  
  # Test at short expiry date
  val_date <- as.Date("2024-06-01")
  iv_flat <- make_iv_flat(0.2)
  spot_range <- seq(80, 120, by = 5)
  
  pnl_at_expiry <- sapply(spot_range, function(s) {
    pnl_strategy(calendar, spot = s, r = 0.05, q = 0,
                 valuation_date = val_date,
                 pricing_model = "bs", iv_surface = iv_flat)$pnl
  })
  
  # At short expiry, short option value = intrinsic, long option still has time value
  # So PnL should be positive near ATM where time value is maximized
  expect_true(max(pnl_at_expiry) > 0)
})