test_that("Black-Scholes matches known values from Hull", {
  opt_call <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  opt_put <- make_option("put", strike = 100, expiry = 1.0, style = "european")
  
  # Parameters: S=100, K=100, T=1, r=0.05, vol=0.2
  call_price <- price_option_bs(opt_call, spot = 100, vol = 0.2, r = 0.05, q = 0, ttm = 1)
  put_price <- price_option_bs(opt_put, spot = 100, vol = 0.2, r = 0.05, q = 0, ttm = 1)
  
  # Values from Hull (approximate)
  expect_equal(call_price, 10.45, tolerance = 0.01)
  expect_equal(put_price, 5.57, tolerance = 0.03)  # Slight variance in implementations
})

test_that("Black-Scholes rejects American options", {
  opt_american <- make_option("call", strike = 100, expiry = 1.0, style = "american")
  
  expect_error(
    price_option_bs(opt_american, spot = 100, vol = 0.2, r = 0.05, q = 0, ttm = 1),
    "Black-Scholes does not support American"
  )
})

test_that("Binomial tree converges to Black-Scholes for European options", {
  opt <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  
  bs_price <- price_option_bs(opt, spot = 100, vol = 0.2, r = 0.05, q = 0, ttm = 1)
  
  # Test with increasing steps
  binom_price_50 <- price_option_binomial(opt, spot = 100, vol = 0.2, r = 0.05,
                                          q = 0, ttm = 1, steps = 50)
  binom_price_200 <- price_option_binomial(opt, spot = 100, vol = 0.2, r = 0.05,
                                           q = 0, ttm = 1, steps = 200)
  binom_price_500 <- price_option_binomial(opt, spot = 100, vol = 0.2, r = 0.05,
                                           q = 0, ttm = 1, steps = 500)
  
  # Should get closer with more steps
  expect_true(abs(binom_price_50 - bs_price) > abs(binom_price_200 - bs_price))
  expect_equal(binom_price_500, bs_price, tolerance = 0.01)
})

test_that("Binomial handles American options correctly", {
  # American call on non-dividend stock should = European (no early exercise)
  opt_call <- make_option("call", strike = 100, expiry = 1.0, style = "american")
  opt_call_eu <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  
  price_am <- price_option_binomial(opt_call, spot = 100, vol = 0.2, r = 0.05,
                                    q = 0, ttm = 1, steps = 200)
  price_eu <- price_option_binomial(opt_call_eu, spot = 100, vol = 0.2, r = 0.05,
                                    q = 0, ttm = 1, steps = 200)
  
  expect_equal(price_am, price_eu, tolerance = 0.001)
  
  # American put should be worth more than European (early exercise possible)
  opt_put <- make_option("put", strike = 100, expiry = 1.0, style = "american")
  opt_put_eu <- make_option("put", strike = 100, expiry = 1.0, style = "european")
  
  price_am <- price_option_binomial(opt_put, spot = 100, vol = 0.2, r = 0.05,
                                    q = 0, ttm = 1, steps = 200)
  price_eu <- price_option_binomial(opt_put_eu, spot = 100, vol = 0.2, r = 0.05,
                                    q = 0, ttm = 1, steps = 200)
  
  expect_true(price_am >= price_eu)
})

test_that("Put-Call parity holds for European options", {
  call <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  put <- make_option("put", strike = 100, expiry = 1.0, style = "european")
  
  S <- 100; vol <- 0.2; r <- 0.05; q <- 0; ttm <- 1
  
  call_price <- price_option_bs(call, S, vol, r, q, ttm)
  put_price <- price_option_bs(put, S, vol, r, q, ttm)
  
  # C - P = S - K*e^(-rT)
  lhs <- call_price - put_price
  rhs <- S - 100 * exp(-r * ttm)
  
  expect_equal(lhs, rhs, tolerance = 0.001)
})

test_that("Price dispatcher works correctly", {
  opt <- make_option("call", strike = 100, expiry = 1.0, style = "european")
  
  # BS model
  price_bs <- price_option(opt, spot = 100, vol = 0.2, r = 0.05, q = 0, 
                           ttm = 1, model = "bs")
  expect_true(is.numeric(price_bs))
  
  # Binomial model
  price_binom <- price_option(opt, spot = 100, vol = 0.2, r = 0.05, q = 0,
                              ttm = 1, model = "binomial", steps = 200)
  expect_true(is.numeric(price_binom))
  
  # Should be close
  expect_equal(price_bs, price_binom, tolerance = 0.01)
})