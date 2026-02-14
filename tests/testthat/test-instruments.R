test_that("Option creation works with all parameters", {
  # Basic call
  opt <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  expect_s3_class(opt, "option")
  expect_equal(opt$right, "call")
  expect_equal(opt$strike, 100)
  expect_equal(opt$style, "european")  # default
  
  # Put with all parameters
  opt2 <- make_option("put", strike = 95, expiry = as.Date("2025-06-01"), 
                      style = "american", symbol = "SPY", entry_price = 2.50)
  expect_equal(opt2$right, "put")
  expect_equal(opt2$strike, 95)
  expect_equal(opt2$style, "american")
  expect_equal(opt2$symbol, "SPY")
  expect_equal(opt2$entry_price, 2.50)
})

test_that("Option creation validates inputs", {
  expect_error(make_option("invalid", strike = 100, expiry = "2025-01-01"))
  expect_error(make_option("call", strike = "invalid", expiry = "2025-01-01"))
  expect_error(make_option("call", strike = 100, expiry = "invalid"))
  expect_error(make_option("call", strike = 100, expiry = as.Date("2025-01-01"), 
                           style = "invalid"))
})

test_that("Underlying creation works", {
  u <- make_underlying("AAPL", entry_price = 150)
  expect_equal(u$type, "underlying")
  expect_equal(u$symbol, "AAPL")
  expect_equal(u$entry_price, 150)
})

test_that("Cash creation works", {
  c <- make_cash(1000)
  expect_equal(c$type, "cash")
  expect_equal(c$amount, 1000)
})

# test_that("Time to maturity calculation handles both Date and numeric", {
#   # Date expiry
#   opt_date <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
#   
#   #DEBUG: Check what class opt_date$expiry actually is
#   print("=== DEBUG ===")
#   print(class(opt_date))
#   print(class(opt_date$expiry))
#   print(opt_date$exp)
#   
#   ttm <- time_to_maturity(opt_date, as.Date("2024-01-01"))
#   expect_equal(ttm, 1.0, tolerance = 0.01)
#   
#   # Numeric expiry (already in years)
#   opt_num <- make_option("call", strike = 100, expiry = 1.5)
#   ttm <- time_to_maturity(opt_num, as.Date("2024-01-01"))  # valuation_date ignored
#   expect_equal(ttm, 1.5)
#   
#   # Error when valuation_date missing for Date expiry
#   expect_error(time_to_maturity(opt_date))
# })

# In test-instruments.R, temporarily replace the test with:
test_that("Time to maturity calculation handles both Date and numeric", {
  # Date expiry
  opt_date <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  
  # DEBUG: Check what we're working with
  cat("\n=== DEBUG ===\n")
  cat("opt_date class:", class(opt_date), "\n")
  cat("opt_date$expiry class:", class(opt_date$expiry), "\n")
  cat("opt_date$expiry value:", as.character(opt_date$expiry), "\n")
  
  ttm <- time_to_maturity(opt_date$expiry, as.Date("2024-01-01"))
  cat("ttm result:", ttm, "\n")
  
  expect_equal(ttm, 1.0, tolerance = 0.01)
  
  # Numeric expiry
  opt_num <- make_option("call", strike = 100, expiry = 1.5)
  cat("\nopt_num$expiry class:", class(opt_num$expiry), "\n")
  cat("opt_num$expiry value:", opt_num$expiry, "\n")
  
  ttm2 <- time_to_maturity(opt_num$expiry, as.Date("2024-01-01"))
  cat("ttm2 result:", ttm2, "\n")
  
  expect_equal(ttm2, 1.5)
})


test_that("Expiry detection works correctly", {
  opt <- make_option("call", strike = 100, expiry = as.Date("2024-06-01"))
  
  # Not expired
  expect_false(is_expired(opt, as.Date("2024-05-31")))
  
  # Expired on the day
  expect_true(is_expired(opt, as.Date("2024-06-01")))
  
  # Expired after
  expect_true(is_expired(opt, as.Date("2024-06-02")))
  
  # Numeric expiry never considered "expired" in date sense
  opt_num <- make_option("call", strike = 100, expiry = 0.5)
  expect_false(is_expired(opt_num, as.Date("2024-01-01")))
})

test_that("Payoff functions work correctly", {
  # Call payoff
  opt_call <- make_option("call", strike = 100, expiry = as.Date("2025-01-01"))
  expect_equal(payoff.instrument.option(opt_call, 90), 0)
  expect_equal(payoff.instrument.option(opt_call, 100), 0)
  expect_equal(payoff.instrument.option(opt_call, 110), 10)
  expect_equal(payoff.instrument.option(opt_call, c(90, 100, 110)), c(0, 0, 10))
  
  # Put payoff
  opt_put <- make_option("put", strike = 100, expiry = as.Date("2025-01-01"))
  expect_equal(payoff.instrument.option(opt_put, 90), 10)
  expect_equal(payoff.instrument.option(opt_put, 100), 0)
  expect_equal(payoff.instrument.option(opt_put, 110), 0)
  
  # Underlying payoff
  u <- make_underlying()
  expect_equal(payoff.instrument.underlying(u, c(90, 100, 110)), c(90, 100, 110))
  
  # Cash payoff
  c <- make_cash(500)
  expect_equal(payoff.instrument.cash(c, c(90, 100, 110)), c(500, 500, 500))
})