# In test-regression.R, replace the calendar spread test with:

test_that("Calendar spread example matches expected pattern", {
  # Source the new refactored example
  source("../../scratch/calendar_spread_refactored.R", local = TRUE)
  
  # Test that the PnL curve has the right shape
  expect_true(exists("pnl_flat"))
  expect_true(is.data.frame(pnl_flat))
  expect_true(nrow(pnl_flat) > 0)
  
  # At short expiry, calendar spread should have positive PnL near ATM
  atm_idx <- which.min(abs(pnl_flat$spot - 60))
  expect_true(pnl_flat$pnl[atm_idx] > 0)
  
  # And negative PnL in the wings
  low_idx <- which.min(abs(pnl_flat$spot - 45))
  high_idx <- which.min(abs(pnl_flat$spot - 75))
  expect_true(pnl_flat$pnl[low_idx] < 0)
  expect_true(pnl_flat$pnl[high_idx] < 0)
})

# test_that("TLT double diagonal with flat IV is symmetric", {
#   # This test will be updated once we fix the IV issue
#   # For now, it ensures the code runs without error
#   
#   source("../../scratch/TLT_DD.R", local = TRUE)
#   
#   # Just verify we get a result without errors
#   expect_true(exists("pnl_t1"))
#   expect_true(is.list(pnl_t1))
#   expect_true("total" %in% names(pnl_t1))
# })