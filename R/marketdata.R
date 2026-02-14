## Client for the IBKR interface
market_data_get <- function(endpoint, params = list()) {
  base_url <- "http://localhost:5000"  # our Python service
  url <- paste0(base_url, endpoint)
  
  res <- httr::GET(url, query = params)
  httr::stop_for_status(res)
  httr::content(res, as = "parsed", type = "application/json")
}

get_stock_quote <- function(symbol) {
  market_data_get("/market/stock", list(symbol = symbol))
}

get_option_chain <- function(symbol) {
  market_data_get("/market/option_chain", list(symbol = symbol))
}

get_option_quote <- function(symbol, expiry, strike, right) {
  market_data_get("/market/option_quote", list(
    symbol = symbol,
    expiry = expiry,
    strike = strike,
    right  = right
  ))
}
