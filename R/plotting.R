# plotting.R
# Plotting utilities for payoff curves and leg decomposition.

library(plotly)

plot_payoff_plotly <- function(full) {
  payoff_df <- data.frame(
    S_T = full$payoff$S_T,
    payoff = full$payoff$total
  )
  
  plot_ly(payoff_df, x = ~S_T, y = ~payoff, type = "scatter", mode = "lines",
          line = list(color = "blue"), name = "Payoff") %>%
    add_lines(y = 0, line = list(color = "gray", dash = "dash"),
              showlegend = FALSE) %>%
    layout(
      title = "Payoff at Expiry",
      xaxis = list(title = "Underlying Price at Expiry (S_T)"),
      yaxis = list(title = "Payoff"),
      hovermode = "x unified"
    )
}


plot_pnl_plotly <- function(full) {
  pnl_df <- data.frame(
    S_T = full$pnl$S_T,
    pnl = full$pnl$total
  )
  
  breakeven <- full$summary$breakeven
  min_y <- min(pnl_df$pnl)
  max_y <- max(pnl_df$pnl)
  
  plot_ly(pnl_df, x = ~S_T, y = ~pnl, type = "scatter", mode = "lines",
          line = list(color = "green"), name = "P&L") %>%
    add_lines(y = 0, line = list(color = "gray", dash = "dash"),
              showlegend = FALSE) %>%
    add_segments(x = breakeven, xend = breakeven,
                 y = min_y, yend = max_y,
                 line = list(color = "red", width = 1.5),
                 name = "Breakeven") %>%
    layout(
      title = "P&L at Expiry (Including Premiums)",
      xaxis = list(title = "Underlying Price at Expiry (S_T)"),
      yaxis = list(title = "P&L"),
      hovermode = "x unified"
    )
}


plot_greeks_plotly <- function(full, greek = "delta") {
  # For now, Greeks are point values, not curves.
  # Later we can compute Greeks as a function of S.
  
  g <- full$greeks$total[[greek]]
  
  df <- data.frame(
    Greek = greek,
    Value = g
  )
  
  plot_ly(df, x = ~Greek, y = ~Value, type = "bar",
          marker = list(color = "purple")) %>%
    layout(
      title = paste("Strategy", toupper(greek)),
      xaxis = list(title = ""),
      yaxis = list(title = "Value")
    )
}

#Dispatcher
plot_strategy_expiry <- function(full, type = c("payoff", "pnl", "greeks"), greek = "delta") {
  type <- match.arg(type)
  
  if (type == "payoff") {
    plot_payoff_plotly(full)
  } else if (type == "pnl") {
    plot_pnl_plotly(full)
  } else if (type == "greeks") {
    plot_greeks_plotly(full, greek = greek)
  }
}

plot_pnl_at_plotly <- function(pnl_at) {
  pnl_df <- data.frame(
    S   = pnl_at$S,
    pnl = pnl_at$total
  )
  
  plot_ly(pnl_df, x = ~S, y = ~pnl, type = "scatter", mode = "lines",
          line = list(color = "green"), name = "P&L at t") %>%
    add_lines(y = 0, line = list(color = "gray", dash = "dash"),
              showlegend = FALSE) %>%
    layout(
      title = "P&L at Evaluation Date",
      xaxis = list(title = "Underlying Price at Evaluation Date (S)"),
      yaxis = list(title = "P&L"),
      hovermode = "x unified"
    )
}

plot_greek_curve_plotly <- function(greeks_curve, greek = c("delta", "gamma", "theta", "vega", "rho")) {
  greek <- match.arg(greek)
  
  df <- data.frame(
    S     = greeks_curve$S,
    value = greeks_curve[[greek]]
  )
  
  plot_ly(df, x = ~S, y = ~value, type = "scatter", mode = "lines",
          line = list(color = "purple"), name = paste0(toupper(substr(greek, 1, 1)), substr(greek, 2, 999))) %>%
    add_lines(y = 0, line = list(color = "gray", dash = "dash"),
              showlegend = FALSE) %>%
    layout(
      title = paste("Strategy", toupper(greek), "vs Underlying Price"),
      xaxis = list(title = "Underlying Price (S)"),
      yaxis = list(title = paste(toupper(greek))),
      hovermode = "x unified"
    )
}
