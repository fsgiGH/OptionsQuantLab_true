# Common setup for all tests
library(testthat)

# Source the main package file to get project_root() and all utilities
source("../../R/optionsquantlab.R")

# Source all R files
R_files <- list.files("../../R", pattern = "\\.R$", full.names = TRUE)
for (f in R_files) source(f)

# Helper function to suppress plotly output during tests
suppress_plotly <- function(expr) {
  utils::capture.output(
    suppressMessages(
      suppressWarnings(expr)
    )
  )
}

# Known test values from literature (Hull, etc.)
KNOWN_BS_CALL <- 10.45  # S=100, K=100, T=1, r=0.05, vol=0.2
KNOWN_BS_PUT <- 5.57    # Same parameters