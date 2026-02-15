# R/load_all.R
# Load all package files in correct order

# Define load order (most dependent last)
load_order <- c(
  "optionsquantlab.R",  # utilities first
  "instruments.R",      # base classes
  "legs.R",             # depends on instruments
  "volatility.R",       # independent
  "pricing.R",          # depends on instruments
  "valuation.R",        # depends on pricing, legs
  "strategy.R",         # if exists
  "analysis.R",         # if exists
  "greeks.R",           # if exists
  "plotting.R"          # if exists
)

for (f in load_order) {
  file_path <- file.path("R", f)
  if (file.exists(file_path)) {
    source(file_path)
    cat("Loaded:", f, "\n")
  } else {
    cat("Skipping (not found):", f, "\n")
  }
}

cat("\n✅ OptionsQuantLab loaded successfully!\n")