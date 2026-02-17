# optionsquantlab.R
# Main package entry point for OptionsQuantLab
# Handles project root detection, common utilities, and package startup

# ============================================================================
# PROJECT ROOT DETECTION - Critical for Tauri integration and path management
# ============================================================================

#' Find the project root directory
#' 
#' Automatically detects the project root regardless of whether code is run
#' interactively, in tests, or embedded in Tauri. Looks for the directory
#' containing the R/ folder.
#' 
#' @return Absolute path to project root
#' @export
#' @examples
#' \dontrun{
#' root <- find_project_root()
#' source(file.path(root, "R/pricing.R"))
#' }
find_project_root <- function() {
  # Method 1: If we're in a package, use system.file
  if (nzchar(system.file(package = "OptionsQuantLab"))) {
    return(system.file(package = "OptionsQuantLab"))
  }
  
  # Method 2: Running in tests
  if (nzchar(Sys.getenv("R_TESTS"))) {
    root <- getwd()
    if (grepl("tests/testthat$", root)) {
      root <- dirname(dirname(root))
    }
    return(root)
  }
  
  # Method 3: Interactive session - look upward for R/ directory
  if (interactive()) {
    # Start from current directory and go up
    current <- getwd()
    while (current != dirname(current)) {  # Until root
      if (dir.exists(file.path(current, "R"))) {
        return(current)
      }
      current <- dirname(current)
    }
  }
  
  # Method 4: Default to current directory
  warning("Could not find project root with R/ directory. Using: ", getwd())
  getwd()
}

#' Source a file relative to project root
#' 
#' Convenience function to source files using paths relative to the
#' automatically detected project root.
#' 
#' @param path Relative path from project root (e.g., "R/pricing.R")
#' @param local TRUE, FALSE or an environment, passed to \code{\link{source}}
#' @param ... Additional arguments passed to \code{\link{source}}
#' @export
#' @examples
#' \dontrun{
#' source_project("R/utils.R")
#' source_project("scratch/calendar_spread.R")
#' }
source_project <- function(path, local = FALSE, ...) {
  full_path <- file.path(project_root(), path)
  if (!file.exists(full_path)) {
    stop("File not found: ", full_path)
  }
  source(full_path, local = local, ...)
}

# Internal variable to cache project root
.project_root <- NULL

#' Get the project root (cached)
#' 
#' Returns the cached project root, detecting it if not already set.
#' 
#' @return Absolute path to project root
#' @export
project_root <- function() {
  if (is.null(.project_root)) {
    .project_root <<- find_project_root()
  }
  .project_root
}

# ============================================================================
# PACKAGE STARTUP
# ============================================================================

.onLoad <- function(libname, pkgname) {
  # Initialize project root
  .project_root <<- find_project_root()
  
  # Optional: Set options for the package
  op <- options()
  op.optionsquantlab <- list(
    optionsquantlab.verbose = FALSE,
    optionsquantlab.default_pricing_model = "bs"
  )
  toset <- !(names(op.optionsquantlab) %in% names(op))
  if (any(toset)) options(op.optionsquantlab[toset])
  
  invisible()
}

.onAttach <- function(libname, pkgname) {
  if (getOption("optionsquantlab.verbose", FALSE)) {
    packageStartupMessage("OptionsQuantLab loaded")
    packageStartupMessage("Project root: ", .project_root)
  }
}

# ============================================================================
# UTILITY FUNCTIONS (Moved from utils.R)
# ============================================================================

#' Null coalescing operator
#' 
#' Returns the first argument if not NULL, otherwise the second.
#' @param a First value
#' @param b Fallback value
#' @export
`%||%` <- function(a, b) {
  if (is.null(a)) b else a
}

#' Build spot price sequence for analysis
#' 
#' Creates a sequence of spot prices for PnL analysis.
#' 
#' @param spot Current spot price (used for scaling max)
#' @param S_min Minimum spot price (default 0)
#' @param S_max_factor Multiplier for max spot price (default 1000)
#' @param n Number of points in sequence (default 2000)
#' @return Numeric sequence of spot prices
#' @export
build_ST_analysis <- function(
    spot,
    S_min = 0,
    S_max_factor = 1000,
    n = 2000
) {
  S_max <- spot * S_max_factor
  seq(S_min, S_max, length.out = n)
}

#' Calculate time to maturity in years
#' 
#' @param expiry Either Date object or numeric time in years
#' @param valuation_date Date object (required only if expiry is Date)
#' @return Time to maturity in years (non-negative)
#' @export
#' @examples
#' # Date expiry
#' ttm <- time_to_maturity(as.Date("2025-12-31"), as.Date("2025-01-01"))
#' 
#' # Numeric expiry (already in years)
#' ttm <- time_to_maturity(1.5, as.Date("2025-01-01"))  # valuation_date ignored

time_to_maturity <- function(expiry, valuation_date) {
  # Force evaluation
  force(expiry)
  force(valuation_date)
  
  # If expiry is numeric, it's already time in years
  if (is.numeric(expiry)) {
    return(pmax(expiry, 0))
  }
  
  # If expiry is Date, calculate from valuation_date
  if (inherits(expiry, "Date")) {
    if (missing(valuation_date)) {
      stop("valuation_date must be provided when expiry is Date")
    }
    ttm <- as.numeric(difftime(expiry, valuation_date, units = "days")) / 365
    return(pmax(ttm, 0))
  }
  stop("expiry must be either Date or numeric")
}

#' Calculate entry cost for a leg
#' 
#' @param leg Leg object created by make_leg()
#' @return Numeric entry cost (negative = money out, positive = money in)
#' @export
entry_cost_leg <- function(leg) {
  instr <- leg$instrument
  
  # entry_price is the field name (was premium in old version)
  entry_price <- instr$entry_price %||% 0
  
  # Quantity sign indicates direction (positive = long, negative = short)
  # Entry cost: long pays (negative cash flow), short receives (positive cash flow)
  -leg$quantity * entry_price
}

# ============================================================================
# FUTURE: Add package-wide options getter/setter
# ============================================================================

#' Set or get package options
#' 
#' @param ... Options to set, or leave empty to get current options
#' @export
optionsquantlab_options <- function(...) {
  if (nargs() == 0) return(getOption("optionsquantlab"))
  current <- getOption("optionsquantlab")
  new <- list(...)
  if (length(new) == 1 && is.list(new[[1]])) new <- new[[1]]
  combined <- modifyList(current, new)
  options(optionsquantlab = combined)
  invisible(combined)
}

# ============================================================================
# COMMISSION STRUCTURE
# ============================================================================

#' Set commission structure for PnL calculations
#' @param per_contract Commission per contract per leg (default 0.65)
#' @param per_trade Minimum commission per trade (default 1.30)
#' @param round_trip If TRUE, commission applied both entry and exit
#' @export
set_commissions <- function(per_contract = 0.65, per_trade = 1.30, round_trip = TRUE) {
  options(
    optionsquantlab.commissions = list(
      per_contract = per_contract,
      per_trade = per_trade,
      round_trip = round_trip
    )
  )
  invisible()
}

#' Get current commission structure
#' @export
get_commissions <- function() {
  getOption("optionsquantlab.commissions", 
            list(per_contract = 0.65, per_trade = 1.30, round_trip = TRUE))
}

# Initialize with defaults
set_commissions()

#' Generate complete project snapshot including directory structure and file contents
#' @param include_files Logical, whether to include file contents
#' @param include_tree Logical, whether to include directory tree
#' @param max_file_size Maximum file size to include in bytes (default 50KB)
#' @param exclude_dirs Directories to exclude (default c(".git", ".Rproj.user", "gui", "ibkr_service", "__pycache__"))
#' @export
project_snapshot <- function(include_files = TRUE, include_tree = TRUE, 
                             max_file_size = 50000,
                             exclude_dirs = c(".git", ".Rproj.user", "gui", "ibkr_service", "__pycache__")) {
  
  cat("\n", paste(rep("=", 80), collapse = ""), "\n")
  cat("OPTIONSQUANTLAB PROJECT SNAPSHOT\n")
  cat("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
  cat(paste(rep("=", 80), collapse = ""), "\n\n")
  
  # === DIRECTORY TREE ===
  if (include_tree) {
    cat("📁 DIRECTORY STRUCTURE (source files only)\n")
    cat(paste(rep("-", 60), collapse = ""), "\n")
    
    # Get all directories, excluding hidden and specified ones
    all_dirs <- list.dirs(".", recursive = TRUE, full.names = FALSE)
    
    # Filter out excluded directories
    keep <- !sapply(all_dirs, function(d) {
      any(sapply(exclude_dirs, function(ex) grepl(paste0("^", ex, "|/", ex, "/"), d)))
    })
    dirs <- all_dirs[keep]
    dirs <- dirs[dirs != "." & dirs != ""]
    
    # Build tree for kept directories
    for (d in sort(dirs)) {
      level <- length(strsplit(d, "/|\\\\")[[1]])
      indent <- paste(rep("  ", level), collapse = "")
      cat(sprintf("%s📂 %s/\n", indent, basename(d)))
    }
    
    # List all R/Rmd files in kept directories
    files <- list.files(".", pattern = "\\.R$|\\.Rmd$|\\.md$", 
                        recursive = TRUE, full.names = FALSE)
    
    # Filter files
    keep_files <- !sapply(files, function(f) {
      any(sapply(exclude_dirs, function(ex) grepl(paste0("^", ex, "|/", ex, "/"), f)))
    })
    files <- files[keep_files]
    
    for (f in sort(files)) {
      parts <- strsplit(f, "/|\\\\")[[1]]
      level <- length(parts) - 1
      indent <- paste(rep("  ", level + 1), collapse = "")
      cat(sprintf("%s📄 %s\n", indent, parts[length(parts)]))
    }
    cat("\n")
  }
  
  # === FILE CONTENTS ===
  if (include_files) {
    cat("📄 FILE CONTENTS\n")
    cat(paste(rep("-", 60), collapse = ""), "\n")
    
    # Focus on important directories
    target_patterns <- c("^R/", "^scratch/", "^tests/testthat/")
    
    for (pattern in target_patterns) {
      files <- list.files(".", pattern = pattern, 
                          recursive = TRUE, full.names = TRUE)
      files <- grep("\\.R$|\\.Rmd$", files, value = TRUE)
      
      # Filter out any files in excluded directories
      files <- files[!sapply(files, function(f) {
        any(sapply(exclude_dirs, function(ex) grepl(paste0("/", ex, "/"), f)))
      })]
      
      for (f in sort(files)) {
        file_size <- file.size(f)
        if (file_size > max_file_size) {
          cat(sprintf("\n📄 %s (SKIPPED: %d bytes > %d)\n", 
                      f, file_size, max_file_size))
          next
        }
        
        cat("\n", paste(rep("=", 60), collapse = ""), "\n")
        cat("FILE:", f, "\n")
        cat(paste(rep("-", 60), collapse = ""), "\n")
        
        content <- readLines(f, warn = FALSE)
        numbered <- sprintf("%3d: %s", seq_along(content), content)
        cat(paste(numbered, collapse = "\n"))
        cat("\n")
      }
    }
  }
  
  cat("\n", paste(rep("=", 80), collapse = ""), "\n")
  cat("END OF SNAPSHOT\n")
  cat(paste(rep("=", 80), collapse = ""), "\n")
}