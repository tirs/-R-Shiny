# ============================================================================
# Quantum Analytics - Package Installation Script
# Run this script to install all required dependencies
# ============================================================================

cat("Installing Quantum Analytics dependencies...\n\n")

# List of required packages
packages <- c(
  "shiny",
  "bslib",
  "data.table",
  "plotly",
  "ggplot2",
  "ggiraph",
  "DT",
  "shinycssloaders",
  "lubridate",
  "scales",
  "viridis",
  "htmltools",
  "bsicons",
  "sass",
  "testthat"
)

# Function to install packages if not already installed
install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cat(paste0("Installing: ", pkg, "\n"))
    install.packages(pkg, repos = "https://cloud.r-project.org/")
  } else {
    cat(paste0("Already installed: ", pkg, "\n"))
  }
}

# Install all packages
invisible(lapply(packages, install_if_missing))

cat("\n============================================\n")
cat("Installation complete!\n")
cat("============================================\n\n")
cat("To run the application:\n")
cat("  1. Open app.R in RStudio\n")
cat("  2. Click 'Run App' button\n")
cat("  Or run: shiny::runApp()\n\n")

# Verify installation
cat("Verifying installation...\n")
all_installed <- all(sapply(packages, requireNamespace, quietly = TRUE))

if (all_installed) {
  cat("All packages installed successfully!\n")
} else {
  missing <- packages[!sapply(packages, requireNamespace, quietly = TRUE)]
  cat("Warning: The following packages failed to install:\n")
  cat(paste0("  - ", missing, collapse = "\n"), "\n")
  cat("Please install them manually.\n")
}

