### Setup: install required packages

cat("=== PHQ-9 Item & Response Time Analysis Setup ===\n\n")

required_packages <- c(
  "tidyr", "dplyr", "tibble", "moments",
  "ggplot2", "ggrepel", "scales",
  "psych", "nFactors", "igraph"
)

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    cat(paste0("  Installed ", pkg, "\n"))
  } else {
    cat(paste0("  ", pkg, " OK\n"))
  }
}

datafile <- file.path(getwd(), "src_data", "phq9.csv")
if (!file.exists(datafile)) {
  cat("\n=== DATA DOWNLOAD REQUIRED ===\n")
  cat("curl -L -o src_data/phq9.csv 'https://zenodo.org/records/10423537/files/phq9.csv?download=1'\n")
  cat("curl -L -o src_data/demographic.csv 'https://zenodo.org/records/10423537/files/demographic.csv?download=1'\n")
} else {
  cat(paste0("\nData found: ", datafile, "\n"))
}
cat("\nSetup complete!\n")
