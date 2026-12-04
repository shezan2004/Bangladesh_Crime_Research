
# ==========================================
# BANGLADESH CRIME FORECASTING PROJECT
# CENTRAL CONFIGURATION
# ==========================================

# Master random seed
MASTER_SEED <- 123L

# Project information
PROJECT_NAME <- "Bangladesh Crime Forecasting"
PROJECT_SEED <- MASTER_SEED

# Record R version
R_VERSION <- R.version.string

# Reproducibility information
cat("Project:", PROJECT_NAME, "\n")
cat("Master Seed:", MASTER_SEED, "\n")
cat("R Version:", R_VERSION, "\n")

cat("Configuration Loaded Successfully!\n")
