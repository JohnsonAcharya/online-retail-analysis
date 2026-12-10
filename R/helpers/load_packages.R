# ============================================================
# Project : Online Retail Analysis
# Script: load_packages.R
# Purpose : Check, install and load required R packages
# Author: Johnson
# ============================================================

# 1. Define required packages
# ------------------------------------------------------------

required_packages <- c(
# Data manipulation
"tidyverse",

# Data import
"readxl",

# Data cleaning
"janitor",

# Project paths
"here",

# Dates and times
"lubridate",

# Reporting and visualization
"skimr",
"scales",

# Interactive dashboards
"shiny",
"shinydashboard"
)


# 2. Check for missing packages
# ------------------------------------------------------------

installed_packages <- rownames(installed.packages())

missing_packages <- setdiff(
required_packages,
installed_packages
)


# 3. Install missing packages
# ------------------------------------------------------------

if (length(missing_packages) > 0) {

message(
"Installing missing packages: ",
paste(missing_packages, collapse = ", ")
)

install.packages(
missing_packages,
dependencies = TRUE,
repos = "https://cloud.r-project.org"
)

} else {

message("All required packages are already installed.")

}


# 4. Verify package installation
# ------------------------------------------------------------

installed_packages <- rownames(installed.packages())

still_missing <- setdiff(
required_packages,
installed_packages
)

if (length(still_missing) > 0) {

stop(
"The following packages could not be installed: ",
paste(still_missing, collapse = ", ")
)

}


# 5. Load required packages
# ------------------------------------------------------------

for (pkg in required_packages) {

library(
pkg,
character.only = TRUE
)

message("Successfully loaded: ", pkg)

}


# 6. Confirmation message
# ------------------------------------------------------------

message(
"\nAll required packages have been successfully loaded!"
)

# ============================================================
# End of Script
# ============================================================
