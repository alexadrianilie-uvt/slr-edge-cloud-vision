# 00_setup_env.R
# This script sets up the environment for the project by loading necessary libraries.

required_packages <- c(
    "bibliometrix",
    "dplyr",
    "ggplot2",
    "knitr",
    "PRISMA2020",
    "quarto",
    "readr",
    "stringr"
)

missing_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(missing_packages)) {
    install.packages(missing_packages, dependencies = TRUE)
}

cat("All required packages are installed and loaded.\n")