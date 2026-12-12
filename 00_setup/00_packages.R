# ==============================================================================
# 00_setup/00_packages.R - Csomagok telepítése (Windows binary) és betöltése
# ==============================================================================

core_pkgs <- c("dplyr", "tidyr", "readr", "stringr", "ggplot2", "readxl", "writexl", "scales", "ggrepel", "broom")
extra_pkgs <- c("sf", "spdep", "spatialreg", "fixest", "mgcv", "quantreg", "car",
                "lmtest", "sandwich", "MASS", "forecast", "glmnet", "marginaleffects",
                "ranger", "cluster", "urca", "AER", "seasonal", "boot", "zoo")
all_pkgs <- c(core_pkgs, extra_pkgs)

# Döntőben első indításkor állítsd TRUE-ra, ha hiányoznak csomagok:
INSTALL_MISSING <- FALSE
if (INSTALL_MISSING) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  uj <- setdiff(all_pkgs, rownames(installed.packages()))
  if (length(uj) > 0) install.packages(uj, type = "binary")
}

suppressPackageStartupMessages(invisible(lapply(core_pkgs, library, character.only = TRUE)))
