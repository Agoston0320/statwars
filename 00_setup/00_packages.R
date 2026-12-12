# ==============================================================================
# 00_setup/00_packages.R - Verseny csomagok telepítése és betöltése
# ==============================================================================

csomagok <- c(
  "tidyverse", "readxl", "writexl", "scales", "ggrepel", "broom", "modelsummary",
  "car", "lmtest", "sandwich", "boot", "fixest", "plm", "AER", "marginaleffects",
  "glmnet", "tidymodels", "themis", "pROC", "ineq", "moments", "ppcor", "lavaan",
  "oaxaca", "MatchIt", "rdrobust", "tidysynth", "spatialsample",
  "forecast", "tseries", "urca", "vars", "seasonal", "strucchange", "zoo",
  "sf", "spdep", "spatialreg", "spgwr", "quantreg", "cluster"
)

# Ha a helyszíni gépen hiányoznak csomagok, futtasd egyszer:
# options(repos = c(CRAN = "https://cloud.r-project.org"))
# install.packages(setdiff(csomagok, rownames(installed.packages())), type = "binary")

suppressPackageStartupMessages(library(tidyverse))
