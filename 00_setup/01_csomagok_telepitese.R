# Szükséges csomagok egyszeri telepítése verseny előtt

csomagok <- c(
  "tidyverse", "readxl", "scales", "gt", "modelsummary", "broom",
  "moments", "ineq", "DescTools", "Hmisc", "effectsize", "rstatix", "WRS2", "boot",
  "car", "sandwich", "lmtest", "MASS",
  "zoo", "ppcor", "lavaan", "marginaleffects", "mgcv",
  "forecast", "tseries", "seasonal", "strucchange", "vars", "urca",
  "sf", "spdep", "spatialreg", "GWmodel",
  "oaxaca", "psych", "factoextra", "cluster", "quantreg", "robustbase",
  "rsample", "glmnet", "pROC", "PRROC", "plm", "fixest", "MatchIt", "cobalt",
  "AER", "rdrobust", "rddensity"
)

hianyzo <- csomagok[!(csomagok %in% installed.packages()[, "Package"])]
if (length(hianyzo) > 0) install.packages(hianyzo)
