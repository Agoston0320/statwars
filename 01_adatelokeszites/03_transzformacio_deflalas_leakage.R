# ==============================================================================
# 01_adatelokeszites/03_transzformacio_deflalas_leakage.R - Új változók, skálázás, deflálás
# ==============================================================================
library(tidyverse); library(tidymodels)
# ADAT: 1 sor = 1 megfigyelés; deflálásnál cpi_bazis100 és pps_index bázis = 100 skálán.

# --- 1. Új változók létrehozása, logaritmizálás, skálázás, binning ---
df <- df |> mutate(
  arany_mutato = x1 / x2,
  egy_fore     = ertek / nepesseg * 1000,
  log_y        = log(y),                                                 # csak y > 0!
  log1p_y      = log1p(y),                                               # ha van 0 érték is
  z_x1         = as.numeric(scale(x1)),                                  # Z-score standardizálás
  minmax_x1    = (x1 - min(x1, na.rm = TRUE)) / diff(range(x1, na.rm = TRUE)), # min-max [0,1]
  kategoria    = cut(x1, breaks = c(0, 20, 50, Inf), labels = c("Alacsony", "Közepes", "Magas")),
  kvartilis    = ntile(x1, 4)                                            # 4 egyenlő csoport
)

# --- 2. Súlyok kezelése ---
weighted.mean(df$y, df$nepesseg, na.rm = TRUE)
m_w <- lm(y ~ x1 + x2, data = df, weights = nepesseg)

# --- 3. Árszínvonal- és vásárlóerő-kiigazítás (deflálás) ---
df <- df |> mutate(
  real_cpi  = nominal * (100 / cpi_bazis100),      # CPI / HICP deflálás
  real_gdp  = nominal * (100 / gdp_deflator),      # GDP-deflátor
  ertek_pps = ertek * (100 / pps_index)            # ha PLI (EU27 = 100); ha PPP árfolyam (Ft/PPS): ertek / ppp
)

# --- 4. Adatszivárgás (data leakage) elkerülése ---
# ADAT: train/test split MINDIG minden skálázás és imputálás ELŐTT!
split <- initial_split(df, prop = 0.8)
train <- training(split); test <- testing(split)

rec <- recipe(y ~ x1 + x2 + csoport, data = train) |>
  step_impute_median(all_numeric_predictors()) |>
  step_normalize(all_numeric_predictors()) |>
  prep(training = train)
train_ok <- bake(rec, new_data = train); test_ok <- bake(rec, new_data = test)
