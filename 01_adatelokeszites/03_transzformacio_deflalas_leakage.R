# ==============================================================================
# 01_adatelokeszites/03_transzformacio_deflalas_leakage.R - Skálázás, deflálás, data leakage
# ==============================================================================
library(dplyr)

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- data.frame(
  orszag = rep(c("HU", "DE"), each = 5),
  ev = rep(2020:2024, 2),
  nominal_ber = c(403, 439, 515, 571, 646, 3975, 4100, 4280, 4460, 4630),
  cpi_2020 = c(100, 105.1, 120.3, 141.5, 146.7, 100, 103.1, 110.2, 116.7, 119.3),
  gdp_defl = c(100, 106.4, 121.8, 139.2, 148.0, 100, 103.0, 109.1, 115.9, 119.5),
  pps_ar   = c(0.62, 0.65, 0.69, 0.75, 0.76, 1.07, 1.08, 1.09, 1.11, 1.11), # EU27=1
  nepesseg = c(rep(9.6, 5), rep(83.2, 5))
)

# 1. Logaritmizálás, skálázás, binning, súlyozott átlag, deflálás (CPI / GDP-deflátor / PPS)
df <- df |>
  mutate(
    log_ber      = log(nominal_ber),
    log1p_ber    = log1p(nominal_ber),                                       # 0-t is tartalmazó sorhoz
    z_ber        = as.numeric(scale(nominal_ber)),                           # Z-score standardizálás
    minmax_01    = (nominal_ber - min(nominal_ber)) / diff(range(nominal_ber)),
    ber_kateg    = cut(nominal_ber, breaks = c(0, 500, 1000, Inf), labels = c("Alacsony", "Közepes", "Magas")),
    ber_kvart    = ntile(nominal_ber, 4),
    real_cpi     = nominal_ber * (100 / cpi_2020),                           # CPI deflálás
    real_gdp_def = nominal_ber * (100 / gdp_defl),                           # GDP-deflátorral
    ber_pps      = nominal_ber / pps_ar                                      # Vásárlóerő-paritás (PPS)
  )
cat("Népességgel súlyozott átlag PPS bér:", weighted.mean(df$ber_pps, df$nepesseg), "\n")

# 2. Adatszivárgás (data leakage) elkerülése: tanítóhalmaz statisztikáival transzformáljuk a tesztet!
set.seed(1)
idx <- sample(nrow(df), size = floor(0.7 * nrow(df)))
train <- df[idx, ]; test <- df[-idx, ]

mu_tr <- mean(train$real_cpi, na.rm = TRUE)
sd_tr <- sd(train$real_cpi, na.rm = TRUE)
med_tr <- median(train$real_cpi, na.rm = TRUE)

train$x_scaled <- (ifelse(is.na(train$real_cpi), med_tr, train$real_cpi) - mu_tr) / sd_tr
test$x_scaled  <- (ifelse(is.na(test$real_cpi),  med_tr, test$real_cpi)  - mu_tr) / sd_tr # Csak train mu/sd!
# Tidymodels alternatíva: recipe(y ~ ., data = train) |> step_impute_median(all_numeric_predictors()) |> step_normalize(...)
print(head(test[, c("orszag", "ev", "real_cpi", "x_scaled")]))
