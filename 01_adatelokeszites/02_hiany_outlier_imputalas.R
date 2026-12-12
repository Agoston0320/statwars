# ==============================================================================
# 01_adatelokeszites/02_hiany_outlier_imputalas.R - Hiányok, imputálás, outlierek, Cook
# ==============================================================================
library(tidyverse)
# ADAT: 1 sor = 1 megfigyelés; numerikus (x1, x2, y) és csoport (factor/chr) oszlopok.

# --- 1. Értékek átírása (pl. 99 -> NA) & Hiányarány számolása ---
df <- df |> mutate(x1 = na_if(x1, 99), x1 = if_else(x1 < 0, NA_real_, x1))
colMeans(is.na(df)) * 100

# --- 2. Hiányzó érték Flag & Imputálás ---
df <- df |>
  mutate(x1_na_flag = as.integer(is.na(x1))) |>
  mutate(x1_med = replace_na(x1, median(x1, na.rm = TRUE))) |>
  mutate(x1_csop_med = replace_na(x1, median(x1, na.rm = TRUE)), .by = csoport)

m_imp <- lm(x1 ~ x2 + x3, data = df)                # célváltozót (y) modellhez NE imputálj (torzítja az R2-t és SE-t)!
df <- df |> mutate(x1_imp = coalesce(x1, predict(m_imp, newdata = df)))

# --- 3. Outlierek detektálása (IQR, Z-score) & Irreális értékek kiszűrése ---
q <- quantile(df$x1, c(0.25, 0.75), na.rm = TRUE); iqr <- q[2] - q[1]
df <- df |> mutate(
  out_iqr = !between(x1, q[1] - 1.5 * iqr, q[2] + 1.5 * iqr),
  out_z   = abs(as.numeric(scale(x1))) > 3
)
df_szurt <- df |> filter(between(arany, 0, 100), !out_iqr)

# --- 4. Cook-távolság és tőkeáttétel (leverage) ---
m <- lm(y ~ x1 + x2, data = df, na.action = na.exclude)
n_m <- nobs(m)
df <- df |> mutate(cook = cooks.distance(m), leverage = hatvalues(m))
df |> filter(cook > 4 / n_m | leverage > 2 * length(coef(m)) / n_m)
