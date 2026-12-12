# ==============================================================================
# 01_adatelokeszites/02_hiany_outlier_imputalas.R - Hiányok, imputálás, outlierek, Cook/Leverage
# ==============================================================================
library(tidyverse)

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- tibble(
  id = 1:30,
  csoport = rep(c("A", "B"), each = 15),
  x = c(runif(28, 10, 40), 99, 150),
  y = c(20 + 1.5 * runif(28, 10, 40) + rnorm(28, 0, 3), 50, -999)
)

# 1. Hibakód átírása (99 -> NA), irreális érték kiszűrése, hiányarány & flag
df <- df |>
  mutate(
    x = na_if(x, 99),
    y = if_else(between(y, 0, 500), y, NA_real_),
    x_na_flag = as.integer(is.na(x))
  )

print(df |> summarise(across(everything(), ~ round(mean(is.na(.x)) * 100, 1))))

# 2. Imputálás: globális medián, csoportos medián, regressziós imputálás
df <- df |>
  mutate(x_med = replace_na(x, median(x, na.rm = TRUE))) |>
  mutate(x_csop_med = replace_na(x, median(x, na.rm = TRUE)), .by = csoport)

m_imp <- lm(y ~ x_csop_med, data = df)
df <- df |> mutate(y_imp = coalesce(y, predict(m_imp, newdata = df)))

# 3. Outlierek: IQR szabály, Z-score, Cook-távolság és Leverage
m <- lm(y_imp ~ x_csop_med, data = df)
q <- quantile(df$x_csop_med, c(0.25, 0.75)); iqr <- q[2] - q[1]

df <- df |> mutate(
  out_iqr  = !between(x_csop_med, q[1] - 1.5 * iqr, q[2] + 1.5 * iqr),
  out_z    = abs(as.numeric(scale(x_csop_med))) > 3,
  cook     = cooks.distance(m),
  leverage = hatvalues(m)
)
cat("Cook > 4/n sorok:", which(df$cook > 4 / nrow(df)),
    "| Magas leverage:", which(df$leverage > 2 * length(coef(m)) / nrow(df)), "\n")
