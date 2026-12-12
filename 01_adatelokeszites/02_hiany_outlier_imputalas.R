# ==============================================================================
# 01_adatelokeszites/02_hiany_outlier_imputalas.R - Hiányok, imputálás, outlierek, Cook/Leverage
# ==============================================================================
library(dplyr)

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- data.frame(
  id = 1:30,
  csoport = rep(c("A", "B"), each = 15),
  x = c(runif(28, 10, 40), 99, 150),             # 99 = hibakód, 150 = extrém outlier
  y = c(20 + 1.5 * runif(28, 10, 40) + rnorm(28, 0, 3), 50, -999) # -999 = irreális
)

# 1. Értékek átírása (hibakódok -> NA) és irreális értékek kiszűrése
df <- df |>
  mutate(
    x = na_if(x, 99),
    y = ifelse(between(y, 0, 500), y, NA)        # irreális negatív érték ki
  )

# 2. Hiányarány számolása (%) + Hiányzó érték Flag
cat("Hiányarány (%):\n"); print(round(colMeans(is.na(df)) * 100, 1))
df <- df |> mutate(x_na_flag = as.integer(is.na(x)))

# 3. Imputálás: a) globális medián, b) csoportos medián, c) regressziós imputálás
df$x_med <- ifelse(is.na(df$x), median(df$x, na.rm = TRUE), df$x)
df <- df |> group_by(csoport) |> mutate(x_csop_med = ifelse(is.na(x), median(x, na.rm = TRUE), x)) |> ungroup()

m_imp <- lm(y ~ x_csop_med, data = df)
df$y_imp <- ifelse(is.na(df$y), predict(m_imp, newdata = df), df$y)

# 4. Outlierek detektálása: IQR-szabály és Z-score
q <- quantile(df$x_csop_med, c(0.25, 0.75))
iqr <- q[2] - q[1]
df$out_iqr <- df$x_csop_med < (q[1] - 1.5 * iqr) | df$x_csop_med > (q[2] + 1.5 * iqr)
df$out_z   <- abs(as.numeric(scale(df$x_csop_med))) > 3

# 5. Cook-távolság és tőkeáttétel (leverage)
m <- lm(y_imp ~ x_csop_med, data = df)
df$cook <- cooks.distance(m)
df$leverage <- hatvalues(m)
cat("Befolyásoló sorok (Cook > 4/n):", which(df$cook > 4 / nrow(df)), "\n")
cat("Magas tőkeáttétel (hat > 2p/n):", which(df$leverage > 2 * length(coef(m)) / nrow(df)), "\n")
