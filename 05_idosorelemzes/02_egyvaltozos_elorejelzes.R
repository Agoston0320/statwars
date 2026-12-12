# ==============================================================================
# 05_idosorelemzes/02_egyvaltozos_elorejelzes.R - CCF, ADF, ACF/PACF, ARIMA/SARIMAX, ETS, Naive
# ==============================================================================
library(forecast); library(urca); library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
dates <- seq.Date(as.Date("2019-01-01"), as.Date("2025-12-01"), by = "month")
t_s <- seq_along(dates)
x_exog <- 10 + 0.1 * t_s + rnorm(length(dates), 0, 1)
df <- data.frame(
  datum = dates, x_exog = x_exog,
  y = 110 + 0.5 * t_s + 0.8 * x_exog + 8 * sin(2 * pi * t_s / 12) + as.numeric(arima.sim(list(ar = 0.5), length(dates)))
)
ts_y <- ts(df$y, start = c(2019, 1), frequency = 12)

# 1. Keresztkorreláció (CCF), ADF-teszt (stacionaritás), ACF/PACF, differenciálás
cc <- ccf(diff(df$x_exog), diff(df$y), lag.max = 6, plot = FALSE)
cat("ADF-teszt (drift):\n"); print(summary(ur.df(ts_y, type = "drift", selectlags = "AIC"))@teststat)
cat("Ajánlott differenciálás (ndiffs, nsdiffs):", ndiffs(ts_y), nsdiffs(ts_y), "\n")
acf_v <- acf(diff(ts_y), plot = FALSE)$acf[2:5]; pacf_v <- pacf(diff(ts_y), plot = FALSE)$acf[1:4]

# 2. Backtest: SARIMA vs. SARIMAX vs. ETS vs. Naive & Seasonal Naive
h <- 12; n <- length(ts_y)
tr_y <- window(ts_y, end = time(ts_y)[n - h]); te_y <- window(ts_y, start = time(ts_y)[n - h + 1])
tr_x <- df$x_exog[1:(n - h)];                  te_x <- df$x_exog[(n - h + 1):n]

fc_sarima  <- forecast(auto.arima(tr_y), h = h)
fc_sarimax <- forecast(auto.arima(tr_y, xreg = tr_x), xreg = te_x)
fc_ets     <- forecast(ets(tr_y), h = h)
fc_naive   <- naive(tr_y, h = h)
fc_snaive  <- snaive(tr_y, h = h)

acc <- rbind(
  SARIMA  = accuracy(fc_sarima,  te_y)["Test set", c("RMSE", "MAE", "MAPE")],
  SARIMAX = accuracy(fc_sarimax, te_y)["Test set", c("RMSE", "MAE", "MAPE")],
  ETS     = accuracy(fc_ets,     te_y)["Test set", c("RMSE", "MAE", "MAPE")],
  Naive   = accuracy(fc_naive,   te_y)["Test set", c("RMSE", "MAE", "MAPE")],
  SNaive  = accuracy(fc_snaive,  te_y)["Test set", c("RMSE", "MAE", "MAPE")]
)
print(round(acc, 2))

# 3. Végső előrejelzés Fan Chart (80% / 95% CI)
fc <- forecast(auto.arima(ts_y), h = 12, level = c(80, 95))
fc_df <- data.frame(
  datum = seq.Date(max(df$datum), by = "month", length.out = 13)[-1],
  m = as.numeric(fc$mean), l80 = as.numeric(fc$lower[, 1]), u80 = as.numeric(fc$upper[, 1]),
  l95 = as.numeric(fc$lower[, 2]), u95 = as.numeric(fc$upper[, 2])
)
p_fc <- ggplot() +
  geom_line(data = df, aes(datum, y), color = SW_COLORS["ink"], linewidth = 1) +
  geom_ribbon(data = fc_df, aes(datum, ymin = l95, ymax = u95), fill = SW_COLORS["navy"], alpha = 0.14) +
  geom_ribbon(data = fc_df, aes(datum, ymin = l80, ymax = u80), fill = SW_COLORS["navy"], alpha = 0.28) +
  geom_line(data = fc_df, aes(datum, m), color = SW_COLORS["navy"], linewidth = 1.2) +
  theme_statwars(13) + labs(title = "SARIMA előrejelzés (80% és 95% sáv)", x = NULL, y = "Érték")
save_plot(p_fc, "ts_elorejelzes_fanchart.png", "wide")
