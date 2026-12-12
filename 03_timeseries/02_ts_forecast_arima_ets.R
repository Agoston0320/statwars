# ==============================================================================
# 03_timeseries/02_ts_forecast_arima_ets.R - Előrejelzés & Backtest (ARIMA vs ETS)
# ==============================================================================
library(forecast); library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
dates <- seq.Date(as.Date("2019-01-01"), as.Date("2025-12-01"), by = "month")
t_seq <- seq_along(dates)
df <- data.frame(
  datum = dates,
  ertek = 120 + 0.55 * t_seq + 8 * sin(2 * pi * t_seq / 12) + as.numeric(arima.sim(list(ar = 0.6), length(dates))) * 2.2
)
ts_all <- ts(df$ertek, start = c(2019, 1), frequency = 12)

# 1. Backtest az utolsó 12 hónapon (RMSE & MAPE összehasonlítás)
h_test <- 12
n <- length(ts_all)
train <- window(ts_all, end = time(ts_all)[n - h_test])
test  <- window(ts_all, start = time(ts_all)[n - h_test + 1])

fc_ar  <- forecast(auto.arima(train), h = h_test)
fc_ets <- forecast(ets(train), h = h_test)
fc_sn  <- snaive(train, h = h_test)

acc <- rbind(
  ARIMA  = accuracy(fc_ar, test)["Test set", c("RMSE", "MAE", "MAPE")],
  ETS    = accuracy(fc_ets, test)["Test set", c("RMSE", "MAE", "MAPE")],
  SNaive = accuracy(fc_sn, test)["Test set", c("RMSE", "MAE", "MAPE")]
)
print(round(acc, 2))

# 2. Győztes modell teljes adaton + Ljung-Box maradék-teszt + Fan chart (12 hó)
m_best <- if (acc["ARIMA", "RMSE"] <= acc["ETS", "RMSE"]) auto.arima(ts_all) else ets(ts_all)
fc <- forecast(m_best, h = 12, level = c(80, 95))
cat("Ljung-Box p =", round(Box.test(resid(fc), lag = 12, type = "Ljung-Box")$p.value, 4), "\n")

fc_df <- data.frame(
  datum = seq.Date(max(df$datum), by = "month", length.out = 13)[-1],
  mean = as.numeric(fc$mean), lo80 = as.numeric(fc$lower[, 1]), hi80 = as.numeric(fc$upper[, 1]),
  lo95 = as.numeric(fc$lower[, 2]), hi95 = as.numeric(fc$upper[, 2])
)

p_fc <- ggplot() +
  geom_line(data = df, aes(datum, ertek), color = SW_COLORS["ink"], linewidth = 1) +
  geom_ribbon(data = fc_df, aes(datum, ymin = lo95, ymax = hi95), fill = SW_COLORS["navy"], alpha = 0.14) +
  geom_ribbon(data = fc_df, aes(datum, ymin = lo80, ymax = hi80), fill = SW_COLORS["navy"], alpha = 0.28) +
  geom_line(data = fc_df, aes(datum, mean), color = SW_COLORS["navy"], linewidth = 1.2) +
  geom_vline(xintercept = max(df$datum), linetype = "dashed", color = SW_COLORS["taupe"]) +
  theme_statwars(13) + labs(title = "Előrejelzés (80% és 95% bizonytalansági sáv)", x = NULL, y = "Érték")
save_plot(p_fc, "ts_elorejelzes_fanchart.png", "wide")
