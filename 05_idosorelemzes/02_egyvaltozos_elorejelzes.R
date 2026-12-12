# ==============================================================================
# 05_idosorelemzes/02_egyvaltozos_elorejelzes.R - CCF, ADF, ACF/PACF, SARIMAX, ETS, Naive
# ==============================================================================
library(tidyverse); library(forecast); library(tseries)

y_ts <- ts(df$ertek, start = c(2018, 1), frequency = 12)

# --- 1. Keresztkorreláció, Stacionaritás (ADF), ACF/PACF, Differenciálás ---
ccf(diff(df$x), diff(df$ertek), lag.max = 12)                  # lag-hatások két sor között
adf.test(y_ts)                                                 # H0: egységgyök (nem stacionárius)
acf(diff(y_ts)); pacf(diff(y_ts))                              # AR és MA rend meghatározása
ndiffs(y_ts); nsdiffs(y_ts)                                    # ajánlott differenciálások száma

# --- 2. Modellek: ARIMA/SARIMA, ARIMAX/SARIMAX, ETS, Naive & Seasonal Naive ---
m_arima  <- auto.arima(y_ts)                                   # ARIMA / SARIMA
x_mat    <- df |> select(x1, x2) |> as.matrix()
m_arimax <- auto.arima(y_ts, xreg = x_mat)                     # ARIMAX / SARIMAX
# forecast(m_arimax, xreg = x_uj_mat)
m_ets    <- ets(y_ts)                                          # Exponenciális simítás

fc <- forecast(m_arima, h = 12)
plot(fc)
naive(y_ts, h = 12); snaive(y_ts, h = 12)                      # Benchmark modellek
accuracy(fc, teszt_ts)                                         # RMSE, MAE, MAPE kiértékelés
