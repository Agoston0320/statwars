# ==============================================================================
# 05_idosorelemzes/02_egyvaltozos_elorejelzes.R - CCF, ADF, ACF/PACF, SARIMAX, ETS, Naive
# ==============================================================================
library(tidyverse); library(forecast); library(tseries)
# ADAT: 1 sor = 1 időpont, időben rendezve, NA nélkül (y_ts = ts objektum).

df <- df |> arrange(datum)
y_ts <- ts(df$ertek, start = c(2018, 1), frequency = 12)

# --- 1. Keresztkorreláció, Stacionaritás (ADF/KPSS), ACF/PACF, Differenciálás ---
df_cc <- df |> drop_na(x, ertek)
ccf(diff(df_cc$x), diff(df_cc$ertek), lag.max = 12)            # k < 0: x megelőzi y-t!
adf.test(y_ts); kpss.test(y_ts)                                # ADF H0: nem stac.; KPSS H0: stac.
acf(diff(y_ts)); pacf(diff(y_ts))                              # AR és MA rend meghatározása
ndiffs(y_ts); nsdiffs(y_ts)                                    # ajánlott differenciálások száma

# --- 2. Modellek (Train/Test backtest): ARIMA/SARIMA, ARIMAX, ETS, Naive ---
train_ts <- window(y_ts, end = c(2023, 12)); teszt_ts <- window(y_ts, start = c(2024, 1))
m_arima  <- auto.arima(train_ts); checkresiduals(m_arima)      # Ljung-Box: maradék fehérzaj legyen (p > 0.05)
x_mat    <- df |> drop_na(x1, x2) |> select(x1, x2) |> as.matrix()
m_arimax <- auto.arima(y_ts, xreg = x_mat)                     # forecast(m_arimax, xreg = x_uj_mat)
m_ets    <- ets(train_ts)                                      # Exponenciális simítás

fc <- forecast(m_arima, h = length(teszt_ts))
plot(fc)
naive(train_ts, h = length(teszt_ts)); snaive(train_ts, h = length(teszt_ts)) # Benchmark modellek
accuracy(fc, teszt_ts)                                         # Out-of-sample RMSE, MAE, MAPE kiértékelés
