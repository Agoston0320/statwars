# Egyváltozós idősor-modellezés: CCF, ADF, ACF/PACF, Naive/SNaive, Auto-SARIMA, ARIMAX, ETS

library(tidyverse)
library(forecast)
library(tseries)
source("00_setup/00_stilus.R")

df_ido <- df %>% arrange(datum_valtozo) %>% drop_na(cel_valtozo, x1)
y_ts   <- ts(df_ido$cel_valtozo, start = c(year(min(df_ido$datum_valtozo)), month(min(df_ido$datum_valtozo))), frequency = 12)
h      <- 12
y_tr   <- subset(y_ts, end = length(y_ts) - h)
y_te   <- subset(y_ts, start = length(y_ts) - h + 1)

# Diagnosztika: CCF, ADF stacionaritás, ACF/PACF
ccf(diff(df_ido$x1), diff(df_ido$cel_valtozo))
adf.test(y_tr)
ggtsdisplay(diff(y_tr))

# Modellek: Naive, SNaive, Auto-SARIMA, ARIMAX, ETS
fc_naive  <- naive(y_tr, h = h)
fc_snaive <- snaive(y_tr, h = h)
fc_arima  <- forecast(auto.arima(y_tr, seasonal = TRUE), h = h)
fc_ets    <- forecast(ets(y_tr), h = h)
fc_arimax <- forecast(auto.arima(y_tr, xreg = as.matrix(df_ido[1:(length(y_ts) - h), "x1"])), xreg = as.matrix(df_ido[(length(y_ts) - h + 1):length(y_ts), "x1"]), h = h)

rbind(
  Naive   = accuracy(fc_naive,  y_te)["Test set", c("RMSE", "MAE", "MAPE")],
  SNaive  = accuracy(fc_snaive, y_te)["Test set", c("RMSE", "MAE", "MAPE")],
  SARIMA  = accuracy(fc_arima,  y_te)["Test set", c("RMSE", "MAE", "MAPE")],
  ARIMAX  = accuracy(fc_arimax, y_te)["Test set", c("RMSE", "MAE", "MAPE")],
  ETS     = accuracy(fc_ets,    y_te)["Test set", c("RMSE", "MAE", "MAPE")]
)

autoplot(fc_arima) + autolayer(y_te, series = "Valós", color = szin_szoveg) + theme_verseny() +
  labs(title = "SARIMA előrejelzés vs. valós adat", subtitle = "12 időszakos teszthorizont", x = "Idő", y = "Érték")
ggsave("output/03_arima_elorejelzes.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
