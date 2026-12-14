# Egyváltozós idősor: ADF + KPSS, CCF (train-en!), Naive/SNaive, SARIMA, ARIMAX, ETS, 1-lépéses RMSE & Diebold-Mariano

library(tidyverse)
library(forecast)
library(urca)
source("00_setup/00_stilus.R")

# Hézagmentes idősor megőrzése belső NA interpolációval (ne dobjunk ki sort!) + min. 2 teljes szezon tesztre (h = 24)
df_ido <- df %>% arrange(datum_valtozo) %>%
  mutate(cel_valtozo = as.numeric(na.interp(cel_valtozo)), x1 = as.numeric(na.interp(x1)))
y_ts <- ts(df_ido$cel_valtozo, start = c(year(min(df_ido$datum_valtozo)), month(min(df_ido$datum_valtozo))), frequency = 12)
h    <- 24
y_tr <- subset(y_ts, end = length(y_ts) - h); y_te <- subset(y_ts, start = length(y_ts) - h + 1)
x_tr <- as.matrix(df_ido[1:(length(y_ts) - h), "x1", drop = FALSE])
x_te <- as.matrix(df_ido[(length(y_ts) - h + 1):length(y_ts), "x1", drop = FALSE])

# 1. Diagnosztika CSAK train-en: CCF, páros ADF + KPSS szinten és differencián, ACF/PACF
ccf(diff(x_tr[, 1]), diff(as.numeric(y_tr)))
adf_lvl <- ur.df(y_tr, type = "trend", selectlags = "AIC"); adf_dif <- ur.df(diff(y_tr), type = "drift", selectlags = "AIC")
kps_lvl <- ur.kpss(y_tr, type = "tau"); kps_dif <- ur.kpss(diff(y_tr), type = "mu")
tibble(Teszt = c("ADF (szint)", "ADF (diff)", "KPSS (szint)", "KPSS (diff)"),
       Stat = c(adf_lvl@teststat[1], adf_dif@teststat[1], kps_lvl@teststat, kps_dif@teststat),
       Krit_5 = c(adf_lvl@cval[1, "5pct"], adf_dif@cval[1, "5pct"], kps_lvl@cval[1, "5pct"], kps_dif@cval[1, "5pct"]))
ggtsdisplay(diff(y_tr))
if (nsdiffs(y_tr) > 0) ggtsdisplay(diff(diff(y_tr), lag = frequency(y_tr)))

# 2. Modellek + reziduum-diagnosztika (Ljung-Box): Naive, SNaive, SARIMA, ARIMAX, ETS
fit_arima  <- auto.arima(y_tr, seasonal = TRUE, ic = "aicc")
fit_arimax <- auto.arima(y_tr, xreg = x_tr, seasonal = TRUE, ic = "aicc")
fit_ets    <- ets(y_tr)
summary(fit_arimax); summary(fit_ets); checkresiduals(fit_arima)

fc_naive <- naive(y_tr, h = h); fc_snaive <- snaive(y_tr, h = h)
fc_arima <- forecast(fit_arima, h = h); fc_ets <- forecast(fit_ets, h = h); fc_arimax <- forecast(fit_arimax, xreg = x_te, h = h)

# 3. Multi-step (h) és 1-lépéses (RMSE_1s) teszthiba + Diebold-Mariano próba
x_all <- as.matrix(df_ido[, "x1", drop = FALSE])
e_arima_1s  <- as.numeric(y_te - tail(fitted(Arima(y_ts, model = fit_arima)), h))
e_arimax_1s <- as.numeric(y_te - tail(fitted(Arima(y_ts, model = fit_arimax, xreg = x_all)), h))
e_ets_1s    <- as.numeric(y_te - tail(fitted(ets(y_ts, model = fit_ets, use.initial.values = TRUE)), h))

rbind(
  Naive  = c(accuracy(fc_naive,  y_te)["Test set", c("RMSE", "MAE", "MAPE")], RMSE_1s = NA),
  SNaive = c(accuracy(fc_snaive, y_te)["Test set", c("RMSE", "MAE", "MAPE")], RMSE_1s = NA),
  SARIMA = c(accuracy(fc_arima,  y_te)["Test set", c("RMSE", "MAE", "MAPE")], RMSE_1s = sqrt(mean(e_arima_1s^2))),
  ARIMAX = c(accuracy(fc_arimax, y_te)["Test set", c("RMSE", "MAE", "MAPE")], RMSE_1s = sqrt(mean(e_arimax_1s^2))),
  ETS    = c(accuracy(fc_ets,    y_te)["Test set", c("RMSE", "MAE", "MAPE")], RMSE_1s = sqrt(mean(e_ets_1s^2)))
)
dm.test(e_arimax_1s, e_ets_1s, alternative = "two.sided", h = 1, power = 2)

# 4. ARIMAX (80/95% sáv) vs. ETS pontelőrejelzés és tényadat ábra
autoplot(fc_arimax) + autolayer(fc_ets$mean, series = "ETS (pont)", color = szin_fo, linetype = "dashed") +
  autolayer(y_te, series = "Tényadat", color = szin_szoveg) + theme_verseny() +
  labs(title = "ARIMAX (80/95% sáv) vs. ETS előrejelzés", subtitle = paste0(h, " időszakos teszthorizont"), x = "Idő", y = "Érték")
ggsave("output/03_arimax_vs_ets.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
