# ==============================================================================
# 03_timeseries/02_ts_forecast_arima_ets.R
# KSH STAT WARS UNI 2026 - Idősor előrejelzés & Backtest (ARIMA vs. ETS vs. Naive)
# ==============================================================================
# Mikor használd? Ha jövőbeli előrejelzést vagy forgatókönyvet kérnek!
#   Nem csak "lő egy jóslatot", hanem az utolsó H időszakon hiteles backtestet
#   csinál (RMSE, MAE, MAPE), Ljung-Box maradék-teszttel igazolja a modellt,
#   és 80%/95% bizonytalansági sávval rajzol fan chartot.
# Mit ad ki? abrak/ts_elorejelzes_fanchart.png
# Csomagigény: forecast, dplyr, ggplot2
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("forecast", "dplyr", "ggplot2"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO  <- TRUE
DATE_COL  <- "datum"
VAL_COL   <- "ertek"
FREQ      <- 12    # 12 = havi, 4 = negyedéves
H_TEST    <- 12    # Backtest teszt ablak hossza (utolsó H időpont)
H_FC      <- 12    # Jövőbeli előrejelzési horizont
SAVE_DIR  <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  dates <- seq.Date(as.Date("2019-01-01"), as.Date("2025-12-01"), by = "month")
  t_seq <- seq_along(dates)
  df <- data.frame(
    datum = dates,
    ertek = 120 + 0.55 * t_seq + 8 * sin(2 * pi * t_seq / 12) + arima.sim(list(ar = 0.6), n = length(dates)) * 2.2
  )
}

df <- df %>% dplyr::arrange(.data[[DATE_COL]])
d_vec <- as.Date(df[[DATE_COL]])
start_yr <- as.integer(format(d_vec[1], "%Y"))
start_pr <- if (FREQ == 12) as.integer(format(d_vec[1], "%m")) else if (FREQ == 4) ceiling(as.integer(format(d_vec[1], "%m")) / 3) else 1L
ts_all <- stats::ts(df[[VAL_COL]], start = c(start_yr, start_pr), frequency = FREQ)

cat("\n=== 1. STACIONARITÁS ÉS DIFFERENCIÁLÁS-IGÉNY ===\n")
cat("Ajánlott nem-szezonális differenciák száma (ndiffs):", forecast::ndiffs(ts_all), "\n")
if (FREQ > 1) cat("Ajánlott szezonális differenciák száma (nsdiffs):", forecast::nsdiffs(ts_all), "\n")

# === 2. TRAIN / TEST BACKTEST VALIDÁCIÓ =======================================
n_tot <- length(ts_all)
h_bt  <- min(H_TEST, floor(n_tot * 0.25))
ts_train <- stats::window(ts_all, end = stats::time(ts_all)[n_tot - h_bt])
ts_test  <- stats::window(ts_all, start = stats::time(ts_all)[n_tot - h_bt + 1])

m_arima_bt <- forecast::auto.arima(ts_train)
m_ets_bt   <- forecast::ets(ts_train)
fc_arima_bt <- forecast::forecast(m_arima_bt, h = h_bt)
fc_ets_bt   <- forecast::forecast(m_ets_bt, h = h_bt)
fc_naive_bt <- forecast::snaive(ts_train, h = h_bt)

acc_row <- function(fc_obj, name) {
  a <- forecast::accuracy(fc_obj, ts_test)
  data.frame(
    Modell = name,
    RMSE   = round(a["Test set", "RMSE"], 3),
    MAE    = round(a["Test set", "MAE"], 3),
    MAPE   = round(a["Test set", "MAPE"], 2),
    stringsAsFactors = FALSE
  )
}

acc_tbl <- dplyr::bind_rows(
  acc_row(fc_arima_bt, "Auto-ARIMA"),
  acc_row(fc_ets_bt,   "ETS (Exponenci\u00e1lis sim\u00edt\u00e1s)"),
  acc_row(fc_naive_bt, "Szezon\u00e1lis Naiv (Benchmark)")
) %>% dplyr::arrange(RMSE)

cat("\n=== 2. BACKTEST PONTOSSÁG (UTOLSÓ", h_bt, "IDŐPONT) ===\n")
print(acc_tbl, row.names = FALSE)

# Győztes modell újrabecslése a TELJES adaton
best_name <- acc_tbl$Modell[1]
m_final <- if (grepl("ARIMA", best_name)) {
  forecast::auto.arima(ts_all)
} else if (grepl("ETS", best_name)) {
  forecast::ets(ts_all)
} else {
  forecast::snaive(ts_all, h = H_FC)
}

fc_final <- if (inherits(m_final, "forecast")) m_final else forecast::forecast(m_final, h = H_FC, level = c(80, 95))
lb_test <- stats::Box.test(stats::residuals(fc_final), lag = min(12, length(ts_all) - 2), type = "Ljung-Box")
cat(sprintf("\nGyőztes modell: %s | Ljung-Box maradék-teszt p = %.4f %s\n",
            best_name, lb_test$p.value, ifelse(lb_test$p.value > 0.05, "(Fehér zaj = OK)", "(Maradt autokorreláció)")))

# === 3. CANVA-STÍLUSÚ FAN CHART (80% & 95% SÁV) ===============================
step_by <- if (FREQ == 12) "month" else if (FREQ == 4) "quarter" else "year"
fc_dates <- seq.Date(d_vec[length(d_vec)], by = step_by, length.out = H_FC + 1)[-1]

hist_df <- data.frame(datum = d_vec, ertek = as.numeric(ts_all))
fc_df <- data.frame(
  datum  = fc_dates,
  mean   = as.numeric(fc_final$mean),
  lo80   = as.numeric(fc_final$lower[, 1]),
  hi80   = as.numeric(fc_final$upper[, 1]),
  lo95   = as.numeric(fc_final$lower[, 2]),
  hi95   = as.numeric(fc_final$upper[, 2])
)

p_fc <- ggplot() +
  geom_line(data = hist_df, aes(x = datum, y = ertek, color = "T\u00e9nyadat"), linewidth = 1.05) +
  geom_ribbon(data = fc_df, aes(x = datum, ymin = lo95, ymax = hi95), fill = SW_COLORS["navy"], alpha = 0.14) +
  geom_ribbon(data = fc_df, aes(x = datum, ymin = lo80, ymax = hi80), fill = SW_COLORS["navy"], alpha = 0.26) +
  geom_line(data = fc_df, aes(x = datum, y = mean, color = "El\u0151rejelz\u00e9s (80%/95% CI)"), linewidth = 1.25) +
  geom_vline(xintercept = as.numeric(max(d_vec)), linetype = "dashed", color = SW_COLORS["taupe"]) +
  scale_color_manual(
    values = c("T\u00e9nyadat" = unname(SW_COLORS["ink"]), "El\u0151rejelz\u00e9s (80%/95% CI)" = unname(SW_COLORS["navy"])),
    name = NULL
  ) +
  theme_statwars(base_size = 13) +
  labs(
    title = sprintf("El\u0151rejelz\u00e9s (%d id\u0151szakra): %s", H_FC, best_name),
    subtitle = sprintf("Backtest (%d id\u0151szak): RMSE = %.2f | MAPE = %.2f%% | Ljung-Box p = %.3f",
                       h_bt, acc_tbl$RMSE[1], acc_tbl$MAPE[1], lb_test$p.value),
    x = NULL, y = VAL_COL
  )
save_plot(p_fc, "ts_elorejelzes_fanchart.png", layout = "wide", dir = SAVE_DIR)
