# ==============================================================================
# 03_timeseries/03_ts_var_granger_irf.R - CCF, Granger-okság & Jordà LP IRF
# ==============================================================================
library(dplyr); library(ggplot2); library(lmtest); library(sandwich)
source("00_setup/00_theme_helpers.R")

# --- Demo stacionárius adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
T_len <- 90
e_s <- rnorm(T_len, 0, 1.5); e_y <- rnorm(T_len, 0, 0.5)
d_energia <- numeric(T_len); d_inflacio <- numeric(T_len)
for (t in 3:T_len) {
  d_energia[t]  <- 0.45 * d_energia[t - 1] + e_s[t]
  d_inflacio[t] <- 0.35 * d_inflacio[t - 1] + 0.42 * d_energia[t - 1] + 0.25 * d_energia[t - 2] + e_y[t]
}
df <- data.frame(d_energia, d_inflacio)

# 1. Keresztkorreláció (CCF) és Granger-okság
cc <- ccf(df$d_energia, df$d_inflacio, lag.max = 8, plot = FALSE)
p_ccf <- ggplot(data.frame(lag = as.numeric(cc$lag), acf = as.numeric(cc$acf)), aes(lag, acf)) +
  geom_hline(yintercept = c(-1.96, 1.96) / sqrt(nrow(df)), linetype = "dashed", color = SW_COLORS["terracotta"]) +
  geom_segment(aes(xend = lag, yend = 0), color = SW_COLORS["navy"], linewidth = 1.1) +
  geom_point(color = SW_COLORS["navy"], size = 2.5) + theme_statwars(13) +
  labs(title = "CCF: Energiaár -> Infláció (negatív lag = energia vezet)", x = "Lag", y = "r")
save_plot(p_ccf, "ts_ccf_vezetes.png", "half")

print(grangertest(d_inflacio ~ d_energia, order = 3, data = df))
print(grangertest(d_energia ~ d_inflacio, order = 3, data = df))

# 2. Jordà Local Projections Impulzus-válasz (IRF, Newey-West SE)
H <- 10; L <- 2
irf_df <- bind_rows(lapply(0:H, function(h) {
  reg <- data.frame(
    y_h = lead(df$d_inflacio, h), x0 = df$d_energia,
    x1 = lag(df$d_energia, 1), x2 = lag(df$d_energia, 2),
    y1 = lag(df$d_inflacio, 1), y2 = lag(df$d_inflacio, 2)
  ) |> na.omit()
  m  <- lm(y_h ~ ., data = reg)
  se <- sqrt(NeweyWest(m, lag = max(1, h), prewhite = FALSE)["x0", "x0"])
  b  <- coef(m)["x0"]
  data.frame(h = h, hatas = b, lo = b - 1.645 * se, hi = b + 1.645 * se)
}))
print(round(irf_df, 3))

p_irf <- ggplot(irf_df, aes(h, hatas)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS["terracotta"], alpha = 0.22) +
  geom_line(color = SW_COLORS["terracotta"], linewidth = 1.3) + geom_point(color = SW_COLORS["terracotta"], size = 2.8) +
  scale_x_continuous(breaks = 0:H) + theme_statwars(13) +
  labs(title = "Impulzus-válasz (Jordà LP IRF, 90% CI)", x = "Eltelt időszak (h)", y = "Inflációs válasz")
save_plot(p_irf, "ts_irf_atgyuruzes.png", "wide")
