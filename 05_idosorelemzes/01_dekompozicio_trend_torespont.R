# ==============================================================================
# 05_idosorelemzes/01_dekompozicio_trend_torespont.R - Dekompozíció, X-13, ráták, törések
# ==============================================================================
library(tidyverse); library(zoo); library(seasonal)
source("00_setup/00_theme_helpers.R")

# --- Demo havi idősor (döntőben cseréld a saját df-re!) ---
set.seed(2026)
dates <- seq(ymd("2018-01-01"), ymd("2025-12-01"), by = "month")
t_s <- seq_along(dates)
df <- tibble(
  datum = dates,
  y = (100 + 0.4 * t_s + if_else(dates >= ymd("2022-03-01"), 18 + 0.3 * pmax(0, t_s - 50), 0)) *
    (1 + 0.08 * sin(2 * pi * t_s / 12)) + rnorm(length(dates), 0, 1.2)
)
ts_y <- ts(df$y, start = c(2018, 1), frequency = 12)

# 1. Additív vs. multiplikatív dekompozíció & Szezonális indexek
dec_add <- decompose(ts_y, type = "additive")
dec_mul <- decompose(ts_y, type = "multiplicative")
cat("Multiplikatív szezonális indexek (Jan-Dec):\n"); print(round(dec_mul$figure, 3))

# 2. Mozgóátlagok, Holt-Winters, X-13ARIMA-SEATS & Növekedési ráták (MoM, QoQ, YoY)
hw_fit <- HoltWinters(ts_y)
m_x13  <- seas(ts_y)
df <- df |> mutate(
  ma12    = as.numeric(rollmean(y, k = 12, fill = NA)),
  sa_x13  = as.numeric(final(m_x13)),
  mom_pct = (y / lag(y, 1) - 1) * 100,
  qoq_pct = (y / lag(y, 3) - 1) * 100,
  yoy_pct = (y / lag(y, 12) - 1) * 100
)

# 3. Trendillesztés (lineáris, exponenciális, logaritmikus, polinomiális)
m_lin <- lm(y ~ t_s, df); m_exp <- lm(log(y) ~ t_s, df)
m_log <- lm(y ~ log(t_s), df); m_pol <- lm(y ~ poly(t_s, 2), df)
cat("Trend AIC (lin, log, poly2):", round(c(AIC(m_lin), AIC(m_log), AIC(m_pol)), 1), "\n")

# 4. Strukturális törések: Chow-teszt (adott dátumra) & Sup-F / Bai-Perron keresés
k_fix <- which(df$datum == ymd("2022-03-01"))
chow_f <- \(k, y, t) {
  rss0 <- sum(resid(lm(y ~ t))^2); rss1 <- sum(resid(lm(y ~ t * (t >= k)))^2)
  ((rss0 - rss1) / 2) / (rss1 / (length(y) - 4))
}
ks <- 15:(nrow(df) - 15)
f_prof <- map_dbl(ks, chow_f, y = df$sa_x13, t = t_s)
brk <- df$datum[ks[which.max(f_prof)]]
cat("Chow F (2022-03):", round(chow_f(k_fix, df$sa_x13, t_s), 1), "| Sup-F töréspont:", as.character(brk), "\n")

p_ts <- ggplot(df, aes(datum)) +
  geom_line(aes(y = y, color = "Nyers"), alpha = 0.65) +
  geom_line(aes(y = sa_x13, color = "X-13 SA"), linewidth = 1.2) +
  geom_vline(xintercept = brk, linetype = "dashed", color = SW_COLORS["terracotta"]) +
  scale_color_manual(values = c("Nyers" = unname(SW_COLORS["taupe"]), "X-13 SA" = unname(SW_COLORS["navy"])), name = NULL) +
  theme_statwars(13) + labs(title = "X-13ARIMA-SEATS szezonális kiigazítás és töréspont", x = NULL, y = "Érték")
save_plot(p_ts, "ts_x13_torespont.png", "wide")
