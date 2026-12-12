# ==============================================================================
# 03_timeseries/01_ts_stl_hp_breaks.R - STL bontás, HP-szűrő & Töréspontok
# ==============================================================================
library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
dates <- seq.Date(as.Date("2018-01-01"), as.Date("2025-12-01"), by = "month")
t_seq <- seq_along(dates)
df <- data.frame(
  datum = dates,
  ertek = 100 + 0.32 * t_seq + ifelse(dates >= as.Date("2022-03-01"), 16 + 0.35 * pmax(0, t_seq - 50), 0) +
    4.5 * sin(2 * pi * t_seq / 12) + rnorm(length(dates), 0, 1.8)
)

# 1. STL szezonális dekompozíció (freq = 12 havi, 4 negyedéves)
ts_obj <- ts(df$ertek, start = c(2018, 1), frequency = 12)
stl_m  <- stl(ts_obj, s.window = "periodic", robust = TRUE)$time.series
df$sa  <- df$ertek - as.numeric(stl_m[, "seasonal"])

stl_df <- data.frame(
  datum = rep(df$datum, 4),
  komponens = factor(rep(c("1. Nyers", "2. Trend", "3. Szezonális", "4. Sokk"), each = nrow(df))),
  y = c(df$ertek, as.numeric(stl_m[, "trend"]), as.numeric(stl_m[, "seasonal"]), as.numeric(stl_m[, "remainder"]))
)
p_stl <- ggplot(stl_df, aes(datum, y)) + geom_line(color = SW_COLORS["navy"], linewidth = 0.9) +
  facet_wrap(~komponens, ncol = 1, scales = "free_y") + theme_statwars(12) +
  labs(title = "STL idősor-dekompozíció", x = NULL, y = NULL)
save_plot(p_stl, "ts_stl_dekompozicio.png", "full")

# 2. Hodrick-Prescott (HP) szűrő (lambda: havi=14400, negyedéves=1600, éves=100)
n <- nrow(df); lambda <- 14400
D <- diff(diag(n), differences = 2)
df$hp_trend  <- as.numeric(solve(diag(n) + lambda * crossprod(D), df$sa))
df$hp_ciklus <- 100 * (df$sa - df$hp_trend) / df$hp_trend

p_hp <- ggplot(df, aes(datum, hp_ciklus, fill = hp_ciklus > 0)) +
  geom_col(show.legend = FALSE) + geom_hline(yintercept = 0) +
  scale_fill_manual(values = c("TRUE" = unname(SW_COLORS["navy"]), "FALSE" = unname(SW_COLORS["terracotta"]))) +
  theme_statwars(13) + labs(title = "HP-ciklus (eltérés a hosszú távú trendtől, %)", x = NULL, y = "%")
save_plot(p_hp, "ts_hp_ciklus.png", "wide")

# 3. Strukturális töréspont keresése (Sup-F Chow teszt)
rss0 <- sum(resid(lm(df$sa ~ t_seq))^2)
f_vec <- sapply(15:(n - 15), function(k) {
  rss1 <- sum(resid(lm(df$sa ~ t_seq * (t_seq >= k)))^2)
  ((rss0 - rss1) / 2) / (rss1 / (n - 4))
})
brk_date <- df$datum[(15:(n - 15))[which.max(f_vec)]]
cat("Legvalószínűbb töréspont:", format(brk_date), "| F =", round(max(f_vec), 1), "\n")

p_brk <- ggplot(df, aes(datum)) +
  annotate("rect", xmin = as.Date("2022-03-01"), xmax = as.Date("2023-06-01"),
           ymin = -Inf, ymax = Inf, fill = SW_COLORS["amber"], alpha = 0.16) +
  geom_line(aes(y = ertek), color = SW_COLORS["taupe"], linewidth = 0.8) +
  geom_line(aes(y = hp_trend), color = SW_COLORS["navy"], linewidth = 1.2) +
  geom_vline(xintercept = brk_date, linetype = "dashed", color = SW_COLORS["terracotta"], linewidth = 1) +
  theme_statwars(13) + labs(title = paste("Trend és strukturális töréspont:", brk_date), x = NULL, y = "Érték")
save_plot(p_brk, "ts_toresepont_esemenyek.png", "wide")
