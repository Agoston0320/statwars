# ==============================================================================
# 07_sajat_extrak/02_kvantilis_regresszio.R - Kvantilis regresszió (+ GAM)
# ==============================================================================
library(dplyr); library(ggplot2); library(quantreg); library(mgcv); library(broom)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 180
df <- data.frame(diploma = runif(n, 8, 45), auto = runif(n, 220, 520)) |>
  mutate(fejlettseg = 18 + 26 * log(diploma / 8) + 0.06 * auto + rnorm(n, 0, 4) * (1 + 0.02 * diploma))

taus <- c(0.10, 0.25, 0.50, 0.75, 0.90)
m_ols <- lm(fejlettseg ~ diploma + auto, df)
ols_d <- tidy(m_ols) |> filter(term != "(Intercept)") |> select(term, ols = estimate)

rq_df <- bind_rows(lapply(taus, function(t) {
  cf <- summary(rq(fejlettseg ~ diploma + auto, tau = t, data = df), se = "nid")$coefficients
  data.frame(tau = t, term = rownames(cf), est = cf[, 1], lo = cf[, 1] - 1.96 * cf[, 2], hi = cf[, 1] + 1.96 * cf[, 2])
})) |> filter(term != "(Intercept)") |> left_join(ols_d, by = "term")

p_qr <- ggplot(rq_df, aes(tau, est)) +
  geom_hline(aes(yintercept = ols), linetype = "dashed", color = SW_COLORS["terracotta"]) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS["navy"], alpha = 0.18) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.1) + geom_point(color = SW_COLORS["navy"], size = 2.5) +
  facet_wrap(~term, scales = "free_y") + theme_statwars(12) +
  labs(title = "Kvantilis regresszió vs. OLS (piros szaggatott)", x = "Kvantilis (tau)", y = "Hatás")
save_plot(p_qr, "extra_kvantilis.png", "wide")

# GAM nemlinearitás-teszt (F-próba lineáris OLS ellen)
m_gam <- gam(fejlettseg ~ s(diploma, k = 5) + auto, data = df, method = "REML")
print(anova(m_ols, m_gam, test = "F"))
