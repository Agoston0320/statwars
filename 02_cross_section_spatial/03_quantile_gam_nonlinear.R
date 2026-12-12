# ==============================================================================
# 02_cross_section_spatial/03_quantile_gam_nonlinear.R - Kvantilis regresszió & GAM
# ==============================================================================
library(dplyr); library(ggplot2); library(quantreg); library(mgcv); library(broom)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 180
df <- data.frame(diploma = runif(n, 8, 45), auto = runif(n, 220, 520), meret = runif(n, 1, 18)) |>
  mutate(fejlettseg = 18 + 26 * log(diploma / 8) + 0.06 * auto + 0.25 * meret + rnorm(n, 0, 4))

# 1. Kvantilis regresszió (tau = 0.10 .. 0.90) vs. OLS
taus <- c(0.10, 0.25, 0.50, 0.75, 0.90)
m_ols <- lm(fejlettseg ~ diploma + auto + meret, data = df)
ols_df <- tidy(m_ols) |> filter(term != "(Intercept)") |> select(term, ols = estimate)

rq_df <- bind_rows(lapply(taus, function(t) {
  cf <- summary(rq(fejlettseg ~ diploma + auto + meret, tau = t, data = df), se = "nid")$coefficients
  data.frame(tau = t, term = rownames(cf), est = cf[, 1], lo = cf[, 1] - 1.96 * cf[, 2], hi = cf[, 1] + 1.96 * cf[, 2])
})) |> filter(term != "(Intercept)") |> left_join(ols_df, by = "term")

p_qr <- ggplot(rq_df, aes(tau, est)) +
  geom_hline(aes(yintercept = ols), linetype = "dashed", color = SW_COLORS["terracotta"]) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS["navy"], alpha = 0.18) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.1) + geom_point(color = SW_COLORS["navy"], size = 2.5) +
  facet_wrap(~term, scales = "free_y") + theme_statwars(12) +
  labs(title = "Kvantilis regresszió vs. OLS (piros szaggatott)", x = "Kvantilis (tau)", y = "Együttható")
save_plot(p_qr, "kvantilis_palya.png", "full")

# 2. GAM (nemlineáris spline) + F-teszt a lineáris OLS ellen
m_gam <- gam(fejlettseg ~ s(diploma, k = 5) + auto + meret, data = df, method = "REML")
print(anova(m_ols, m_gam, test = "F"))

grid <- data.frame(diploma = seq(8, 45, length.out = 80), auto = median(df$auto), meret = median(df$meret))
pr <- predict(m_gam, newdata = grid, se.fit = TRUE)
grid$gam <- pr$fit; grid$lo <- pr$fit - 1.96 * pr$se.fit; grid$hi <- pr$fit + 1.96 * pr$se.fit
grid$ols <- predict(m_ols, newdata = grid)

p_gam <- ggplot(grid, aes(diploma)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS["teal"], alpha = 0.2) +
  geom_line(aes(y = ols, color = "Lineáris OLS"), linetype = "dashed", linewidth = 1) +
  geom_line(aes(y = gam, color = "GAM spline"), linewidth = 1.3) +
  scale_color_manual(values = c("GAM spline" = unname(SW_COLORS["teal"]), "Lineáris OLS" = unname(SW_COLORS["terracotta"])), name = NULL) +
  theme_statwars(13) + labs(title = "Nemlinearitás ellenőrzése (GAM vs. OLS)", x = "Diplomások (%)", y = "Becsült fejlettség")
save_plot(p_gam, "gam_nemlinearis_hatas.png", "half")
