# ==============================================================================
# 04_okonometria/03_valoszinusegi_modellek.R - LPM, Logit, Probit & Kalibráció
# ==============================================================================
library(dplyr); library(ggplot2); library(lmtest); library(sandwich); library(marginaleffects)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 400
df <- data.frame(x1 = runif(n, -2, 2), x2 = rnorm(n)) |>
  mutate(y = rbinom(n, 1, plogis(-0.4 + 1.3 * x1 + 0.6 * x2)))

# 1. LPM (HC3 SE), Logit és Probit + Átlagos marginális hatások (AME)
m_lpm   <- lm(y ~ x1 + x2, data = df)
m_logit <- glm(y ~ x1 + x2, data = df, family = binomial("logit"))
m_probit <- glm(y ~ x1 + x2, data = df, family = binomial("probit"))

cat("=== LPM (HC3) ===\n"); print(coeftest(m_lpm, vcovHC(m_lpm, "HC3")))
cat("=== Logit AME ===\n"); print(avg_slopes(m_logit)[, c("term", "estimate", "p.value")])
cat("=== Probit AME ===\n"); print(avg_slopes(m_probit)[, c("term", "estimate", "p.value")])

# 2. Illeszkedési és kalibrációs mutatók (R2, Brier, McFadden R2, Log-loss, PCP)
p_hat <- pmin(pmax(fitted(m_logit), 1e-9), 1 - 1e-9)
brier   <- mean((df$y - p_hat)^2)
logloss <- -mean(df$y * log(p_hat) + (1 - df$y) * log(1 - p_hat))
mcfadden <- 1 - m_logit$deviance / m_logit$null.deviance
pcp <- mean((p_hat >= 0.5) == df$y)
cat(sprintf("\nLPM R2=%.3f | McFadden R2=%.3f | Brier=%.4f | Log-loss=%.4f | PCP=%.1f%%\n",
            summary(m_lpm)$r.squared, mcfadden, brier, logloss, 100 * pcp))

# 3. Kalibrációs görbe (decilis binekben: becsült vs. tényleges arány)
cal_df <- data.frame(y = df$y, p = p_hat, bin = ntile(p_hat, 10)) |>
  group_by(bin) |> summarise(pred_atlag = mean(p), teny_arany = mean(y), .groups = "drop")

p_cal <- ggplot(cal_df, aes(pred_atlag, teny_arany)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.1) + geom_point(size = 3, color = SW_COLORS["terracotta"]) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) + theme_statwars(13) +
  labs(title = "Kalibrációs görbe (Logit decilisek)", x = "Becsült valószínűség", y = "Tényleges arány")
save_plot(p_cal, "valszinuseg_kalibracio.png", "square")
