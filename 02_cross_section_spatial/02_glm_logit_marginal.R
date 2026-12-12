# ==============================================================================
# 02_cross_section_spatial/02_glm_logit_marginal.R - Logit + AME, Fractional Logit, NegBin
# ==============================================================================
library(dplyr); library(ggplot2); library(marginaleffects); library(MASS)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 300
df <- data.frame(diploma = runif(n, 10, 45), tamogatas = rexp(n, 0.08), varos = rbinom(n, 1, 0.35))
p_true <- plogis(-3.2 + 0.11 * df$diploma + 0.05 * df$tamogatas + 0.75 * df$varos)
df <- df |> mutate(
  sikeres_01 = rbinom(n, 1, p_true),
  arany_01   = pmin(0.99, pmax(0.01, p_true * 0.9 + rnorm(n, 0, 0.05))),
  uj_ceg_db  = rnbinom(n, mu = exp(1.2 + 0.04 * diploma + 0.3 * varos), size = 3)
)

# 1. Bináris Logit + Átlagos marginális hatások (AME százalékpontban!)
m_logit <- glm(sikeres_01 ~ diploma + tamogatas + varos, data = df, family = binomial())
ame <- as.data.frame(avg_slopes(m_logit))
print(ame[, c("term", "estimate", "std.error", "p.value")])
cat("McFadden R2 =", round(1 - m_logit$deviance / m_logit$null.deviance, 3), "\n")

p_ame <- ggplot(ame, aes(estimate * 100, reorder(term, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_errorbar(aes(xmin = conf.low * 100, xmax = conf.high * 100),
                orientation = "y", width = 0.2, color = SW_COLORS["navy"], linewidth = 1) +
  geom_point(size = 3.5, color = SW_COLORS["terracotta"]) +
  theme_statwars(13) +
  labs(title = "Átlagos marginális hatások (Logit AME)", x = "Valószínűség-változás (százalékpont)", y = NULL)
save_plot(p_ame, "glm_ame_hatasok.png", "half")

# Prediktált valószínűségi görbe a diploma mentén
grid <- data.frame(diploma = seq(10, 45, length.out = 60),
                   tamogatas = median(df$tamogatas), varos = 0)
pr <- predict(m_logit, newdata = grid, type = "link", se.fit = TRUE)
grid$p <- plogis(pr$fit); grid$lo <- plogis(pr$fit - 1.96 * pr$se.fit); grid$hi <- plogis(pr$fit + 1.96 * pr$se.fit)

p_cur <- ggplot(grid, aes(diploma, p * 100)) +
  geom_ribbon(aes(ymin = lo * 100, ymax = hi * 100), fill = SW_COLORS["navy"], alpha = 0.18) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.3) + theme_statwars(13) +
  labs(title = "Prediktált siker-valószínűség", x = "Diplomások (%)", y = "Valószínűség (%)")
save_plot(p_cur, "glm_prediktalt_gorbe.png", "half")

# 2. Fractional Logit (0-1 arány/index célváltozóhoz)
m_frac <- glm(arany_01 ~ diploma + tamogatas + varos, data = df, family = quasibinomial())
cat("Fractional Logit vs OLS korreláció:", round(cor(fitted(m_frac), fitted(lm(arany_01 ~ diploma + tamogatas + varos, df))), 4), "\n")

# 3. Számlálási adat (Negatív Binomiális IRR = exp(beta))
m_nb <- glm.nb(uj_ceg_db ~ diploma + tamogatas + varos, data = df)
print(round(exp(coef(m_nb)), 3))
