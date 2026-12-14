# Kvantilis regresszió (5-kvantilises rács, nid vs boot SE, meredekség Wald-próba) & Robusztus M/MM-regresszió

library(tidyverse)
library(quantreg)
library(robustbase)
library(sandwich)
library(lmtest)
source("00_setup/00_stilus.R")

df_qr <- df %>% drop_na(cel_valtozo, x1, x2, x3)

# 1. OLS (HC3) vs. Huber M-becslés (MASS::rlm) vs. Tukey MM-becslés (robustbase::lmrob) & súlydiagnosztika
lm_ols    <- lm(cel_valtozo ~ x1 + x2 + x3, data = df_qr)
ols_hc3   <- coeftest(lm_ols, vcov = vcovHC(lm_ols, type = "HC3"))
rlm_huber <- MASS::rlm(cel_valtozo ~ x1 + x2 + x3, data = df_qr, psi = MASS::psi.huber, k = 1.345)
mm_mod    <- lmrob(cel_valtozo ~ x1 + x2 + x3, data = df_qr)

tibble(
  Valtozo = names(coef(lm_ols)), OLS_est = coef(lm_ols), OLS_se = ols_hc3[, "Std. Error"],
  Huber_est = coef(rlm_huber), MM_est = coef(mm_mod), MM_se = summary(mm_mod)$coefficients[, "Std. Error"],
  Elteres_OLS_MM = abs(coef(lm_ols) - coef(mm_mod))
)
df_qr %>% mutate(mm_suly = mm_mod$rweights) %>% filter(mm_suly < 0.20) %>% arrange(mm_suly) # lesúlyozott / 0 súlyú outlierek!

# 2. Kvantilis regresszió: 5 elemű rács (0.10..0.90), nid & bootstrap SE + meredekség-egyenlőségi Wald F-próba (q10 vs q90)
tau_racs <- c(0.10, 0.25, 0.50, 0.75, 0.90)
rq_racs  <- rq(cel_valtozo ~ x1 + x2 + x3, data = df_qr, tau = tau_racs)
summary(rq_racs, se = "nid")
set.seed(42); summary(rq_racs, se = "boot")
anova(rq(cel_valtozo ~ x1 + x2 + x3, data = df_qr, tau = 0.10), rq(cel_valtozo ~ x1 + x2 + x3, data = df_qr, tau = 0.90), joint = FALSE)

# 3. Többváltozós kvantilis együtthatópálya-diagram OLS és MM referenciavonalakkal (facet_wrap!)
tau_seq <- seq(0.10, 0.90, by = 0.05)
rq_sum  <- summary(rq(cel_valtozo ~ x1 + x2 + x3, data = df_qr, tau = tau_seq), se = "nid")
qr_palya <- map_dfr(seq_along(tau_seq), \(i) {
  cf <- rq_sum[[i]]$coefficients
  tibble(tau = tau_seq[i], Valtozo = rownames(cf), becsles = cf[, 1], se = cf[, 2])
}) %>% filter(Valtozo != "(Intercept)")
ref_v <- tibble(Valtozo = names(coef(lm_ols))[-1], OLS = coef(lm_ols)[-1], MM = coef(mm_mod)[-1])

ggplot(qr_palya, aes(x = tau, y = becsles)) +
  geom_ribbon(aes(ymin = becsles - 1.96 * se, ymax = becsles + 1.96 * se), fill = szin_fo, alpha = 0.2) +
  geom_line(color = szin_fo, linewidth = 1.1) +
  geom_hline(data = ref_v, aes(yintercept = OLS), linetype = "dashed", color = szin_szoveg) +
  geom_hline(data = ref_v, aes(yintercept = MM), linetype = "dotted", color = szin_taupe, linewidth = 1) +
  facet_wrap(~ Valtozo, scales = "free_y") +
  labs(title = "Kvantilis regressziós együtthatópálya (tau = 0,10–0,90)", subtitle = "Szaggatott: OLS | Pontozott: MM-becslés | Sáv: 95% CI (nid)", x = "Kvantilis (tau)", y = "Parciális hatás")
ggsave("output/01_kvantilis_regresszio.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
