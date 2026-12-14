# Valószínűségi modellek (LPM HC3, Logit OR/AME, Probit AME, beágyazott illeszkedés, Hosmer-Lemeshow & kalibráció)

library(tidyverse)
library(sandwich)
library(lmtest)
library(broom)
library(marginaleffects)
source("00_setup/00_stilus.R")

df_b       <- df %>% drop_na(cel_binaris, x1, x2, x3)
df_bs      <- df %>% drop_na(cel_binaris, x1, x2, x3, suly_valtozo) %>% filter(suly_valtozo > 0)
mod_lpm    <- lm(cel_binaris ~ x1 + x2 + x3, data = df_b)
mod_logit  <- glm(cel_binaris ~ x1 + x2 + x3, data = df_b, family = binomial("logit"))
mod_probit <- glm(cel_binaris ~ x1 + x2 + x3, data = df_b, family = binomial("probit"))

# 1. LPM tartomány-ellenőrzés ([0,1] és [0.15, 0.85]) & tökéletes szeparáció ellenőrzése
p_lpm <- predict(mod_lpm)
c(kivul_01_db = sum(p_lpm < 0 | p_lpm > 1), kivul_01_pct = formaz_hu(mean(p_lpm < 0 | p_lpm > 1) * 100, 1), kivul_1585_pct = formaz_hu(mean(p_lpm < 0.15 | p_lpm > 0.85) * 100, 1))
any(summary(mod_logit)$coefficients[, "Std. Error"] > 10) # > 10 szeparáció-gyanú; ellenőrizd: table(df_b$cel_binaris, df_b$kategoria_valtozo)

# 2. HC3 együtthatók, OR 95% CI, Probit skálaarány (~1.6), AME & súlyozott változatok (quasibinomial!)
coeftest(mod_lpm, vcov = vcovHC(mod_lpm, type = "HC3"))
coeftest(mod_logit, vcov = vcovHC(mod_logit, type = "HC3")) %>% tidy(conf.int = TRUE) %>% mutate(OR = exp(estimate), OR_lo = exp(conf.low), OR_hi = exp(conf.high))
coeftest(mod_probit, vcov = vcovHC(mod_probit, type = "HC3"))
coef(mod_logit) / coef(mod_probit)                         # közel ~1.6
avg_slopes(mod_logit, vcov = "HC3"); avg_slopes(mod_probit, vcov = "HC3")

mod_lpm_s <- lm(cel_binaris ~ x1 + x2 + x3, data = df_bs, weights = suly_valtozo)
mod_logit_s <- glm(cel_binaris ~ x1 + x2 + x3, data = df_bs, family = quasibinomial("logit"), weights = suly_valtozo)
mod_probit_s <- glm(cel_binaris ~ x1 + x2 + x3, data = df_bs, family = quasibinomial("probit"), weights = suly_valtozo)
avg_slopes(mod_logit_s, vcov = "HC3"); avg_slopes(mod_probit_s, vcov = "HC3")

# 3. Beágyazott modellek illeszkedése (logLik, McFadden, AIC, BIC, Brier, Efron, Tjur, PCP)
y <- df_b$cel_binaris; p_hat <- predict(mod_logit, type = "response")
mod_null <- glm(cel_binaris ~ 1, data = df_b, family = binomial("logit")); ll0 <- as.numeric(logLik(mod_null))
list(Null = mod_null, Egyszeru = glm(cel_binaris ~ x1, data = df_b, family = binomial("logit")), Teljes = mod_logit) %>%
  imap_dfr(~ { p <- predict(.x, type = "response"); ll <- as.numeric(logLik(.x)); p_c <- pmin(pmax(p, 1e-15), 1 - 1e-15)
    tibble(Modell = .y, McFadden_R2 = formaz_hu(1 - ll / ll0, 4), Efron_R2 = formaz_hu(1 - sum((y - p)^2) / sum((y - mean(y))^2), 4),
           Tjur_R2 = formaz_hu(mean(p[y == 1]) - mean(p[y == 0]), 4), Brier = formaz_hu(mean((y - p)^2), 4),
           LogLoss = formaz_hu(-mean(y * log(p_c) + (1 - y) * log(1 - p_c)), 4), AIC = formaz_hu(AIC(.x), 1), BIC = formaz_hu(BIC(.x), 1)) })

# 4. Hosmer-Lemeshow próba + 95%-os CI kalibrációs görbe + LPM/Logit/Probit S-görbe ábra
G <- 10 # ritka eseménynél G = 5 vagy 8
kal_df <- tibble(y = y, p_hat = p_hat) %>% mutate(bin = ntile(p_hat, G)) %>% group_by(bin) %>%
  summarise(n = n(), obs_sum = sum(y), exp_sum = sum(p_hat), josolt = mean(p_hat), valos = mean(y),
            se = sqrt(valos * (1 - valos) / n), ci_lo = pmax(0, valos - 1.96 * se), ci_hi = pmin(1, valos + 1.96 * se), .groups = "drop")
hl_chi2 <- sum((kal_df$obs_sum - kal_df$exp_sum)^2 / pmax(kal_df$n * kal_df$josolt * (1 - kal_df$josolt), 1e-9))
hl_p <- pchisq(hl_chi2, df = G - 2, lower.tail = FALSE); c(HL_chi2 = hl_chi2, HL_p = hl_p)

ggplot(kal_df, aes(x = josolt, y = valos)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.02, color = szin_fo, alpha = 0.7) +
  geom_line(color = szin_fo, linewidth = 1.1) + geom_point(color = szin_fo, size = 2.8) + coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Kalibrációs görbe (95%-os CI)", subtitle = paste0("Hosmer–Lemeshow p = ", formaz_hu(hl_p, 3)), x = "Jósolt p", y = "Valós arány")
ggsave("output/04_kalibracio.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

tibble(x1 = seq(min(df_b$x1), max(df_b$x1), length.out = 200), x2 = mean(df_b$x2), x3 = mean(df_b$x3)) %>%
  mutate(LPM = predict(mod_lpm, .), Logit = predict(mod_logit, ., type = "response"), Probit = predict(mod_probit, ., type = "response")) %>%
  pivot_longer(c(LPM, Logit, Probit), names_to = "Modell", values_to = "p") %>%
  ggplot(aes(x = x1, y = p, color = Modell, linetype = Modell)) + geom_hline(yintercept = c(0, 1), linetype = "dotted", color = szin_taupe) +
  geom_line(linewidth = 1.1) + scale_color_manual(values = c(LPM = szin_szoveg, Logit = szin_fo, Probit = szin_masodik)) +
  labs(title = "LPM, Logit és Probit valószínűségi görbék", x = "x1", y = "Jósolt valószínűség", color = NULL, linetype = NULL)
ggsave("output/04_lpm_logit_probit_gorbek.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
