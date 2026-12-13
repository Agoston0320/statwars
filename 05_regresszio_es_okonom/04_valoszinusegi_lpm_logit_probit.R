# Valószínűségi modellek (LPM HC3, Logit OR/AME, Probit AME) és kalibráció/illeszkedés

library(tidyverse)
library(sandwich)
library(lmtest)
library(marginaleffects)
source("00_setup/00_stilus.R")

df_b       <- df %>% drop_na(cel_binaris, x1, x2, x3)
mod_lpm    <- lm(cel_binaris ~ x1 + x2 + x3, data = df_b)
mod_logit  <- glm(cel_binaris ~ x1 + x2 + x3, data = df_b, family = binomial("logit"))
mod_probit <- glm(cel_binaris ~ x1 + x2 + x3, data = df_b, family = binomial("probit"))

# Súlyozott változatok (quasibinomial kell nem egész súlyoknál):
mod_lpm_s   <- lm(cel_binaris ~ x1 + x2 + x3, data = df_b, weights = suly_valtozo)
mod_logit_s <- glm(cel_binaris ~ x1 + x2 + x3, data = df_b, family = quasibinomial("logit"), weights = suly_valtozo)

# Együtthatók és átlagos marginális hatások (HC3)
coeftest(mod_lpm, vcov = vcovHC(mod_lpm, type = "HC3"))
exp(coef(mod_logit))
avg_slopes(mod_logit, vcov = "HC3")
avg_slopes(mod_probit, vcov = "HC3")

# Illeszkedési és kalibrációs mutatók (Logit-ra)
y      <- df_b$cel_binaris
p_hat  <- predict(mod_logit, type = "response")
p_clip <- pmin(pmax(p_hat, 1e-15), 1 - 1e-15)

c(
  Efron_R2    = formaz_hu(1 - sum((y - p_hat)^2) / sum((y - mean(y))^2), 3),
  Tjur_R2     = formaz_hu(mean(p_hat[y == 1]) - mean(p_hat[y == 0]), 3),
  McFadden_R2 = formaz_hu(1 - as.numeric(logLik(mod_logit)) / as.numeric(logLik(glm(cel_binaris ~ 1, data = df_b, family = binomial))), 3),
  Brier       = formaz_hu(mean((p_hat - y)^2), 4),
  Log_Loss    = formaz_hu(-mean(y * log(p_clip) + (1 - y) * log(1 - p_clip)), 4),
  PCP_pct     = formaz_hu(mean((p_hat >= 0.5) == y) * 100, 1)
)

# Kalibrációs görbe
kal_df <- tibble(y = y, p_hat = p_hat) %>% mutate(bin = ntile(p_hat, 10)) %>% group_by(bin) %>% summarise(josolt = mean(p_hat), valos = mean(y), .groups = "drop")
ggplot(kal_df, aes(x = josolt, y = valos)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_line(color = szin_fo, linewidth = 1.1) + geom_point(color = szin_fo, size = 2.8) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Kalibrációs görbe", subtitle = "Jósolt valószínűség vs. tényleges arány", x = "Jósolt p", y = "Valós arány")
ggsave("output/04_kalibracio.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
