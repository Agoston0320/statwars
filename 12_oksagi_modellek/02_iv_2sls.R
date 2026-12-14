# Instrumentális változók (Naiv OLS HC3 vs. 1-IV vs. 2-IV 2SLS, 1. lépcső F > 20, Sargan, ITT/Wald & ábra)

library(tidyverse)
library(fixest)
library(sandwich)
library(lmtest)
library(broom)
source("00_setup/00_stilus.R")

df_iv <- df %>% drop_na(cel_valtozo, endogen_x, instrumentum_z1, instrumentum_z2, kontroll1, kontroll2)

# 1. Naiv OLS (HC3) vs. 1 instrumentumos 2SLS vs. túlazonosított 2SLS + Sargan-teszt
m_ols     <- lm(cel_valtozo ~ endogen_x + kontroll1 + kontroll2, data = df_iv)
m_iv_just <- feols(cel_valtozo ~ kontroll1 + kontroll2 | 0 | endogen_x ~ instrumentum_z1, data = df_iv, vcov = "HC1")
m_iv_over <- feols(cel_valtozo ~ kontroll1 + kontroll2 | 0 | endogen_x ~ instrumentum_z1 + instrumentum_z2, data = df_iv, vcov = "HC1")

etable(m_ols, m_iv_just, m_iv_over, vcov = list(vcovHC(m_ols, type = "HC3"), "HC1", "HC1"))
fitstat(m_iv_over, ~ ivf1 + wh + sargan) # ivf1 > 10 (szigorúan > 20!), wh p < 0.05 (endogén!), sargan p > 0.05

# 2. Első lépcső (First Stage) együtthatók, Redukált forma (ITT) & bináris Wald-arány
summary(m_iv_over, stage = 1)
m_rf <- feols(cel_valtozo ~ instrumentum_z1 + kontroll1 + kontroll2, data = df_iv, vcov = "HC1")
summary(m_rf)
# Bináris z esetén Wald-becslő = coef(m_rf)["instrumentum_z1"] / coef(summary(m_iv_just, stage = 1))["instrumentum_z1"]

# 3. Ábrák: 1. lépcsős relevancia + Naiv OLS vs. 2SLS összehasonlítás (95% CI)
ggplot(df_iv, aes(x = instrumentum_z1, y = endogen_x)) + geom_point(alpha = 0.25, color = szin_taupe) +
  geom_smooth(method = "lm", se = TRUE, color = szin_fo) + labs(title = "Első lépcső: instrumentum-relevancia", x = "Instrumentum (Z1)", y = "Endogén változó")
ggsave("output/02_iv_first_stage.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

ols_hc3_t <- coeftest(m_ols, vcov = vcovHC(m_ols, type = "HC3")) %>% tidy(conf.int = TRUE) %>% filter(term == "endogen_x") %>% mutate(modell = "Naiv OLS (HC3)")
tidy(m_iv_over, conf.int = TRUE) %>% filter(term == "fit_endogen_x") %>% mutate(modell = "2SLS (2 instr.)") %>%
  bind_rows(ols_hc3_t) %>%
  ggplot(aes(x = modell, y = estimate, ymin = conf.low, ymax = conf.high)) + geom_hline(yintercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_pointrange(size = 0.8, color = szin_fo) + labs(title = "Naiv OLS vs. 2SLS hatásbecslés (95% CI)", x = NULL, y = "Becslés")
ggsave("output/02_iv_ols_vs_2sls.png", width = 8, height = 5, dpi = 300, bg = szin_hatter)
