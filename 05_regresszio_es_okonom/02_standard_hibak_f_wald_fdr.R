# Standard hibák (Homo, HC0, HC3, CR1, 2-irányú klaszter, Wild bootstrap), Wald F-teszt, SE-infláció & FDR

library(tidyverse)
library(sandwich)
library(lmtest)
library(car)
library(fixest)
library(broom)
source("00_setup/00_stilus.R")

mod <- lm(cel_valtozo ~ x1 + x2 + x3, data = df)

# 1. Standard hibák: klasszikus, HC0, HC3, egy- és kétirányú klaszterezett (CR1 / CGM) + Wild cluster bootstrap (G < 15-20!)
coeftest(mod)
coeftest(mod, vcov = vcovHC(mod, type = "HC0"))
coeftest(mod, vcov = vcovHC(mod, type = "HC3"))
coeftest(mod, vcov = vcovCL(mod, cluster = ~ klaszter_valtozo))
coeftest(mod, vcov = vcovCL(mod, cluster = ~ klaszter_valtozo + ev_valtozo))
feols(cel_valtozo ~ x1 + x2 + x3, data = df, vcov = ~ klaszter_valtozo + ev_valtozo)

set.seed(42)
coeftest(mod, vcov = vcovBS(mod, cluster = ~ klaszter_valtozo, type = "wild", R = 999))

# 2. SE összehasonlító táblázat & relatív infláció (> 1,2 küszöb) + ábra
se_tbl <- tibble(
  valtozo = names(coef(mod)), beta = coef(mod),
  SE_OLS = sqrt(diag(vcov(mod))), SE_HC0 = sqrt(diag(vcovHC(mod, type = "HC0"))),
  SE_HC3 = sqrt(diag(vcovHC(mod, type = "HC3"))), SE_CR1 = sqrt(diag(vcovCL(mod, cluster = ~ klaszter_valtozo))),
  SE_2W  = sqrt(diag(vcovCL(mod, cluster = ~ klaszter_valtozo + ev_valtozo)))
) %>% mutate(inflacio_cr1 = SE_CR1 / SE_OLS, inflacio_2w = SE_2W / SE_OLS)

se_tbl %>% filter(valtozo != "(Intercept)") %>% pivot_longer(starts_with("SE_"), names_to = "tipus", values_to = "se") %>%
  group_by(valtozo) %>% mutate(rel_pct = (se / se[tipus == "SE_OLS"] - 1) * 100) %>% filter(tipus != "SE_OLS") %>%
  ggplot(aes(x = valtozo, y = rel_pct, fill = tipus)) + geom_col(position = "dodge") +
  geom_hline(yintercept = 20, linetype = "dashed", color = szin_fo) + coord_flip() +
  labs(title = "SE relatív növekedése az OLS-hez képest", x = NULL, y = "Eltérés (%)", fill = NULL)
ggsave("output/02_se_osszehasonlitas.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# 3. Klaszterezett (CR1) és HC3 Wald-tesztek + Bonferroni / FDR (Benjamini-Hochberg)
vc_cr1 <- vcovCL(mod, cluster = ~ klaszter_valtozo)
linearHypothesis(mod, c("x2 = 0", "x3 = 0"), vcov. = vcovHC(mod, type = "HC3"))
linearHypothesis(mod, c("x1 = 0", "x2 = 0"), vcov. = vc_cr1)
linearHypothesis(mod, "x1 = x2", vcov. = vc_cr1)

tidy(coeftest(mod, vcov = vcovHC(mod, type = "HC3"))) %>% filter(term != "(Intercept)") %>%
  mutate(p_bonf = p.adjust(p.value, "bonferroni"), p_fdr = p.adjust(p.value, "BH"))
