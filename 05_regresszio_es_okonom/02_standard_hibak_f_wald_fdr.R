# Standard hibák (Homo, HC3, Klaszterezett, Bootstrap), F/Wald-teszt és Bonferroni/FDR korrekció

library(tidyverse)
library(sandwich)
library(lmtest)
library(car)
library(broom)

mod <- lm(cel_valtozo ~ x1 + x2 + x3, data = df)

# Standard hibák
coeftest(mod)
coeftest(mod, vcov = vcovHC(mod, type = "HC3"))
coeftest(mod, vcov = vcovCL(mod, cluster = ~ klaszter_valtozo))
coeftest(mod, vcov = vcovBS(mod, R = 500))

# Részleges Wald-teszt (HC3-mal) és többszörös tesztelés korrekciója
linearHypothesis(mod, c("x2 = 0", "x3 = 0"), vcov. = vcovHC(mod, type = "HC3"))
tidy(coeftest(mod, vcov = vcovHC(mod, type = "HC3"))) %>%
  filter(term != "(Intercept)") %>%
  mutate(p_bonf = p.adjust(p.value, "bonferroni"), p_fdr = p.adjust(p.value, "BH"))
