# Instrumentális változók (IV / 2SLS) + 1. lépcsős F-teszt

library(tidyverse)
library(fixest)

iv_mod <- feols(cel_valtozo ~ kontroll1 + kontroll2 | 0 | endogen_x ~ instrumentum_z, data = df, vcov = "HC1")
summary(iv_mod)
fitstat(iv_mod, ~ ivf + wh) # ivf > 10 kívánatos
