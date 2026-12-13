# Oaxaca-Blinder dekompozíció (csoportkülönbség felbontása)

library(tidyverse)
library(oaxaca)

df_oax  <- df %>% drop_na(cel_valtozo, x1, x2, x3, csoport_binaris) %>% mutate(csop_01 = as.numeric(as.factor(csoport_binaris)) - 1)
oax_mod <- oaxaca(cel_valtozo ~ x1 + x2 + x3 | csop_01, data = df_oax, R = 100)

oax_mod$y
oax_mod$twofold$overall
