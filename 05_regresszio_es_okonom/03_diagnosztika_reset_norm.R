# Regressziós diagnosztika: autokorreláció (DW/BG/Newey-West), Ramsey RESET és normalitás

library(tidyverse)
library(lmtest)
library(sandwich)
library(tseries)

df_ido <- df %>% arrange(ev_valtozo)
mod    <- lm(cel_valtozo ~ x1 + x2 + x3, data = df_ido)

dwtest(mod)
bgtest(mod, order = 1)
coeftest(mod, vcov = NeweyWest(mod))
resettest(mod, power = 2:3, type = "fitted")
jarque.bera.test(residuals(mod))
shapiro.test(head(residuals(mod), 5000))
