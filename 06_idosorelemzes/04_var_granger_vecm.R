# Többváltozós idősorok: VAR, Granger-okság, IRF, Engle-Granger, Johansen és VECM

library(tidyverse)
library(vars)
library(urca)
library(tseries)
source("00_setup/00_stilus.R")

adat_mat  <- df %>% arrange(datum_valtozo) %>% select(y1, y2, y3) %>% drop_na()
adat_diff <- adat_mat %>% mutate(across(everything(), ~ . - lag(.))) %>% drop_na()

# 1. Stacionárius VAR, Granger-okság és IRF
p_opt   <- max(1, as.numeric(VARselect(adat_diff, lag.max = 6, type = "const")$selection["SC(n)"]))
var_mod <- VAR(adat_diff, p = p_opt, type = "const")
causality(var_mod, cause = "y1")$Granger
plot(irf(var_mod, impulse = "y1", response = "y2", n.ahead = 12, boot = TRUE, runs = 200))

# 2. Engle-Granger (2 változóra), Johansen kointegráció és VECM
adf.test(residuals(lm(y1 ~ y2, data = adat_mat)))
jo_teszt <- ca.jo(adat_mat, type = "trace", ecdet = "const", K = max(2, p_opt))
summary(jo_teszt)
summary(cajorls(jo_teszt, r = 1)$rlm)
