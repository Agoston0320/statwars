# Panelmodellek (FE, RE, Hausman-teszt, TWFE)

library(tidyverse)
library(plm)
library(fixest)

fe_plm <- plm(cel_valtozo ~ x1 + x2, data = df, index = c("egyen_id", "ido_id"), model = "within")
re_plm <- plm(cel_valtozo ~ x1 + x2, data = df, index = c("egyen_id", "ido_id"), model = "random")
phtest(fe_plm, re_plm)

# TWFE (egyén + idő fix hatás, egyén szerint klaszterezett SE)
summary(feols(cel_valtozo ~ x1 + x2 | egyen_id + ido_id, data = df, vcov = ~ egyen_id))
