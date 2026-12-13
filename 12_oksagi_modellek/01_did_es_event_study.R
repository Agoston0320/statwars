# Difference-in-Differences (TWFE DiD) és dinamikus Event Study

library(tidyverse)
library(fixest)
source("00_setup/00_stilus.R")

esemeny_ev <- 2019
df_did <- df %>%
  drop_na(egyen_id, ido_id, cel_valtozo, kezelt_csoport) %>%
  mutate(kezeles_aktiv = kezelt_csoport * if_else(ido_id >= esemeny_ev, 1, 0), rel_ido = ido_id - esemeny_ev)

summary(feols(cel_valtozo ~ kezeles_aktiv | egyen_id + ido_id, data = df_did, vcov = ~ egyen_id))
iplot(feols(cel_valtozo ~ i(rel_ido, kezelt_csoport, ref = -1) | egyen_id + ido_id, data = df_did, vcov = ~ egyen_id))
