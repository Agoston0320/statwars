# Deflálás (CPI/PPS) és súlyozott átlagok/arányok

library(tidyverse)
source("00_setup/00_stilus.R")

# Deflálás utolsó év árszínvonalára és PPS kiigazítás
bazis_index <- df %>% filter(ev_valtozo == max(ev_valtozo, na.rm = TRUE)) %>% pull(index_valtozo) %>% first()

df <- df %>%
  mutate(
    real_valtozo = nominal_valtozo * (bazis_index / index_valtozo),
    valtozo_pps  = nominal_valtozo / (pli_index / 100)
  )

# Súlyozott átlag csoportonként és súlyozott arány
df %>%
  filter(!is.na(valtozonev), !is.na(suly_valtozo)) %>%
  group_by(csoport_valtozo) %>%
  summarise(sulyozott_atlag = formaz_hu(weighted.mean(valtozonev, w = suly_valtozo)), .groups = "drop")

df %>%
  count(kategoria_valtozo, wt = suly_valtozo) %>%
  mutate(arany_pct = formaz_hu(n / sum(n) * 100, 1))
