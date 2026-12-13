# Viszonyszámok (megoszlási, koordinációs, intenzitási, lánc/bázis, területi)

library(tidyverse)
source("00_setup/00_stilus.R")

df <- df %>%
  filter(!is.na(valtozonev)) %>%
  group_by(csoport_valtozo) %>%
  arrange(ev_valtozo) %>%
  mutate(
    megoszlasi_pct   = valtozonev / sum(valtozonev) * 100,
    koordinacios_pct = valtozo1 / valtozo2 * 100,
    intenzitasi_1000 = valtozonev / alap_valtozo * 1000,
    lanc_index       = valtozonev / lag(valtozonev) * 100,
    bazis_index      = valtozonev / first(valtozonev) * 100,
    atlaghoz_pct     = valtozonev / mean(valtozonev) * 100
  ) %>%
  ungroup()

df %>% select(csoport_valtozo, ev_valtozo, megoszlasi_pct, intenzitasi_1000, lanc_index, bazis_index) %>% head(10)
