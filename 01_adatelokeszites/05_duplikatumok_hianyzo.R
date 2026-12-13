# Duplikátumok törlése, hiányarány ellenőrzése, flag és medián/interpolációs pótlás

library(tidyverse)
library(zoo)

# Duplikátumok keresése és törlése
df %>% count(kulcs_valtozo, ev_valtozo) %>% filter(n > 1)
df <- df %>% distinct(kulcs_valtozo, ev_valtozo, .keep_all = TRUE)

# Hiányarány (%) oszloponként
round(colMeans(is.na(df)) * 100, 1)

# Flag és csoporton belüli medián-imputálás + idősoros interpoláció
df <- df %>%
  mutate(valtozonev_hianyzott = if_else(is.na(valtozonev), 1, 0)) %>%
  group_by(csoport_valtozo) %>%
  arrange(ev_valtozo) %>%
  mutate(
    valtozonev       = replace_na(valtozonev, median(valtozonev, na.rm = TRUE)),
    idosoros_valtozo = na.approx(idosoros_valtozo, na.rm = FALSE)
  ) %>%
  ungroup()
