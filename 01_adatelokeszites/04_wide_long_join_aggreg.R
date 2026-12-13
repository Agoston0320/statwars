# Wide-long átforgatás, táblák összekapcsolása és területi/időbeli aggregáció

library(tidyverse)

# Wide -> Long és Long -> Wide
df_long <- df_wide %>% pivot_longer(cols = -azonosito_valtozo, names_to = "ev_valtozo", values_to = "valtozonev") %>% mutate(ev_valtozo = as.numeric(ev_valtozo))
df_wide <- df_long %>% pivot_wider(names_from = kategoria_valtozo, values_from = valtozonev, values_fill = 0)

# Összekapcsolás kulcs alapján és nem illeszkedők ellenőrzése
df <- left_join(df1, df2, by = "kulcs_valtozo")
anti_join(df1, df2, by = "kulcs_valtozo")

# Területi/időbeli aggregálás súlyozott átlaggal
df_agg <- df %>%
  filter(!is.na(valtozonev), !is.na(suly_valtozo)) %>%
  group_by(csoport_valtozo, ev_valtozo) %>%
  summarise(osszeg = sum(valtozonev), sulyozott_atlag = weighted.mean(valtozonev, w = suly_valtozo), .groups = "drop")
