# Szöveg normalizálása és dátumok/cellák felbontása

library(tidyverse)

# Szöveg tisztítás és dátum/cella szétszedés
df <- df %>%
  mutate(
    szoveg_valtozo = szoveg_valtozo %>% str_squish() %>% str_to_lower() %>% str_remove_all(fixed(".")),
    szoveg_valtozo = case_match(szoveg_valtozo, c("bp", "budapest ") ~ "budapest", .default = szoveg_valtozo),
    ev             = year(ymd(datum_valtozo)),
    honap          = month(ymd(datum_valtozo)),
    nap            = day(ymd(datum_valtozo))
  ) %>%
  separate_wider_delim(osszevont_oszlop, delim = "-", names = c("resz_1", "resz_2"), cols_remove = FALSE)
