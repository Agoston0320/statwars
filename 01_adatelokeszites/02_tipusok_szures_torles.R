# Változótípusok átírása, sorok/oszlopok törlése, szűrés és értékek átírása

library(tidyverse)

# Típuskonverzió és értékek átírása (pl. 99 -> NA, kategória képzés)
df <- df %>%
  mutate(
    valtozonev      = parse_number(as.character(valtozonev), locale = locale(decimal_mark = ",", grouping_mark = " ")),
    csoport_valtozo = as.factor(csoport_valtozo),
    datum_valtozo   = ymd(datum_valtozo),
    valtozonev      = na_if(valtozonev, 99),
    valtozonev      = replace_na(valtozonev, 0),
    kategoria       = case_when(
      valtozonev < 18  ~ "18 alatt",
      valtozonev <= 64 ~ "18-64",
      valtozonev >= 65 ~ "65 felett",
      .default = NA
    )
  ) %>%
  select(-felesleges_oszlop) %>%
  filter(!is.na(valtozonev), csoport_valtozo != "Osszesen", valtozonev > 0)
