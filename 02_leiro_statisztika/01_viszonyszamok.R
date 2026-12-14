# Viszonyszámok (megoszlási évenként, koordinációs, intenzitási, TVSZ, lánc/bázis, CAGR)

library(tidyverse)
source("00_setup/00_stilus.R")

bazis_ev <- min(df$ev_valtozo, na.rm = TRUE) # állítható pl. 2019-re

# 1. Keresztmetszeti megoszlási viszonyszám (évenként!) + dinamikus indexek (csoportonként!)
df <- df %>%
  filter(!is.na(valtozonev)) %>%
  group_by(ev_valtozo) %>%
  mutate(megoszlasi_pct = valtozonev / sum(valtozonev) * 100) %>%
  ungroup() %>%
  group_by(csoport_valtozo) %>%
  arrange(ev_valtozo, .by_group = TRUE) %>%
  mutate(
    koordinacios_pct = valtozo1 / valtozo2 * 100,
    intenzitasi_1000 = valtozonev / alap_valtozo * 1000,
    telj_tvsz_pct    = if_else(terv_valtozo > 0, valtozonev / terv_valtozo * 100, NA_real_),
    lanc_index       = if_else(ev_valtozo - lag(ev_valtozo) == 1, valtozonev / lag(valtozonev) * 100, NA_real_),
    eves_pct         = lanc_index - 100,
    bazis_val        = valtozonev[ev_valtozo == bazis_ev][1],
    bazis_index      = if_else(bazis_val > 0, valtozonev / bazis_val * 100, NA_real_),
    atlaghoz_pct     = valtozonev / mean(valtozonev) * 100
  ) %>%
  ungroup()

# 2. CAGR (mértani átlagos éves növekedés) vs. számtani átlag
df %>%
  filter(valtozonev > 0) %>%
  group_by(csoport_valtozo) %>%
  arrange(ev_valtozo, .by_group = TRUE) %>%
  summarise(
    T_ev         = max(ev_valtozo) - min(ev_valtozo),
    cagr_pct     = formaz_hu(((last(valtozonev) / first(valtozonev))^(1 / T_ev) - 1) * 100, 2),
    szamtani_pct = formaz_hu(mean((valtozonev / lag(valtozonev) - 1) * 100, na.rm = TRUE), 2),
    .groups = "drop"
  )

# 3. Kombinált bázis- és láncindex ábra (egy választott csoportra / országra)
df %>%
  filter(csoport_valtozo == first(csoport_valtozo)) %>%
  ggplot(aes(x = factor(ev_valtozo))) +
  geom_col(aes(y = lanc_index), fill = szin_masodik, alpha = 0.75) +
  geom_line(aes(y = bazis_index, group = 1), color = szin_fo, linewidth = 1.2) +
  geom_point(aes(y = bazis_index), color = szin_fo, size = 2.5) +
  geom_hline(yintercept = 100, linetype = "dashed", color = szin_taupe) +
  labs(title = "Bázis- (vonal) és láncindexek (oszlop)", x = "Év", y = "Index (%)")
ggsave("output/01_dinamikus_indexek.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
