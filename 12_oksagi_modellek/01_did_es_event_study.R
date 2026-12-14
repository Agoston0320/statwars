# Difference-in-Differences (2x2 DiD, TWFE), Event Study (előtrend Wald-próba, ref=-2) & Sun-Abraham (sunab)

library(tidyverse)
library(fixest)
library(broom)
source("00_setup/00_stilus.R")

esemeny_ev <- 2019

# Kontrollok rel_ido = -1 rögzítve (elkerüli a NA-kiesést!)
df_did <- df %>%
  drop_na(egyen_id, ido_id, cel_valtozo, kezelt_csoport) %>%
  mutate(
    utana         = if_else(ido_id >= esemeny_ev, 1, 0),
    kezeles_aktiv = kezelt_csoport * utana,
    rel_ido       = if_else(kezelt_csoport == 1, ido_id - esemeny_ev, -1)
  )

# 1. Klasszikus 2x2 DiD táblázat & TWFE összevetés
df_did %>% group_by(kezelt_csoport, utana) %>% summarise(atlag = mean(cel_valtozo), .groups = "drop")
m_2x2  <- feols(cel_valtozo ~ kezelt_csoport * utana, data = df_did, vcov = ~ egyen_id)
m_twfe <- feols(cel_valtozo ~ kezeles_aktiv | egyen_id + ido_id, data = df_did, vcov = ~ egyen_id)
etable(m_2x2, m_twfe)

# 2. Dinamikus Event Study + közös előtrend Wald F-teszt + anticipációs ref = -2
m_es <- feols(cel_valtozo ~ i(rel_ido, kezelt_csoport, ref = -1) | egyen_id + ido_id, data = df_did, vcov = ~ egyen_id)
summary(m_es)
wald(m_es, keep = "rel_ido::-([2-9]|[1-9][0-9]+)")        # H0: közös előtrend = 0 (elvárás p > 0.05!)
m_es_ant <- feols(cel_valtozo ~ i(rel_ido, kezelt_csoport, ref = -2) | egyen_id + ido_id, data = df_did, vcov = ~ egyen_id)

iplot(m_es, main = "Dinamikus Event Study (95% CI)", col = szin_fo, pt.pch = 19)

# Canva-kész Event Study ábra (ref = -1 referenciaponttal)
tidy(m_es, conf.int = TRUE) %>% filter(str_starts(term, "rel_ido::")) %>%
  mutate(t = parse_number(term)) %>% bind_rows(tibble(t = -1, estimate = 0, conf.low = 0, conf.high = 0)) %>%
  ggplot(aes(x = t, y = estimate)) + geom_hline(yintercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = szin_szoveg) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, color = szin_fo) +
  geom_point(size = 3, color = szin_fo) +
  labs(title = "Eseményvizsgálat (Event Study, 95% CI)", subtitle = "t < 0 előtrend-ellenőrzés (ref: t = -1)", x = "Relatív idő (év)", y = "Kezelési hatás")
ggsave("output/01_event_study.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# 3. Lépcsőzetes (staggered) bevezetés: Sun-Abraham becslő (soha nem kezelt kontroll: kohorsz_ev = 10000!)
df_stag <- df %>% drop_na(egyen_id, ido_id, cel_valtozo, kohorsz_ev) %>% mutate(kezeles_aktiv = if_else(ido_id >= kohorsz_ev, 1, 0))
m_stag_twfe <- feols(cel_valtozo ~ kezeles_aktiv | egyen_id + ido_id, data = df_stag, vcov = ~ egyen_id)
m_sunab     <- feols(cel_valtozo ~ sunab(kohorsz_ev, ido_id) | egyen_id + ido_id, data = df_stag, vcov = ~ egyen_id)
etable(m_stag_twfe, summary(m_sunab, agg = "ATT"))
iplot(m_sunab, main = "Sun–Abraham dinamikus ATT", col = szin_fo)
