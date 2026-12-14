# Deflálás (bázisolás, CPI/PPS, Fisher-reálnövekedés) és súlyozott becslések (Kish n_eff, DEFF_w)

library(tidyverse)
library(Hmisc)
source("00_setup/00_stilus.R")

cel_bazisev <- 2020

# 1. Átbázisolás választott évre (csoporton belül!), reálérték, nominális-reál olló & egzakt Fisher növekedés
# Ha láncindexből indulsz (előző év = 100): df <- df %>% group_by(csoport_valtozo) %>% arrange(ev_valtozo) %>% mutate(index_valtozo = cumprod(lanc_idx / 100) * 100) %>% ungroup()
df <- df %>%
  group_by(csoport_valtozo) %>%
  arrange(ev_valtozo, .by_group = TRUE) %>%
  mutate(
    bazis_idx        = index_valtozo[ev_valtozo == cel_bazisev][1],
    index_atbazisolt = 100 * index_valtozo / bazis_idx,
    real_valtozo     = nominal_valtozo * (100 / index_atbazisolt),
    nom_idx          = 100 * nominal_valtozo / nominal_valtozo[ev_valtozo == cel_bazisev][1],
    real_idx         = 100 * real_valtozo / real_valtozo[ev_valtozo == cel_bazisev][1],
    nom_real_ollo    = nom_idx - real_idx,
    g_nom            = nominal_valtozo / lag(nominal_valtozo) - 1,
    infl_rata        = index_atbazisolt / lag(index_atbazisolt) - 1,
    g_real_egzakt    = (1 + g_nom) / (1 + infl_rata) - 1,
    g_real_kozelito  = g_nom - infl_rata,
    g_real_log       = log1p(g_nom) - log1p(infl_rata),
    magas_infl_jelzo = abs(infl_rata) > 0.05
  ) %>%
  ungroup()

# PPS kiigazítás és EU27-relatív indexek (pli_index: EU27 = 100)
df_pps <- df %>%
  mutate(
    valtozo_pps  = nominal_valtozo * (100 / pli_index),
    eu27_nom_idx = 100 * nominal_valtozo / eu27_nom_atlag,
    eu27_pps_idx = 100 * valtozo_pps / eu27_pps_atlag
  ) %>%
  arrange(desc(eu27_pps_idx))

# Nominális vs. reálindex szétnyílási ábra (1 csoportra)
df %>%
  filter(csoport_valtozo == first(csoport_valtozo)) %>%
  pivot_longer(c(nom_idx, real_idx), names_to = "sor", values_to = "idx") %>%
  ggplot(aes(x = ev_valtozo, y = idx, color = sor, linetype = sor)) +
  geom_line(linewidth = 1.1) + geom_hline(yintercept = 100, linetype = "dotted", color = szin_taupe) +
  scale_color_manual(values = c("nom_idx" = szin_fo, "real_idx" = szin_szoveg)) +
  labs(title = "Nominális és reálindex szétnyílása", x = "Év", y = paste0("Index (", cel_bazisev, " = 100)"), color = NULL, linetype = NULL)
ggsave("output/07_nominal_real_ollo.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# 2. Utórétegzési súly, Kish n_eff, DEFF_w, súlycsonkolás és súlyozott szórás/kvantilisek
# Utórétegzés: df_utoret <- df %>% left_join(pop_arany_tabla, by = "csoport_valtozo") # egyeni_suly = pop_suly_pct / minta_pct; suly_norm = egyeni_suly * n() / sum(egyeni_suly)
df_w <- df %>% filter(!is.na(valtozonev), !is.na(suly_valtozo), suly_valtozo > 0)
x <- df_w$valtozonev; w <- df_w$suly_valtozo
v1 <- sum(w); v2 <- sum(w^2); n_nyers <- length(w); n_eff <- (v1^2) / v2
c(n_nyers = n_nyers, kish_n_eff = round(n_eff, 1), deff_w = round(n_nyers / n_eff, 3), cv_w = round(sd(w) / mean(w), 3), max_min = round(max(w) / min(w), 2))

# Súlycsonkolás (1-99%) + normálás: w_hat <- quantile(w, c(0.01, 0.99)); w_trim <- pmin(pmax(w, w_hat[1]), w_hat[2]) * n_nyers / sum(pmin(pmax(w, w_hat[1]), w_hat[2]))
x_w <- weighted.mean(x, w = w)
sd_w_pop  <- sqrt(sum(w * (x - x_w)^2) / v1)             # populációs súlyozott szórás
sd_w_korr <- sqrt(sum(w * (x - x_w)^2) / (v1 - v2 / v1)) # analitikai korrigált szórás
kvant_w   <- wtd.quantile(x, weights = w, probs = c(0.10, 0.25, 0.50, 0.75, 0.90), normwt = TRUE)

tibble(
  Mutato = c("Átlag", "SD (korrigált)", "SD (populációs)", "P10", "Q1", "Medián", "Q3", "P90"),
  Sulyozatlan = c(mean(x), sd(x), sqrt(mean((x - mean(x))^2)), quantile(x, c(0.10, 0.25, 0.50, 0.75, 0.90))),
  Sulyozott   = c(x_w, sd_w_korr, sd_w_pop, kvant_w)
) %>% mutate(Elteres_pct = formaz_hu((Sulyozott / Sulyozatlan - 1) * 100, 1))

# Súlyozott arány (NA szűréssel!) és súlyozatlan vs. súlyozott sűrűségábra
df %>% filter(!is.na(kategoria_valtozo), !is.na(suly_valtozo), suly_valtozo > 0) %>%
  count(kategoria_valtozo, wt = suly_valtozo) %>% mutate(arany_pct = formaz_hu(n / sum(n) * 100, 1))

df_w %>% mutate(w_plot = suly_valtozo / sum(suly_valtozo)) %>%
  ggplot(aes(x = valtozonev)) +
  geom_density(aes(color = "Súlyozatlan"), linewidth = 0.9, linetype = "dashed") +
  geom_density(aes(weight = w_plot, color = "Súlyozott", fill = "Súlyozott"), alpha = 0.25, linewidth = 1) +
  scale_color_manual(values = c("Súlyozatlan" = szin_taupe, "Súlyozott" = szin_fo)) +
  scale_fill_manual(values  = c("Súlyozatlan" = szin_taupe, "Súlyozott" = szin_fo)) +
  labs(title = "Súlyozatlan vs. súlyozott eloszlás", x = "Érték", y = "Sűrűség", color = NULL, fill = NULL)
ggsave("output/07_sulyozott_suruseg.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
