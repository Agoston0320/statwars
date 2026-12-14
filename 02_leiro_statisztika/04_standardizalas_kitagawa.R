# Standardizálás (direkt ASR + Poisson CI, indirekt SMR + Byar/Exact CI, Kitagawa B-A & interakció I)

library(tidyverse)
source("00_setup/00_stilus.R")

# 1. Két terület (A = bázis, B = cél) Kitagawa kétfaktoros dekompozíciója & interakciós diagnosztika
df_std <- df %>%
  filter(terulet_valtozo %in% c("Terulet_A", "Terulet_B"), !is.na(rata_valtozo), !is.na(letszam_valtozo), letszam_valtozo > 0) %>%
  group_by(csoport_valtozo, terulet_valtozo) %>%
  summarise(rata = weighted.mean(rata_valtozo, w = letszam_valtozo), letszam = sum(letszam_valtozo), .groups = "drop") %>%
  pivot_wider(names_from = terulet_valtozo, values_from = c(rata, letszam)) %>%
  filter(letszam_Terulet_A > 0, letszam_Terulet_B > 0) %>% drop_na() %>%
  mutate(
    wA = letszam_Terulet_A / sum(letszam_Terulet_A), wB = letszam_Terulet_B / sum(letszam_Terulet_B),
    std_w = (letszam_Terulet_A + letszam_Terulet_B) / sum(letszam_Terulet_A + letszam_Terulet_B),
    std_r = (rata_Terulet_A * letszam_Terulet_A + rata_Terulet_B * letszam_Terulet_B) / (letszam_Terulet_A + letszam_Terulet_B),
    rata_hatas    = (rata_Terulet_B - rata_Terulet_A) * (wA + wB) / 2,
    osszet_hatas  = (wB - wA) * (rata_Terulet_A + rata_Terulet_B) / 2,
    interakcio_i  = (rata_Terulet_B - rata_Terulet_A) * (wB - wA)
  )

nyers_A <- sum(df_std$rata_Terulet_A * df_std$wA); nyers_B <- sum(df_std$rata_Terulet_B * df_std$wB)
delta_R <- nyers_B - nyers_A; RE <- sum(df_std$rata_hatas); CE <- sum(df_std$osszet_hatas); I_tag <- sum(df_std$interakcio_i)
c(
  Nyers_A = formaz_hu(nyers_A, 3), Nyers_B = formaz_hu(nyers_B, 3), Delta_BA = formaz_hu(delta_R, 3),
  Direkt_A = formaz_hu(sum(df_std$rata_Terulet_A * df_std$std_w), 3), Direkt_B = formaz_hu(sum(df_std$rata_Terulet_B * df_std$std_w), 3),
  SMR_A_pct = formaz_hu(sum(df_std$rata_Terulet_A * df_std$letszam_Terulet_A) / sum(df_std$letszam_Terulet_A * df_std$std_r) * 100, 1),
  SMR_B_pct = formaz_hu(sum(df_std$rata_Terulet_B * df_std$letszam_Terulet_B) / sum(df_std$letszam_Terulet_B * df_std$std_r) * 100, 1),
  Rata_hatas_pct = formaz_hu(RE / delta_R * 100, 1), Osszet_hatas_pct = formaz_hu(CE / delta_R * 100, 1),
  Interakcio_I = formaz_hu(I_tag, 3), Nagy_interakcio = abs(I_tag) > 0.1 * abs(delta_R)
)

# 2. Több térség direkt ASR & indirekt SMR (külső/fix standard súly w_k = std_suly, referencia ráta R_k = ref_rata)
skala <- 100000; z95 <- qnorm(0.975)
df_asr_smr <- df %>%
  filter(!is.na(esetek_valtozo), !is.na(letszam_valtozo), letszam_valtozo > 0) %>%
  group_by(terulet_valtozo) %>%
  summarise(
    O = sum(esetek_valtozo), P = sum(letszam_valtozo), E = sum(letszam_valtozo * ref_rata),
    nyers_rata = (O / P) * skala,
    ASR    = sum(std_suly * (esetek_valtozo / letszam_valtozo)) * skala,
    SE_ASR = sqrt(sum((std_suly^2) * esetek_valtozo / (letszam_valtozo^2))) * skala,
    kis_cella_O5 = sum(esetek_valtozo < 5), .groups = "drop"
  ) %>%
  mutate(
    ASR_also = ASR - z95 * SE_ASR, ASR_felso = ASR + z95 * SE_ASR,
    SMR = (O / E) * 100,
    Byar_also  = if_else(O == 0, 0, O * (1 - 1 / (9 * O) - z95 / (3 * sqrt(O)))^3 / E * 100), # O < 20 esetén Byar/Exact kötelező!
    Byar_felso = (O + 1) * (1 - 1 / (9 * (O + 1)) + z95 / (3 * sqrt(O + 1)))^3 / E * 100,
    Exact_p    = map2_dbl(O, E, ~ poisson.test(.x, T = .y)$p.value)
  )

ggplot(df_asr_smr, aes(x = SMR, y = reorder(terulet_valtozo, SMR))) +
  geom_vline(xintercept = 100, linetype = "dashed", color = szin_taupe) +
  geom_errorbar(aes(xmin = Byar_also, xmax = Byar_felso), orientation = "y", width = 0.25, color = szin_fo) +
  geom_point(size = 2.8, color = szin_fo) +
  labs(title = "SMR és 95%-os Byar konfidencia-intervallum", x = "SMR (100% = standard)", y = NULL)
ggsave("output/04_smr_byar_ci.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# 3. Kitagawa vízesés-diagram (A -> B felbontás)
wf_k <- tibble(
  x = factor(c("Bázis (A)", "Rátahatás", "Összetétel-hatás", "Cél (B)"), levels = c("Bázis (A)", "Rátahatás", "Összetétel-hatás", "Cél (B)")),
  ymin = c(0, nyers_A, nyers_A + RE, 0), ymax = c(nyers_A, nyers_A + RE, delta_R + nyers_A, nyers_B),
  tipus = c("Szint", if_else(RE >= 0, "Pozitív", "Negatív"), if_else(CE >= 0, "Pozitív", "Negatív"), "Szint")
)
ggplot(wf_k, aes(x = x)) +
  geom_rect(aes(xmin = as.numeric(x) - 0.35, xmax = as.numeric(x) + 0.35, ymin = pmin(ymin, ymax), ymax = pmax(ymin, ymax), fill = tipus)) +
  scale_fill_manual(values = c("Szint" = szin_fo, "Pozitív" = szin_masodik, "Negatív" = szin_taupe)) +
  labs(title = "Kitagawa dekompozíció (Bázis A -> Cél B)", x = NULL, y = "Ráta", fill = NULL)
ggsave("output/04_kitagawa_vizeses.png", width = 9, height = 5, dpi = 300, bg = szin_hatter)
