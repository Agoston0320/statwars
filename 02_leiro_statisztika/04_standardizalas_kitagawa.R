# Standardizálás (direkt, indirekt SMR, Kitagawa különbség- és hányadosfelbontás)

library(tidyverse)
source("00_setup/00_stilus.R")

# Automatikus előkészítés nyers táblából (Terulet_A és Terulet_B összehasonlításához)
df_std <- df %>%
  filter(terulet_valtozo %in% c("Terulet_A", "Terulet_B"), !is.na(rata_valtozo), !is.na(letszam_valtozo)) %>%
  group_by(csoport_valtozo, terulet_valtozo) %>%
  summarise(rata = weighted.mean(rata_valtozo, w = letszam_valtozo), letszam = sum(letszam_valtozo), .groups = "drop") %>%
  pivot_wider(names_from = terulet_valtozo, values_from = c(rata, letszam)) %>%
  drop_na() %>%
  mutate(
    std_letszam = letszam_Terulet_A + letszam_Terulet_B,
    std_rata    = (rata_Terulet_A * letszam_Terulet_A + rata_Terulet_B * letszam_Terulet_B) / std_letszam,
    wA          = letszam_Terulet_A / sum(letszam_Terulet_A),
    wB          = letszam_Terulet_B / sum(letszam_Terulet_B)
  )

nyers_A <- sum(df_std$rata_Terulet_A * df_std$wA)
nyers_B <- sum(df_std$rata_Terulet_B * df_std$wB)

c(
  Nyers_A          = formaz_hu(nyers_A, 3),
  Nyers_B          = formaz_hu(nyers_B, 3),
  Direkt_std_A     = formaz_hu(sum(df_std$rata_Terulet_A * df_std$std_letszam) / sum(df_std$std_letszam), 3),
  Direkt_std_B     = formaz_hu(sum(df_std$rata_Terulet_B * df_std$std_letszam) / sum(df_std$std_letszam), 3),
  SMR_A_pct        = formaz_hu((sum(df_std$rata_Terulet_A * df_std$letszam_Terulet_A) / sum(df_std$letszam_Terulet_A * df_std$std_rata)) * 100, 1),
  Kulonbseg_Rata   = formaz_hu(sum(((df_std$wA + df_std$wB) / 2) * (df_std$rata_Terulet_A - df_std$rata_Terulet_B)), 3),
  Kulonbseg_Osszet = formaz_hu(sum(((df_std$rata_Terulet_A + df_std$rata_Terulet_B) / 2) * (df_std$wA - df_std$wB)), 3),
  Hanyados_Rata    = formaz_hu(sqrt((nyers_A / sum(df_std$rata_Terulet_B * df_std$wA)) * (sum(df_std$rata_Terulet_A * df_std$wB) / nyers_B)), 3),
  Hanyados_Osszet  = formaz_hu(sqrt((nyers_A / sum(df_std$rata_Terulet_A * df_std$wB)) * (sum(df_std$rata_Terulet_B * df_std$wA) / nyers_B)), 3)
)
