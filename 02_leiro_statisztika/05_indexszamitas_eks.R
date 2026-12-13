# Időbeli és területi indexszámítás (Laspeyres, Paasche, Fisher, átlagindexek, EKS)

library(tidyverse)
source("00_setup/00_stilus.R")

ev_min <- min(df$ev_valtozo, na.rm = TRUE)
ev_max <- max(df$ev_valtozo, na.rm = TRUE)

df_idx <- df %>%
  filter(ev_valtozo %in% c(ev_min, ev_max), !is.na(ar_valtozo), !is.na(mennyiseg_valtozo)) %>%
  mutate(t = if_else(ev_valtozo == ev_min, "0", "1")) %>%
  select(csoport_valtozo, t, p = ar_valtozo, q = mennyiseg_valtozo) %>%
  pivot_wider(names_from = t, values_from = c(p, q), names_sep = "") %>%
  drop_na()

ip_l <- sum(df_idx$p1 * df_idx$q0) / sum(df_idx$p0 * df_idx$q0)
ip_p <- sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p0 * df_idx$q1)
iq_l <- sum(df_idx$p0 * df_idx$q1) / sum(df_idx$p0 * df_idx$q0)
iq_p <- sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p1 * df_idx$q0)

# Területi EKS-index az utolsó évre
df_ter <- df %>% filter(ev_valtozo == ev_max, !is.na(ar_valtozo), !is.na(mennyiseg_valtozo))
P_mat  <- df_ter %>% select(csoport_valtozo, terulet_valtozo, ar_valtozo) %>% pivot_wider(names_from = terulet_valtozo, values_from = ar_valtozo) %>% select(-csoport_valtozo) %>% drop_na() %>% as.matrix()
Q_mat  <- df_ter %>% select(csoport_valtozo, terulet_valtozo, mennyiseg_valtozo) %>% pivot_wider(names_from = terulet_valtozo, values_from = mennyiseg_valtozo) %>% select(-csoport_valtozo) %>% drop_na() %>% as.matrix()

m <- ncol(P_mat); F_mat <- matrix(1, m, m)
for (j in 1:m) for (k in 1:m) F_mat[j, k] <- sqrt((sum(P_mat[, j] * Q_mat[, k]) / sum(P_mat[, k] * Q_mat[, k])) * (sum(P_mat[, j] * Q_mat[, j]) / sum(P_mat[, k] * Q_mat[, j])))
eks <- setNames(map_dbl(1:m, ~ prod(F_mat[.x, ] / F_mat[1, ])^(1 / m) * 100), colnames(P_mat))

c(
  Ertek_idx        = formaz_hu(sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p0 * df_idx$q0) * 100),
  Laspeyres_ar     = formaz_hu(ip_l * 100),
  Paasche_ar       = formaz_hu(ip_p * 100),
  Fisher_ar        = formaz_hu(sqrt(ip_l * ip_p) * 100),
  Fisher_vol       = formaz_hu(sqrt(iq_l * iq_p) * 100),
  Valtozo_osszet   = formaz_hu((sum(df_idx$p1 * df_idx$q1) / sum(df_idx$q1)) / (sum(df_idx$p0 * df_idx$q0) / sum(df_idx$q0)) * 100),
  Allando_osszet   = formaz_hu(sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p0 * df_idx$q1) * 100),
  Strukturalis_idx = formaz_hu((sum(df_idx$p0 * df_idx$q1) / sum(df_idx$q1)) / (sum(df_idx$p0 * df_idx$q0) / sum(df_idx$q0)) * 100)
)
formaz_hu(eks)
