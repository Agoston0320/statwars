# Időbeli (Laspeyres, Paasche, Fisher, Bortkiewicz) és területi (EKS + PPP reálbér) indexszámítás

library(tidyverse)
source("00_setup/00_stilus.R")

ev_min <- min(df$ev_valtozo, na.rm = TRUE)
ev_max <- max(df$ev_valtozo, na.rm = TRUE)

# 1. Időbeli indexek (ha több terület van df-ben, előbb szűrj egy területre!)
df_ter1 <- df %>% filter(!is.na(ar_valtozo), !is.na(mennyiseg_valtozo))
# pl. ha van terulet_valtozo: df_ter1 <- df_ter1 %>% filter(terulet_valtozo == first(terulet_valtozo))

df_idx <- df_ter1 %>%
  filter(ev_valtozo %in% c(ev_min, ev_max)) %>%
  mutate(t = if_else(ev_valtozo == ev_min, "0", "1")) %>%
  select(csoport_valtozo, t, p = ar_valtozo, q = mennyiseg_valtozo) %>%
  pivot_wider(names_from = t, values_from = c(p, q), names_sep = "") %>%
  drop_na()

ip_l <- sum(df_idx$p1 * df_idx$q0) / sum(df_idx$p0 * df_idx$q0)
ip_p <- sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p0 * df_idx$q1)
iq_l <- sum(df_idx$p0 * df_idx$q1) / sum(df_idx$p0 * df_idx$q0)
iq_p <- sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p1 * df_idx$q0)

# Bortkiewicz-azonosság és s0-súlyozott ár-volumen korreláció (helyettesítési torzítás!)
s0   <- (df_idx$p0 * df_idx$q0) / sum(df_idx$p0 * df_idx$q0)
ip_i <- df_idx$p1 / df_idx$p0; iq_i <- df_idx$q1 / df_idx$q0
cov_pq <- sum(s0 * (ip_i - ip_l) * (iq_i - iq_l))
r_pq   <- cov.wt(cbind(ip_i, iq_i), wt = s0, cor = TRUE, method = "ML")$cor[1, 2]

c(
  Ertek_idx        = formaz_hu(sum(df_idx$p1 * df_idx$q1) / sum(df_idx$p0 * df_idx$q0) * 100),
  Laspeyres_ar     = formaz_hu(ip_l * 100), Paasche_ar = formaz_hu(ip_p * 100), Fisher_ar = formaz_hu(sqrt(ip_l * ip_p) * 100),
  Laspeyres_vol    = formaz_hu(iq_l * 100), Paasche_vol = formaz_hu(iq_p * 100), Fisher_vol = formaz_hu(sqrt(iq_l * iq_p) * 100),
  Valtozo_osszet   = formaz_hu((sum(df_idx$p1 * df_idx$q1) / sum(df_idx$q1)) / (sum(df_idx$p0 * df_idx$q0) / sum(df_idx$q0)) * 100),
  Allando_osszet   = formaz_hu(ip_p * 100),
  Strukturalis_idx = formaz_hu((sum(df_idx$p0 * df_idx$q1) / sum(df_idx$q1)) / (sum(df_idx$p0 * df_idx$q0) / sum(df_idx$q0)) * 100),
  Bortkiewicz_diff = formaz_hu((ip_p / ip_l - 1) - cov_pq / (ip_l * iq_l), 6),
  r_pq_sulyozott   = formaz_hu(r_pq, 4)
)

# Többidőszakos láncindex és láncolt indexsor (cumprod)
lancolt_sor <- df_ter1 %>% arrange(csoport_valtozo, ev_valtozo) %>% group_by(csoport_valtozo) %>%
  mutate(p_prev = lag(ar_valtozo), q_prev = lag(mennyiseg_valtozo)) %>% ungroup() %>% drop_na(p_prev, q_prev) %>%
  group_by(ev_valtozo) %>%
  summarise(Lp_lanc = sum(ar_valtozo * q_prev) / sum(p_prev * q_prev),
            Pp_lanc = sum(ar_valtozo * mennyiseg_valtozo) / sum(p_prev * mennyiseg_valtozo),
            Fp_lanc = sqrt(Lp_lanc * Pp_lanc), .groups = "drop") %>%
  arrange(ev_valtozo) %>% mutate(L_lancolt = cumprod(Lp_lanc) * 100, P_lancolt = cumprod(Pp_lanc) * 100, F_lancolt = cumprod(Fp_lanc) * 100)

# 2. Területi EKS-index és tranzitivitás-ellenőrzés (utolsó évre)
df_ter <- df %>% filter(ev_valtozo == ev_max, !is.na(ar_valtozo), !is.na(mennyiseg_valtozo))
P_mat  <- df_ter %>% select(csoport_valtozo, terulet_valtozo, ar_valtozo) %>% pivot_wider(names_from = terulet_valtozo, values_from = ar_valtozo) %>% arrange(csoport_valtozo) %>% select(-csoport_valtozo) %>% drop_na() %>% as.matrix()
Q_mat  <- df_ter %>% select(csoport_valtozo, terulet_valtozo, mennyiseg_valtozo) %>% pivot_wider(names_from = terulet_valtozo, values_from = mennyiseg_valtozo) %>% arrange(csoport_valtozo) %>% select(-csoport_valtozo) %>% drop_na() %>% as.matrix()
Q_mat  <- Q_mat[, colnames(P_mat), drop = FALSE]

m <- ncol(P_mat); F_mat <- matrix(1, m, m, dimnames = list(colnames(P_mat), colnames(P_mat)))
for (j in 1:m) for (k in 1:m) F_mat[j, k] <- sqrt((sum(P_mat[, j] * Q_mat[, k]) / sum(P_mat[, k] * Q_mat[, k])) * (sum(P_mat[, j] * Q_mat[, j]) / sum(P_mat[, k] * Q_mat[, j])))
EKS_mat <- matrix(1, m, m, dimnames = dimnames(F_mat))
for (j in 1:m) for (k in 1:m) EKS_mat[j, k] <- prod(F_mat[j, ] * F_mat[, k])^(1 / m)

c(max_F_EKS_elt = max(abs(F_mat - EKS_mat)), eks_korproba_hiba = max(abs((EKS_mat %*% EKS_mat) / m - EKS_mat)))
eks_b1 <- EKS_mat[, 1] * 100
tibble(terulet_valtozo = colnames(P_mat), EKS_b1 = eks_b1, EKS_Atl100 = eks_b1 / prod(eks_b1)^(1 / m) * 100)
# PPP reálbér korrekció: mutate(Real_ber = nominal_ertek / (EKS_Atl100 / 100))
