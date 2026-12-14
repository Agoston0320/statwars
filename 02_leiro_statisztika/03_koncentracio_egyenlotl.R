# Koncentráció és egyenlőtlenség (Gini, Lorenz, HHI/HHI*, CR4, S80/S20, Palma, Hoover, Atkinson, LQ/Krugman, Theil T/L)

library(tidyverse)
library(ineq)
library(DescTools)
source("00_setup/00_stilus.R")

# 1. Szétválasztott szűrés: >= 0 (Gini, Lorenz, HHI, CR4, S80/S20, Palma, Hoover) és > 0 (Theil, Atkinson)
df_nonneg <- df %>% filter(!is.na(valtozonev), valtozonev >= 0) %>% arrange(desc(valtozonev)) %>% mutate(resz = valtozonev / sum(valtozonev))
df_poz    <- df %>% filter(!is.na(valtozonev), valtozonev > 0, !is.na(csoport_valtozo))
df_suly   <- df %>% filter(!is.na(valtozonev), valtozonev >= 0, !is.na(suly_valtozo), suly_valtozo > 0) %>%
  arrange(valtozonev) %>% mutate(p_suly = cumsum(suly_valtozo) / sum(suly_valtozo), y_suly = valtozonev * suly_valtozo)

# Segédfüggvények: arányos határátfedésű súlyozott sávrészesedés + Atkinson A(eps)
sav_resz_suly <- function(y, w, lo, hi) {
  ord <- order(y); y <- y[ord]; w <- w[ord]
  p_hi <- cumsum(w) / sum(w); p_lo <- lag(p_hi, default = 0)
  sum(y * pmax(0, pmin(p_hi, hi) - pmax(p_lo, lo))) / sum(y * (w / sum(w)))
}
atkinson_suly <- function(y, w = rep(1, length(y)), eps = 1) {
  ok <- !is.na(y) & !is.na(w) & y > 0 & w > 0
  y <- y[ok]; wn <- w[ok] / sum(w[ok]); mu <- sum(wn * y)
  if (eps == 1) 1 - exp(sum(wn * log(y))) / mu else 1 - (sum(wn * y^(1 - eps)))^(1 / (1 - eps)) / mu
}

ollok <- df_nonneg %>% mutate(kvint = ntile(valtozonev, 5), dec = ntile(valtozonev, 10))
n_sz  <- nrow(df_nonneg); hhi01 <- sum(df_nonneg$resz^2)

# 2. Theil-T (GE(1)) és Theil-L / MLD (GE(0)) dekompozíció (súlyozatlanul és súlyozottan)
df_s_poz <- df_suly %>% filter(valtozonev > 0, !is.na(csoport_valtozo))
W_o <- sum(df_s_poz$suly_valtozo); Y_o <- sum(df_s_poz$y_suly); mu_o <- Y_o / W_o
theil_suly <- df_s_poz %>% group_by(csoport_valtozo) %>%
  summarise(n = n(), W_g = sum(suly_valtozo), Y_g = sum(y_suly), p_g = W_g / W_o, s_g = Y_g / Y_o, atlag_g = Y_g / W_g,
            T_g = sum((y_suly / Y_g) * log(valtozonev / atlag_g)),
            L_g = sum((suly_valtozo / W_g) * log(atlag_g / valtozonev)), .groups = "drop")
T_W <- sum(theil_suly$s_g * theil_suly$T_g); T_B <- sum(theil_suly$s_g * log(theil_suly$atlag_g / mu_o))
L_W <- sum(theil_suly$p_g * theil_suly$L_g); L_B <- sum(theil_suly$p_g * log(mu_o / theil_suly$atlag_g))

# Súlyozatlan Theil-T és Theil-L
atlag_u <- mean(df_poz$valtozonev); osszeg_u <- sum(df_poz$valtozonev)
theil_u <- df_poz %>% group_by(csoport_valtozo) %>%
  summarise(p_g = n() / nrow(df_poz), s_g = sum(valtozonev) / osszeg_u, atlag_g = mean(valtozonev),
            T_g = mean((valtozonev / atlag_g) * log(valtozonev / atlag_g)), L_g = mean(log(atlag_g / valtozonev)), .groups = "drop")
t_w <- sum(theil_u$s_g * theil_u$T_g); t_b <- sum(theil_u$s_g * log(theil_u$atlag_g / atlag_u))
l_w <- sum(theil_u$p_g * theil_u$L_g); l_b <- sum(theil_u$p_g * log(atlag_u / theil_u$atlag_g))

c(
  Gini        = formaz_hu(ineq::Gini(df_nonneg$valtozonev), 3),
  Gini_suly   = formaz_hu(DescTools::Gini(df_suly$valtozonev, weights = df_suly$suly_valtozo), 3),
  HHI_01      = formaz_hu(hhi01, 4),
  HHI_norm    = if_else(n_sz > 1, formaz_hu((hhi01 - 1 / n_sz) / (1 - 1 / n_sz), 4), NA_character_),
  N_eq        = formaz_hu(1 / hhi01, 2),
  CR4_pct     = formaz_hu(sum(head(df_nonneg$resz, 4)) * 100, 1),
  S80_S20     = formaz_hu(sum(ollok$valtozonev[ollok$kvint == 5]) / sum(ollok$valtozonev[ollok$kvint == 1]), 2),
  S80_S20_suly = formaz_hu(sav_resz_suly(df_suly$valtozonev, df_suly$suly_valtozo, 0.8, 1) / sav_resz_suly(df_suly$valtozonev, df_suly$suly_valtozo, 0, 0.2), 2),
  Palma       = formaz_hu(sum(ollok$valtozonev[ollok$dec == 10]) / sum(ollok$valtozonev[ollok$dec <= 4]), 2),
  Palma_suly  = formaz_hu(sav_resz_suly(df_suly$valtozonev, df_suly$suly_valtozo, 0.9, 1) / sav_resz_suly(df_suly$valtozonev, df_suly$suly_valtozo, 0, 0.4), 2),
  Hoover_pct  = formaz_hu(0.5 * sum(abs(df_nonneg$resz - 1 / n_sz)) * 100, 1),
  Atk_05 = formaz_hu(atkinson_suly(df_poz$valtozonev, eps = 0.5), 4), Atk_10 = formaz_hu(atkinson_suly(df_poz$valtozonev, eps = 1), 4), Atk_20 = formaz_hu(atkinson_suly(df_poz$valtozonev, eps = 2), 4),
  TheilT_osszeg = formaz_hu(t_w + t_b, 4), TheilT_belul_pct = if_else(t_w + t_b > 0, formaz_hu(t_w / (t_w + t_b) * 100, 1), NA_character_),
  TheilL_osszeg = formaz_hu(l_w + l_b, 4), TheilL_belul_pct = if_else(l_w + l_b > 0, formaz_hu(l_w / (l_w + l_b) * 100, 1), NA_character_)
)

# 3. Területi koncentráció: Lokalizációs hányados (LQ) és Krugman-szakosodási index
# Többtérséges adaton (terseg_valtozo x agazat_valtozo):
df_lq <- df %>% group_by(terseg_valtozo) %>% mutate(s_reg = valtozonev / sum(valtozonev, na.rm = TRUE)) %>% ungroup() %>%
  group_by(agazat_valtozo) %>% mutate(s_nat = sum(valtozonev, na.rm = TRUE) / sum(df$valtozonev, na.rm = TRUE)) %>% ungroup() %>%
  mutate(lq = s_reg / s_nat)
df_lq %>% group_by(terseg_valtozo) %>% summarise(Krugman = sum(abs(s_reg - s_nat)), Krugman_norm = 0.5 * Krugman, .groups = "drop")

# 4. Ábrák: Lorenz-összevetés + Theil-T / Theil-L dekompozíció
lorenz_df <- function(y, w, nev) tibble(y = y, w = w) %>% filter(!is.na(y), !is.na(w), w > 0, y >= 0) %>% arrange(y) %>% mutate(p = cumsum(w) / sum(w), L = cumsum(y * w) / sum(y * w), tipus = nev) %>% bind_rows(tibble(p = 0, L = 0, tipus = nev), .)
# Személyi súly háztartás-adaton: w_szem = hh_suly * hh_letszam
ggplot(lorenz_df(df_suly$valtozonev, df_suly$suly_valtozo, "Súlyozott"), aes(x = p, y = L)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = szin_taupe) + geom_line(color = szin_fo, linewidth = 1.2) +
  scale_x_continuous(labels = label_percent(decimal.mark = ",")) + scale_y_continuous(labels = label_percent(decimal.mark = ",")) + coord_equal() +
  labs(title = "Lorenz-görbe", x = "Egységek (%)", y = "Érték (%)")
ggsave("output/03_lorenz_gorbe.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

tibble(Mutato = rep(c("Theil-T (GE(1))", "Theil-L (GE(0))"), each = 2), Komponens = rep(c("Belüli", "Közötti"), 2), Ertek = c(T_W, T_B, L_W, L_B)) %>%
  ggplot(aes(x = Mutato, y = Ertek, fill = Komponens)) + geom_col(width = 0.5) +
  scale_fill_manual(values = c("Belüli" = szin_fo, "Közötti" = szin_masodik)) +
  labs(title = "Theil-T és Theil-L additív dekompozíció", x = NULL, y = "Index", fill = NULL)
ggsave("output/03_theil_dekompozicio.png", width = 8, height = 5, dpi = 300, bg = szin_hatter)
