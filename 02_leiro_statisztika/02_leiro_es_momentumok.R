# Leíró statisztikák, kvantilisek, momentumok, Bowley/Moors és normalitáspróbák

library(tidyverse)
library(moments)
library(Hmisc)
source("00_setup/00_stilus.R")

df_t <- df %>% filter(!is.na(valtozonev))
x_ok <- df_t$valtozonev
kde_modusz <- function(x) { d <- density(x); d$x[which.max(d$y)] }

# 1. Súlyozatlan leíró statisztikák, terjedelem, trimmelt átlag, KDE-módusz, momentumok (G1, G2, Bowley, Moors)
df_t %>%
  summarise(
    n                 = formaz_hu(n(), 0),
    atlag             = formaz_hu(mean(valtozonev)),
    trimmelt_10       = formaz_hu(mean(valtozonev, trim = 0.10)),
    median            = formaz_hu(median(valtozonev)),
    modusz_kde        = formaz_hu(kde_modusz(valtozonev)),
    q1                = formaz_hu(quantile(valtozonev, 0.25)),
    q3                = formaz_hu(quantile(valtozonev, 0.75)),
    iqr               = formaz_hu(IQR(valtozonev)),
    terjedelem        = formaz_hu(diff(range(valtozonev))),
    variancia         = formaz_hu(var(valtozonev)),
    szoras            = formaz_hu(sd(valtozonev)),
    mad               = formaz_hu(mad(valtozonev)),
    cv_pct            = if_else(mean(valtozonev) > 0, formaz_hu(sd(valtozonev) / mean(valtozonev) * 100, 1), NA_character_),
    atlag_median      = formaz_hu(mean(valtozonev) / median(valtozonev), 2),
    iqr_median        = formaz_hu(IQR(valtozonev) / median(valtozonev), 2),
    G1_fisher         = formaz_hu(sqrt(n() * (n() - 1)) / (n() - 2) * skewness(valtozonev), 3),
    G2_excess         = formaz_hu((n() - 1) / ((n() - 2) * (n() - 3)) * ((n() + 1) * (kurtosis(valtozonev) - 3) + 6), 3),
    bowley            = formaz_hu({ q <- quantile(valtozonev, c(0.25, 0.50, 0.75)); (q[3] + q[1] - 2 * q[2]) / (q[3] - q[1]) }, 3),
    moors             = formaz_hu({ e <- quantile(valtozonev, 1:7 / 8); ((e[7] - e[5]) + (e[3] - e[1])) / (e[6] - e[2]) }, 3)
  )

# Decilisek (D1-D9), P5-P95, D9/D1 arány
quantile(x_ok, probs = seq(0.1, 0.9, by = 0.1))
quantile(x_ok, probs = c(0.05, 0.25, 0.50, 0.75, 0.95))
c(D9_D1 = formaz_hu(unname(quantile(x_ok, 0.90) / quantile(x_ok, 0.10)), 2))

# 2. Súlyozott leíró statisztikák (suly_valtozo > 0 és normwt = TRUE kötelező!)
df_s <- df_t %>% filter(!is.na(suly_valtozo), suly_valtozo > 0)
s_atlag <- weighted.mean(df_s$valtozonev, w = df_s$suly_valtozo)
s_sd    <- sqrt(wtd.var(df_s$valtozonev, weights = df_s$suly_valtozo, normwt = TRUE))
s_kv    <- wtd.quantile(df_s$valtozonev, weights = df_s$suly_valtozo, probs = c(0.25, 0.75), normwt = TRUE)
c(
  suly_atlag  = formaz_hu(s_atlag),
  suly_median = formaz_hu(wtd.quantile(df_s$valtozonev, weights = df_s$suly_valtozo, probs = 0.50, normwt = TRUE)),
  suly_iqr    = formaz_hu(unname(diff(s_kv))),
  suly_szoras = formaz_hu(s_sd),
  suly_cv_pct = if_else(s_atlag > 0, formaz_hu(s_sd / s_atlag * 100, 1), NA_character_)
)
wtd.quantile(df_s$valtozonev, weights = df_s$suly_valtozo, probs = seq(0.1, 0.9, by = 0.1), normwt = TRUE)

# 3. Normalitásvizsgálat (Jarque-Bera, kis mintán Shapiro-Wilk, nagy mintán Q-Q diagram)
moments::jarque.test(x_ok)
if (length(x_ok) <= 30) shapiro.test(x_ok)

# Középmutatók + Q-Q ábra
vonalak <- tibble(mutato = c("Módusz (KDE)", "Medián", "Átlag"), ertek = c(kde_modusz(x_ok), median(x_ok), mean(x_ok)))
ggplot(tibble(x = x_ok), aes(x = x)) +
  geom_density(fill = szin_masodik, alpha = 0.25, color = szin_fo, linewidth = 1) +
  geom_vline(data = vonalak, aes(xintercept = ertek, linetype = mutato), color = szin_fo, linewidth = 0.9) +
  scale_linetype_manual(values = c("Módusz (KDE)" = "dotted", "Medián" = "solid", "Átlag" = "dashed")) +
  labs(title = "Eloszlás és középmutatók", x = "Érték", y = "Sűrűség", linetype = NULL)
ggsave("output/02_eloszlas_kozepmutatok.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

ggplot(tibble(x = x_ok), aes(sample = x)) +
  stat_qq(color = szin_fo, alpha = 0.6) + stat_qq_line(color = szin_taupe, linetype = "dashed") +
  labs(title = "Normalitási Q–Q diagram", x = "Elméleti kvantilisek", y = "Minta kvantilisek")
ggsave("output/02_qq_normalitas.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
