# Leíró statisztikák, kvantilisek, momentumok és alakmutatók

library(tidyverse)
library(moments)
library(Hmisc)
source("00_setup/00_stilus.R")

# Súlyozatlan leíró statisztikák
df %>%
  filter(!is.na(valtozonev)) %>%
  summarise(
    n                 = formaz_hu(n(), 0),
    atlag             = formaz_hu(mean(valtozonev)),
    median            = formaz_hu(median(valtozonev)),
    q1                = formaz_hu(quantile(valtozonev, 0.25)),
    q3                = formaz_hu(quantile(valtozonev, 0.75)),
    iqr               = formaz_hu(IQR(valtozonev)),
    szoras            = formaz_hu(sd(valtozonev)),
    mad               = formaz_hu(mad(valtozonev)),
    cv_pct            = formaz_hu(sd(valtozonev) / mean(valtozonev) * 100, 1),
    ferdeseg          = formaz_hu(skewness(valtozonev), 3),
    csucsossag_excess = formaz_hu(kurtosis(valtozonev) - 3, 3)
  )

# Súlyozott leíró statisztikák (pl. népességgel vagy minta-súllyal)
df %>%
  filter(!is.na(valtozonev), !is.na(suly_valtozo)) %>%
  summarise(
    suly_atlag  = formaz_hu(weighted.mean(valtozonev, w = suly_valtozo)),
    suly_q1     = formaz_hu(wtd.quantile(valtozonev, weights = suly_valtozo, probs = 0.25)),
    suly_median = formaz_hu(wtd.quantile(valtozonev, weights = suly_valtozo, probs = 0.50)),
    suly_q3     = formaz_hu(wtd.quantile(valtozonev, weights = suly_valtozo, probs = 0.75)),
    suly_szoras = formaz_hu(sqrt(wtd.var(valtozonev, weights = suly_valtozo)))
  )
