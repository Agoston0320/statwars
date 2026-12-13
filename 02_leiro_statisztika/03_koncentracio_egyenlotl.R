# Koncentráció (Gini, Lorenz, HHI, CR4, S80/S20, Palma, Hoover, LQ, Theil-dekompozíció)

library(tidyverse)
library(ineq)
library(DescTools)
source("00_setup/00_stilus.R")

df_poz <- df %>% filter(!is.na(valtozonev), valtozonev > 0) %>% arrange(desc(valtozonev)) %>% mutate(resz = valtozonev / sum(valtozonev))
ollok  <- df_poz %>% mutate(kvint = ntile(valtozonev, 5), dec = ntile(valtozonev, 10))

# Súlyozott eloszlási adatok (pl. népességsúllyal)
df_suly <- df %>%
  filter(!is.na(valtozonev), valtozonev > 0, !is.na(suly_valtozo), suly_valtozo > 0) %>%
  arrange(valtozonev) %>%
  mutate(p_suly = cumsum(suly_valtozo) / sum(suly_valtozo), y_suly = valtozonev * suly_valtozo)

# Theil-dekompozíció (csoporton belüli vs. közötti)
atlag_ossz  <- mean(df_poz$valtozonev)
osszeg_ossz <- sum(df_poz$valtozonev)
theil_csop  <- df_poz %>%
  group_by(csoport_valtozo) %>%
  summarise(suly_g = sum(valtozonev) / osszeg_ossz, atlag_g = mean(valtozonev), theil_g = mean((valtozonev / atlag_g) * log(valtozonev / atlag_g)), .groups = "drop")

t_within  <- sum(theil_csop$suly_g * theil_csop$theil_g)
t_between <- sum(theil_csop$suly_g * log(theil_csop$atlag_g / atlag_ossz))

# Végeredmény mutatók (súlyozatlan + súlyozott)
c(
  Gini        = formaz_hu(ineq::Gini(df_poz$valtozonev), 3),
  Gini_suly   = formaz_hu(DescTools::Gini(df_suly$valtozonev, weights = df_suly$suly_valtozo), 3),
  HHI_10000   = formaz_hu(sum((df_poz$resz * 100)^2), 1),
  CR4_pct     = formaz_hu(sum(head(df_poz$resz, 4)) * 100, 1),
  S80_S20     = formaz_hu(sum(ollok$valtozonev[ollok$kvint == 5]) / sum(ollok$valtozonev[ollok$kvint == 1]), 2),
  S80_S20_suly = formaz_hu(sum(df_suly$y_suly[df_suly$p_suly > 0.80]) / sum(df_suly$y_suly[df_suly$p_suly <= 0.20]), 2),
  Palma       = formaz_hu(sum(ollok$valtozonev[ollok$dec == 10]) / sum(ollok$valtozonev[ollok$dec <= 4]), 2),
  Palma_suly  = formaz_hu(sum(df_suly$y_suly[df_suly$p_suly > 0.90]) / sum(df_suly$y_suly[df_suly$p_suly <= 0.40]), 2),
  Hoover_pct  = formaz_hu(0.5 * sum(abs(df_poz$resz - 1 / nrow(df_poz))) * 100, 1),
  Theil_ossz  = formaz_hu(t_within + t_between, 3),
  Theil_belul = formaz_hu(t_within / (t_within + t_between) * 100, 1),
  Theil_kozt  = formaz_hu(t_between / (t_within + t_between) * 100, 1)
)

# Lokalizációs hányados (LQ > 1 -> felülreprezentált)
df <- df %>% mutate(lq = (valtozonev / sum(valtozonev, na.rm = TRUE)) / (alap_valtozo / sum(alap_valtozo, na.rm = TRUE)))

# Lorenz-görbe (súlyozatlan; súlyozotthoz cseréld df_lorenz-et df_lorenz_suly-ra)
df_lorenz      <- df_poz %>% arrange(valtozonev) %>% mutate(p = row_number() / n(), L = cumsum(valtozonev) / sum(valtozonev)) %>% bind_rows(tibble(p = 0, L = 0), .)
df_lorenz_suly <- df_suly %>% mutate(p = p_suly, L = cumsum(y_suly) / sum(y_suly)) %>% bind_rows(tibble(p = 0, L = 0), .)
ggplot(df_lorenz, aes(x = p, y = L)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_ribbon(aes(ymin = L, ymax = p), fill = szin_masodik, alpha = 0.2) +
  geom_line(color = szin_fo, linewidth = 1.2) +
  scale_x_continuous(labels = label_percent(decimal.mark = ",")) +
  scale_y_continuous(labels = label_percent(decimal.mark = ",")) +
  coord_equal() +
  labs(title = "Lorenz-görbe", subtitle = paste0("Gini = ", formaz_hu(ineq::Gini(df_poz$valtozonev), 3)), x = "Sokaság (%)", y = "Érték (%)")
ggsave("output/lorenz_gorbe.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
