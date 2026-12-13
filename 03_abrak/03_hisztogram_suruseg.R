# Hisztogram és sűrűséggörbe mediánvonallal

library(tidyverse)
source("00_setup/00_stilus.R")

df_plot      <- df %>% filter(!is.na(valtozonev))
median_ertek <- median(df_plot$valtozonev)

ggplot(df_plot, aes(x = valtozonev)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, fill = szin_masodik, color = szin_hatter, linewidth = 0.6) +
  geom_density(color = szin_szoveg, linewidth = 1.2) +
  geom_vline(xintercept = median_ertek, color = szin_szoveg, linetype = "dashed", linewidth = 1.1) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Változó eloszlása", subtitle = paste0("Szaggatott vonal: medián = ", formaz_hu(median_ertek)), x = "Érték", y = "Sűrűség")

ggsave("output/03_hisztogram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
