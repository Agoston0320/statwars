# Pontdiagram lineáris trendvonallal (súlyozatlan és súlyozott)

library(tidyverse)
source("00_setup/00_stilus.R")

df_plot <- df %>% filter(!is.na(x_valtozo), !is.na(cel_valtozo))

ggplot(df_plot, aes(x = x_valtozo, y = cel_valtozo)) +
  geom_point(color = szin_masodik, alpha = 0.75, size = 2.6) +
  geom_smooth(method = "lm", se = TRUE, color = szin_fo, fill = szin_taupe, alpha = 0.25, linewidth = 1.1) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Két változó kapcsolata", subtitle = paste0("Pearson r = ", formaz_hu(cor(df_plot$x_valtozo, df_plot$cel_valtozo), 2)), x = "X változó", y = "Célváltozó")

ggsave("output/04_pontdiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# Súlyozva (pl. népességgel súlyozott buborékok és súlyozott trendvonal):
df_s <- df_plot %>% filter(!is.na(suly_valtozo))
r_s  <- cov.wt(cbind(df_s$x_valtozo, df_s$cel_valtozo), wt = df_s$suly_valtozo, cor = TRUE)$cor[1, 2]
ggplot(df_s, aes(x = x_valtozo, y = cel_valtozo, size = suly_valtozo)) +
  geom_point(color = szin_masodik, alpha = 0.65) +
  geom_smooth(aes(weight = suly_valtozo), method = "lm", se = TRUE, color = szin_fo, fill = szin_taupe, alpha = 0.25, linewidth = 1.1, show.legend = FALSE) +
  labs(title = "Két változó kapcsolata (súlyozva)", subtitle = paste0("Súlyozott Pearson r = ", formaz_hu(r_s, 2)), x = "X változó", y = "Célváltozó", size = "Súly")
ggsave("output/04_pontdiagram_sulyozott.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
