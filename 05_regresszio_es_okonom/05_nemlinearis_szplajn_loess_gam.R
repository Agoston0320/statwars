# Nemlineáris kapcsolatok: szakaszonként lineáris szplájn, LOESS, binscatter és GAM

library(tidyverse)
library(mgcv)
source("00_setup/00_stilus.R")

df_nl <- df %>% drop_na(cel_valtozo, x_valtozo)
c1    <- median(df_nl$x_valtozo)

# Szplájn, LOESS, GAM és 20-sávos binscatter
summary(lm(cel_valtozo ~ x_valtozo + pmax(0, x_valtozo - c1), data = df_nl))
summary(gam(cel_valtozo ~ s(x_valtozo), data = df_nl, method = "REML"))

bin_df <- df_nl %>% mutate(bin = ntile(x_valtozo, 20)) %>% group_by(bin) %>% summarise(x = mean(x_valtozo), y = mean(cel_valtozo), .groups = "drop")
ggplot(df_nl, aes(x = x_valtozo, y = cel_valtozo)) +
  geom_point(data = bin_df, aes(x = x, y = y), color = szin_szoveg, size = 3) +
  geom_smooth(method = "loess", span = 0.75, color = szin_fo, fill = szin_taupe, alpha = 0.2) +
  geom_vline(xintercept = c1, linetype = "dashed", color = szin_masodik) +
  labs(title = "Nemlineáris kapcsolat (Binscatter + LOESS)", subtitle = paste0("Töréspont: ", formaz_hu(c1)), x = "X változó", y = "Célváltozó")
ggsave("output/05_nemlinearis.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
