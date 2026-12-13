# Small multiple (rácsba rendezett csoportonkénti diagramok)

library(tidyverse)
source("00_setup/00_stilus.R")

ggplot(filter(df, !is.na(ev_valtozo), !is.na(valtozonev), !is.na(csoport_valtozo)), aes(x = ev_valtozo, y = valtozonev)) +
  geom_line(color = szin_fo, linewidth = 1) +
  geom_point(color = szin_masodik, size = 1.6) +
  facet_wrap(~ csoport_valtozo, ncol = 4, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Időbeli trendek csoportonként", subtitle = "Szabad Y-skálával", x = "Időszak", y = "Érték")

ggsave("output/07_small_multiple.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
