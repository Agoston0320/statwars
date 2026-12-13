# Vonaldiagram (csoportonkénti idősor)

library(tidyverse)
source("00_setup/00_stilus.R")

ggplot(filter(df, !is.na(valtozonev), !is.na(ev_valtozo), !is.na(csoport_valtozo)), aes(x = ev_valtozo, y = valtozonev, color = csoport_valtozo, group = csoport_valtozo)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.3) +
  scale_color_manual(values = paletta_verseny) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Időbeli alakulás csoportonként", subtitle = "Fő mutató trendje", x = "Időszak", y = "Érték", color = NULL)

ggsave("output/02_vonaldiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
