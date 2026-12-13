# Box-plot (medián szerint rendezve)

library(tidyverse)
source("00_setup/00_stilus.R")

ggplot(filter(df, !is.na(valtozonev), !is.na(csoport_valtozo)), aes(x = reorder(csoport_valtozo, valtozonev, FUN = median), y = valtozonev)) +
  geom_boxplot(fill = szin_masodik, color = szin_szoveg, alpha = 0.85, outlier.color = szin_fo) +
  coord_flip() +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Eloszlás csoportonként", subtitle = "Medián szerint növekvő sorrendben", x = NULL, y = "Érték")

ggsave("output/01_boxplot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
