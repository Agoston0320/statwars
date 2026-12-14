# Vízesés diagram

library(tidyverse)
source("00_setup/00_stilus.R")

df_v <- df %>%
  filter(!is.na(kategoria_valtozo), !is.na(valtozonev)) %>%
  mutate(
    id = row_number(), kat = factor(kategoria_valtozo, levels = kategoria_valtozo),
    veg = cumsum(valtozonev), kezdet = lag(veg, default = 0),
    irany = if_else(valtozonev >= 0, "Növekedés", "Csökkenés")
  )
# Ha a végén külön Végeredmény ("osszeg") oszlop is kell: df_v <- bind_rows(df_v, tibble(id = nrow(df_v) + 1L, kat = factor("Végeredmény"), valtozonev = last(df_v$veg), kezdet = 0, veg = last(df_v$veg), irany = "Összeg"))

ggplot(df_v, aes(x = kat)) +
  geom_rect(aes(xmin = id - 0.35, xmax = id + 0.35, ymin = pmin(kezdet, veg), ymax = pmax(kezdet, veg), fill = irany)) +
  geom_text(aes(y = pmax(kezdet, veg), label = formaz_hu(valtozonev, 1)), vjust = -0.5, color = szin_szoveg, fontface = "bold", size = 3.8) +
  scale_fill_manual(values = c("Növekedés" = szin_szoveg, "Csökkenés" = szin_fo, "Összeg" = szin_taupe)) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Változások összetétele (vízesés diagram)", subtitle = paste0("Végeredmény: ", formaz_hu(last(df_v$veg), 1)), x = NULL, y = "Érték", fill = NULL)

ggsave("output/05_vizeses_diagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
