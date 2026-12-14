# Vízesés diagram

library(tidyverse)

library(scales)
szin_hatter <- "#FAF7F2"
szin_szoveg <- "#4A3728"
szin_fo <- "#8B1E24"
formaz_hu <- function(x, tizedes = 2) formatC(round(x, tizedes), format = "f", digits = tizedes, big.mark = " ", decimal.mark = ",")
theme_verseny <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background    = element_rect(fill = "#FAF7F2", color = NA),
      panel.background   = element_rect(fill = "#FAF7F2", color = NA),
      panel.grid.major.y = element_line(color = "#E6DED4", linewidth = 0.5),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      axis.line.x        = element_line(color = "#C8BDB0", linewidth = 0.6),
      text               = element_text(color = "#4A3728"),
      axis.text          = element_text(color = "#4A3728", face = "bold"),
      axis.title         = element_text(color = "#4A3728", face = "bold"),
      plot.title         = element_text(color = "#4A3728", face = "bold", size = base_size + 3),
      plot.subtitle      = element_text(color = "#6E5A4B", size = base_size - 1, margin = margin(b = 10)),
      legend.position    = "bottom",
      legend.background  = element_rect(fill = "#FAF7F2", color = NA),
      legend.key         = element_rect(fill = "#FAF7F2", color = NA),
      strip.text         = element_text(color = "#4A3728", face = "bold")
    )
}
theme_set(theme_verseny())

df_v <- df %>%
  filter(!is.na(kategoria_valtozo), !is.na(valtozonev)) %>%
  mutate(id = row_number(), kat = factor(kategoria_valtozo, levels = kategoria_valtozo), veg = cumsum(valtozonev), kezdet = lag(veg, default = 0), irany = if_else(valtozonev >= 0, "Növekedés", "Csökkenés"))

ggplot(df_v, aes(x = kat)) +
  geom_rect(aes(xmin = id - 0.35, xmax = id + 0.35, ymin = kezdet, ymax = veg, fill = irany)) +
  geom_text(aes(y = pmax(kezdet, veg), label = formaz_hu(valtozonev, 1)), vjust = -0.5, color = szin_szoveg, fontface = "bold", size = 3.8) +
  scale_fill_manual(values = c("Növekedés" = szin_szoveg, "Csökkenés" = szin_fo)) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Változások összetétele (vízesés diagram)", subtitle = paste0("Végeredmény: ", formaz_hu(last(df_v$veg), 1)), x = NULL, y = "Érték", fill = NULL)

dir.create("output", showWarnings = FALSE)
ggsave("output/05_vizeses_diagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
