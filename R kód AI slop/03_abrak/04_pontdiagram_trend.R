# Pontdiagram lineáris trendvonallal (súlyozatlan és súlyozott)

library(tidyverse)

library(scales)
szin_hatter <- "#FAF7F2"
szin_fo <- "#8B1E24"
szin_masodik <- "#BE4B48"
szin_taupe <- "#A39284"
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

df_plot <- df %>% filter(!is.na(x_valtozo), !is.na(cel_valtozo))

ggplot(df_plot, aes(x = x_valtozo, y = cel_valtozo)) +
  geom_point(color = szin_masodik, alpha = 0.75, size = 2.6) +
  geom_smooth(method = "lm", se = TRUE, color = szin_fo, fill = szin_taupe, alpha = 0.25, linewidth = 1.1) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Két változó kapcsolata", subtitle = paste0("Pearson r = ", formaz_hu(cor(df_plot$x_valtozo, df_plot$cel_valtozo), 2)), x = "X változó", y = "Célváltozó")

dir.create("output", showWarnings = FALSE)
ggsave("output/04_pontdiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# Súlyozva (pl. népességgel súlyozott buborékok és súlyozott trendvonal):
df_s <- df_plot %>% filter(!is.na(suly_valtozo))
r_s  <- cov.wt(cbind(df_s$x_valtozo, df_s$cel_valtozo), wt = df_s$suly_valtozo, cor = TRUE)$cor[1, 2]
ggplot(df_s, aes(x = x_valtozo, y = cel_valtozo, size = suly_valtozo)) +
  geom_point(color = szin_masodik, alpha = 0.65) +
  geom_smooth(aes(weight = suly_valtozo), method = "lm", se = TRUE, color = szin_fo, fill = szin_taupe, alpha = 0.25, linewidth = 1.1, show.legend = FALSE) +
  labs(title = "Két változó kapcsolata (súlyozva)", subtitle = paste0("Súlyozott Pearson r = ", formaz_hu(r_s, 2)), x = "X változó", y = "Célváltozó", size = "Súly")
dir.create("output", showWarnings = FALSE)
ggsave("output/04_pontdiagram_sulyozott.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
