# Vonaldiagram (csoportonkénti idősor)

library(tidyverse)

library(scales)
szin_hatter <- "#FAF7F2"
paletta_verseny <- c("#8B1E24", "#BE4B48", "#4A3728", "#A39284", "#D49B7E", "#6E473B")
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

ggplot(filter(df, !is.na(valtozonev), !is.na(ev_valtozo), !is.na(csoport_valtozo)), aes(x = ev_valtozo, y = valtozonev, color = csoport_valtozo, group = csoport_valtozo)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.3) +
  scale_color_manual(values = paletta_verseny) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Időbeli alakulás csoportonként", subtitle = "Fő mutató trendje", x = "Időszak", y = "Érték", color = NULL)

dir.create("output", showWarnings = FALSE)
ggsave("output/02_vonaldiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
