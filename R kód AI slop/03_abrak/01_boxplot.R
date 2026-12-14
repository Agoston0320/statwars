# Box-plot (medián szerint rendezve)

library(tidyverse)

library(scales)
szin_hatter <- "#FAF7F2"
szin_szoveg <- "#4A3728"
szin_fo <- "#8B1E24"
szin_masodik <- "#BE4B48"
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

ggplot(filter(df, !is.na(valtozonev), !is.na(csoport_valtozo)), aes(x = reorder(csoport_valtozo, valtozonev, FUN = median), y = valtozonev)) +
  geom_boxplot(fill = szin_masodik, color = szin_szoveg, alpha = 0.85, outlier.color = szin_fo) +
  coord_flip() +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Eloszlás csoportonként", subtitle = "Medián szerint növekvő sorrendben", x = NULL, y = "Érték")

dir.create("output", showWarnings = FALSE)
ggsave("output/01_boxplot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
