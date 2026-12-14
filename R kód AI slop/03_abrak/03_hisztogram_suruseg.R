# Hisztogram és sűrűséggörbe mediánvonallal

library(tidyverse)

library(scales)
szin_hatter <- "#FAF7F2"
szin_szoveg <- "#4A3728"
szin_masodik <- "#BE4B48"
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

df_plot      <- df %>% filter(!is.na(valtozonev))
median_ertek <- median(df_plot$valtozonev)

ggplot(df_plot, aes(x = valtozonev)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, fill = szin_masodik, color = szin_hatter, linewidth = 0.6) +
  geom_density(color = szin_szoveg, linewidth = 1.2) +
  geom_vline(xintercept = median_ertek, color = szin_szoveg, linetype = "dashed", linewidth = 1.1) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Változó eloszlása", subtitle = paste0("Szaggatott vonal: medián = ", formaz_hu(median_ertek)), x = "Érték", y = "Sűrűség")

dir.create("output", showWarnings = FALSE)
ggsave("output/03_hisztogram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
