# Korrelációs hőtérkép (alsó háromszög)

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

korr_mat <- df %>% select(where(is.numeric)) %>% cor(use = "pairwise.complete.obs")
korr_df  <- as.data.frame(as.table(korr_mat)) %>%
  rename(r = Freq) %>%
  mutate(Var1 = factor(Var1, levels = colnames(korr_mat)), Var2 = factor(Var2, levels = rev(colnames(korr_mat)))) %>%
  filter(as.numeric(Var1) < (ncol(korr_mat) + 1 - as.numeric(Var2))) %>%
  mutate(cimke = paste0(if_else(r >= 0, "+", ""), formaz_hu(r, 2)), szoveg_sz = if_else(abs(r) > 0.45, "#FFFFFF", szin_szoveg))

ggplot(korr_df, aes(x = Var1, y = Var2, fill = r)) +
  geom_tile(color = szin_hatter, linewidth = 1.5) +
  geom_text(aes(label = cimke, color = szoveg_sz), fontface = "bold", size = 3.8) +
  scale_color_identity() +
  scale_fill_gradient2(low = "#4A3728", mid = "#EDE9E2", high = szin_fo, midpoint = 0, limits = c(-1, 1), labels = label_number(decimal.mark = ",")) +
  theme_verseny() +
  theme(panel.grid.major.y = element_blank(), axis.line.x = element_blank(), axis.text.x = element_text(angle = 35, hjust = 1)) +
  labs(title = "Változók közötti lineáris korreláció", subtitle = "Pearson-féle korrelációs együtthatók (r)", x = NULL, y = NULL, fill = "Korreláció (r)")

dir.create("output", showWarnings = FALSE)
ggsave("output/09_korrelacios_hoterkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
