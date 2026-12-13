# Korrelációs hőtérkép (alsó háromszög)

library(tidyverse)
source("00_setup/00_stilus.R")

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

ggsave("output/09_korrelacios_hoterkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
