# Forest plot (HC3 regressziós együtthatók 95%-os CI-vel)

library(tidyverse)
library(broom)
library(sandwich)
library(lmtest)

library(scales)
szin_hatter <- "#FAF7F2"
szin_fo <- "#8B1E24"
szin_taupe <- "#A39284"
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

mod <- lm(cel_valtozo ~ x1 + x2 + x3, data = drop_na(df, cel_valtozo, x1, x2, x3))
df_h <- coeftest(mod, vcov = vcovHC(mod, type = "HC3")) %>% tidy(conf.int = TRUE) %>% filter(term != "(Intercept)")

ggplot(df_h, aes(x = estimate, y = reorder(term, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), color = szin_fo, linewidth = 1, size = 0.7) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Becsült hatások (95%-os HC3 CI)", subtitle = "Magyarázó változók hatása a célváltozóra", x = "Együttható", y = NULL)

dir.create("output", showWarnings = FALSE)
ggsave("output/06_forest_plot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
