# Forest plot (HC3 regressziós együtthatók 95%-os CI-vel)

library(tidyverse)
library(broom)
library(sandwich)
library(lmtest)
source("00_setup/00_stilus.R")

mod <- lm(cel_valtozo ~ x1 + x2 + x3, data = drop_na(df, cel_valtozo, x1, x2, x3))
df_h <- coeftest(mod, vcov = vcovHC(mod, type = "HC3")) %>% tidy(conf.int = TRUE) %>% filter(term != "(Intercept)")

ggplot(df_h, aes(x = estimate, y = reorder(term, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), color = szin_fo, linewidth = 1, size = 0.7) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Becsült hatások (95%-os HC3 CI)", subtitle = "Magyarázó változók hatása a célváltozóra", x = "Együttható", y = NULL)

ggsave("output/06_forest_plot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
