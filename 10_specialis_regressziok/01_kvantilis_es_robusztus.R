# Kvantilis regresszió (10-90%) és robusztus MM-regresszió (lmrob)

library(tidyverse)
library(quantreg)
library(robustbase)
source("00_setup/00_stilus.R")

df_qr <- df %>% drop_na(cel_valtozo, x1, x2, x3)

summary(rq(cel_valtozo ~ x1 + x2 + x3, data = df_qr, tau = c(0.10, 0.50, 0.90)), se = "boot")
summary(lmrob(cel_valtozo ~ x1 + x2 + x3, data = df_qr))

ggplot(df_qr, aes(x = x1, y = cel_valtozo)) +
  geom_point(color = szin_taupe, alpha = 0.5) +
  geom_quantile(quantiles = c(0.10, 0.50, 0.90), color = szin_fo, linewidth = 1.1) +
  geom_smooth(method = "lm", se = FALSE, color = szin_szoveg, linetype = "dashed") +
  labs(title = "Kvantilis regresszió (10%, 50%, 90%) vs. OLS", subtitle = "Szaggatott vonal: hagyományos OLS átlaghatás", x = "x1", y = "Célváltozó")
ggsave("output/01_kvantilis_regresszio.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
