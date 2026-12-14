# Panelmodellek (pdim, Pooled OLS vs FE vs TWFE, Within R2, Swamy-Arora RE, klaszterezett SE, robusztus Hausman & ábra)

library(plm)       # plm a tidyverse ELŐTT (lag/between miatt)
library(tidyverse)
library(fixest)
library(lmtest)
source("00_setup/00_stilus.R")

# 1. Panel-egyediség (duplikált i-t tilos!) és kiegyensúlyozottság ellenőrzése
any(duplicated(dplyr::select(df, egyen_id, ido_id)))
pdim(df, index = c("egyen_id", "ido_id"))

# 2. Pooled OLS, Entity FE és TWFE klaszterezett SE-vel + Within R2 (wr2)
m_pool <- feols(cel_valtozo ~ x1 + x2, data = df, vcov = ~ egyen_id)
m_fe   <- feols(cel_valtozo ~ x1 + x2 | egyen_id, data = df, vcov = ~ egyen_id)
m_twfe <- feols(cel_valtozo ~ x1 + x2 | egyen_id + ido_id, data = df, vcov = ~ egyen_id)
etable(m_pool, m_fe, m_twfe)
r2(m_twfe, type = "wr2")                                   # tiszta egyeden belüli Within R2!

# 3. plm FE, RE (Swamy-Arora komponensek: sigma_u, sigma_alpha, theta), klaszterezett SE & robusztus Hausman
fe_plm <- plm(cel_valtozo ~ x1 + x2, data = df, index = c("egyen_id", "ido_id"), model = "within")
re_plm <- plm(cel_valtozo ~ x1 + x2, data = df, index = c("egyen_id", "ido_id"), model = "random")
summary(re_plm); ercomp(re_plm)
cbind(FE = coef(fe_plm), RE = coef(re_plm)[names(coef(fe_plm))])

coeftest(fe_plm, vcov = plm::vcovHC(fe_plm, type = "HC1", cluster = "group"))
coeftest(re_plm, vcov = plm::vcovHC(re_plm, type = "HC1", cluster = "group"))
phtest(fe_plm, re_plm)                                     # klasszikus Hausman (p < 0.05 -> FE!)
phtest(fe_plm, re_plm, method = "aux", vcov = \(x) plm::vcovHC(x, method = "arellano", cluster = "group")) # robusztus Hausman!

# 4. Pooled OLS vs. egyeden belüli (within-FE) meredekségek szórásdiagramja
kival <- unique(df$egyen_id)[1:min(7, n_distinct(df$egyen_id))]
df %>% filter(egyen_id %in% kival) %>% mutate(egyen_id = factor(egyen_id)) %>%
  ggplot(aes(x = x1, y = cel_valtozo)) +
  geom_point(aes(color = egyen_id), alpha = 0.7) +
  geom_smooth(aes(color = egyen_id, group = egyen_id), method = "lm", se = FALSE, linewidth = 0.8) +
  geom_smooth(data = df, aes(x = x1, y = cel_valtozo), method = "lm", se = FALSE, color = "black", linetype = "dashed", linewidth = 1.1) +
  labs(title = "Pooled OLS (szaggatott) vs. egyeden belüli (within) meredekségek", x = "x1", y = "Célváltozó", color = "Egyed")
ggsave("output/01_panel_pooled_vs_within.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
