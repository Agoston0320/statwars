# Propensity Score Matching (MatchIt + egyensúly un=TRUE), IPW-ATT, szélsőséges súly check & Love-diagram

library(tidyverse)
library(MatchIt)
library(cobalt)
library(marginaleffects)
library(sandwich)
library(lmtest)
source("00_setup/00_stilus.R")

df_p <- df %>% drop_na(cel_valtozo, kezelt, x1, x2, x3)

# 0. Naiv nyers különbség referenciának (szelekciós torzítás ellenőrzése)
mod_naiv <- lm(cel_valtozo ~ kezelt, data = df_p)
coeftest(mod_naiv, vcov = vcovHC(mod_naiv, type = "HC1"))

# 1. Nearest-neighbor PSM (caliper = 0.2), kizárt kezeltek aránya (< 10-15%!) & nyers/korrigált SMD (un = TRUE!)
m_out <- matchit(kezelt ~ x1 + x2 + x3, data = df_p, method = "nearest", caliper = 0.2)
summary(m_out)
bal.tab(m_out, un = TRUE, thresholds = c(m = 0.1))

df_par <- match.data(m_out)
mod_p  <- lm(cel_valtozo ~ kezelt * (x1 + x2 + x3), data = df_par, weights = weights)
avg_comparisons(mod_p, variables = "kezelt", vcov = ~ subclass, newdata = subset(df_par, kezelt == 1), wts = "weights")

# 2. Inverz valószínűségi súlyozás (IPW-ATT), szélsőséges súlyok (w_i > 10) ellenőrzése & ATT
ps_mod <- glm(kezelt ~ x1 + x2 + x3, data = df_p, family = binomial())
df_ipw <- df_p %>% mutate(ps = predict(ps_mod, type = "response"), w_ipw = if_else(kezelt == 1, 1, ps / (1 - ps)))
c(extrem_w10_db = sum(df_ipw$w_ipw > 10), max_w = max(df_ipw$w_ipw))
bal.tab(kezelt ~ x1 + x2 + x3, data = df_ipw, weights = "w_ipw", estimand = "ATT", un = TRUE, thresholds = c(m = 0.1))
mod_ipw <- lm(cel_valtozo ~ kezelt, data = df_ipw, weights = w_ipw)
coeftest(mod_ipw, vcov = vcovHC(mod_ipw, type = "HC1"))

# 3. Összevont Love-diagram (Nyers vs. PSM vs. IPW, |SMD| < 0.10 küszöb)
love.plot(kezelt ~ x1 + x2 + x3, data = df_ipw, weights = list(PSM = get.w(m_out), IPW = df_ipw$w_ipw),
          estimand = "ATT", abs = TRUE, thresholds = c(m = 0.1), var.order = "unadjusted") +
  theme_verseny() + labs(title = "Kovariáns-egyensúly: Love-diagram (Nyers, PSM, IPW)")
ggsave("output/04_psm_love_plot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
