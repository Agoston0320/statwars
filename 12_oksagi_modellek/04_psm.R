# Propensity Score Matching (MatchIt + egyensúly ellenőrzés)

library(tidyverse)
library(MatchIt)
library(cobalt)
library(marginaleffects)

df_p   <- df %>% drop_na(cel_valtozo, kezelt, x1, x2, x3)
m_out  <- matchit(kezelt ~ x1 + x2 + x3, data = df_p, method = "nearest", caliper = 0.2)
bal.tab(m_out, thresholds = c(m = 0.1))

df_par <- match.data(m_out)
mod_p  <- lm(cel_valtozo ~ kezelt * (x1 + x2 + x3), data = df_par, weights = weights)
avg_comparisons(mod_p, variables = "kezelt", vcov = ~ subclass, newdata = subset(df_par, kezelt == 1), wts = "weights")
