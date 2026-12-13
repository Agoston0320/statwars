# OLS regresszió alapértelmezett HC3 robusztus standard hibával, BP-teszttel és VIF-fel

library(tidyverse)
library(fixest)
library(sandwich)
library(lmtest)
library(car)
library(modelsummary)

# 1. Leggyorsabb 1-soros OLS + HC3 standard hiba (súlyozatlan és súlyozott)
feols(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df, vcov = "HC3")
feols(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df, weights = ~ suly_valtozo, vcov = "HC3")

# 2. Klasszikus lm() + HC3 + diagnosztika + modelsummary (súlyozáshoz add hozzá: weights = suly_valtozo)
mod <- lm(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df)
coeftest(mod, vcov = vcovHC(mod, type = "HC3"))
bptest(mod)
vif(mod)

modelsummary(list("OLS (HC3)" = mod), vcov = "HC3", stars = TRUE, fmt = fmt_decimal(digits = 3, dec_mark = ",", big_mark = " "))
