# Hatásméretek (Cohen-d, Cramér-V, eta^2) és többmodelles robusztusság (HC3)

library(tidyverse)
library(effectsize)
library(fixest)
source("00_setup/00_stilus.R")

# Hatásméretek
cohens_d(cel_valtozo ~ csoport_2szintu, data = df)
cramers_v(table(df$kategoria1, df$kategoria2))
eta_squared(aov(cel_valtozo ~ as.factor(csoport_valtozo), data = df))

# Robusztusság több specifikáción (fixest 1-soros HC3)
m1 <- feols(cel_valtozo ~ fo_valtozo, data = df, vcov = "HC3")
m2 <- feols(cel_valtozo ~ fo_valtozo + kontroll1, data = df, vcov = "HC3")
m3 <- feols(cel_valtozo ~ fo_valtozo + kontroll1 | csoport_valtozo, data = df, vcov = "HC3")
etable(m1, m2, m3, headers = c("Alap", "Kontrollal", "Fix hatással"))
