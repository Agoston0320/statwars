# Hatásméretek (Hedges g, Cohen d, Cliff delta, Cramér-V, eta2), Yuen nyírt t-próba, rétegzett BCa bootstrap & HC3

library(tidyverse)
library(effectsize)
library(WRS2)
library(boot)
library(fixest)
source("00_setup/00_stilus.R")

# 1. Csoportstatisztikák összehasonlítása (átlag vs. medián vs. 20%-os nyírt átlag)
df_g <- df %>% filter(!is.na(cel_valtozo), !is.na(csoport_2szintu)) %>% mutate(csoport_2szintu = droplevels(as.factor(csoport_2szintu)))
df_g %>% group_by(csoport_2szintu) %>%
  summarise(n = n(), atlag = mean(cel_valtozo), sd = sd(cel_valtozo), median = median(cel_valtozo), nyirt_20 = mean(cel_valtozo, trim = 0.2), .groups = "drop")

# 2. Hatásméretek & robusztus kétcsoportos próbák (Welch vs. Yuen 20% nyírt t-próba + Wilcoxon)
hedges_g(cel_valtozo ~ csoport_2szintu, data = df_g)     # kis mintára (n < 50) korrigált!
cohens_d(cel_valtozo ~ csoport_2szintu, data = df_g)
cliffs_delta(cel_valtozo ~ csoport_2szintu, data = df_g) # küszöbök: 0.15 / 0.33 / 0.47
t.test(cel_valtozo ~ csoport_2szintu, data = df_g)
yuen(cel_valtozo ~ csoport_2szintu, data = df_g, tr = 0.2)
wilcox.test(cel_valtozo ~ csoport_2szintu, data = df_g)

cramers_v(table(df$kategoria1, df$kategoria2))
eta_squared(aov(cel_valtozo ~ as.factor(csoport_valtozo), data = df))

# 3. Csoportonként rétegzett (strata!) percentilis és BCa bootstrap 95% CI (R = 2000)
nyirt_diff <- function(d, i) {
  sub <- d[i, ]; lv <- levels(sub$csoport_2szintu)
  mean(sub$cel_valtozo[sub$csoport_2szintu == lv[1]], trim = 0.2) - mean(sub$cel_valtozo[sub$csoport_2szintu == lv[2]], trim = 0.2)
}
set.seed(123)
b_res <- boot(df_g, statistic = nyirt_diff, R = 2000, strata = df_g$csoport_2szintu)
boot.ci(b_res, type = c("perc", "bca"))

# 4. Robusztusság több OLS specifikáción (HC3)
m1 <- feols(cel_valtozo ~ fo_valtozo, data = df, vcov = "HC3")
m2 <- feols(cel_valtozo ~ fo_valtozo + kontroll1, data = df, vcov = "HC3")
m3 <- feols(cel_valtozo ~ fo_valtozo + kontroll1 | csoport_valtozo, data = df, vcov = "HC3")
etable(m1, m2, m3, headers = c("Alap", "Kontrollal", "Fix hatással"))
