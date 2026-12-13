# Asszociáció (Khi2 + Cramér-V), vegyes kapcsolat (H^2/eta^2 + ANOVA) és korrelációk

library(tidyverse)
library(ppcor)

# 1. Asszociáció (Khi2 és Cramér-V)
tabla <- table(df$kategoria1, df$kategoria2)
khi   <- chisq.test(tabla)
c(chi2_p = khi$p.value, cramer_v = sqrt(as.numeric(khi$statistic) / (sum(tabla) * min(nrow(tabla) - 1, ncol(tabla) - 1))))

# 2. Vegyes kapcsolat (H^2 = eta^2) és ANOVA
anova_mod <- aov(valtozonev ~ as.factor(csoport_valtozo), data = df)
ss <- summary(anova_mod)[[1]]$`Sum Sq`
c(eta_negyzet = ss[1] / sum(ss), anova_p = summary(anova_mod)[[1]][["Pr(>F)"]][1])

# 3. Korrelációk (Pearson, súlyozott Pearson, Spearman, Kendall, parciális)
df_k <- df %>% select(valtozo1, valtozo2, kontroll_valtozo) %>% drop_na()
cor.test(df_k$valtozo1, df_k$valtozo2, method = "pearson")
cor.test(df_k$valtozo1, df_k$valtozo2, method = "spearman", exact = FALSE)
cor.test(df_k$valtozo1, df_k$valtozo2, method = "kendall", exact = FALSE)
pcor.test(df_k$valtozo1, df_k$valtozo2, df_k$kontroll_valtozo, method = "pearson")

# Súlyozott Pearson korreláció:
df_ks <- df %>% select(valtozo1, valtozo2, suly_valtozo) %>% drop_na()
cov.wt(cbind(df_ks$valtozo1, df_ks$valtozo2), wt = df_ks$suly_valtozo, cor = TRUE)$cor[1, 2]
