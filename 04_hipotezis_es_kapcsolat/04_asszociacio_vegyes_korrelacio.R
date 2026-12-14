# Asszociáció (Khi2, Cramér-V, Bergsma V~, 2x2 Phi/Yule-Q/OR, Goodman-Kruskal tau), vegyes (H, eta2_H) & korrelációk

library(ppcor)     # ppcor (MASS) és DescTools MINDIG a tidyverse ELŐTT, hogy ne fedje el dplyr::select-et!
library(DescTools)
library(tidyverse)
source("00_setup/00_stilus.R")

# 1. Asszociáció: R×C Khi2, Cramér-V, Bergsma korrigált V~, Goodman-Kruskal tau + 2×2 (Phi, Yule Q, OR)
tabla <- table(df$kategoria1, df$kategoria2)
khi   <- chisq.test(tabla, correct = FALSE)
n_t <- sum(tabla); R_sz <- nrow(tabla); C_sz <- ncol(tabla)
phi2_k <- max(0, as.numeric(khi$statistic) / n_t - (R_sz - 1) * (C_sz - 1) / (n_t - 1))
R_k <- R_sz - (R_sz - 1)^2 / (n_t - 1); C_k <- C_sz - (C_sz - 1)^2 / (n_t - 1)
c(chi2_p = khi$p.value, cramer_v = sqrt(as.numeric(khi$statistic) / (n_t * min(R_sz - 1, C_sz - 1))),
  cramer_v_bergsma = sqrt(phi2_k / min(R_k - 1, C_k - 1)),
  tau_col = GoodmanKruskalTau(tabla, direction = "column"), tau_row = GoodmanKruskalTau(tabla, direction = "row"))

# 2x2 esetén: a <- tabla[1,1]; b <- tabla[1,2]; c_ <- tabla[2,1]; d <- tabla[2,2]
# c(phi = (a*d - b*c_) / sqrt((a+b)*(c_+d)*(a+c_)*(b+d)), yule_q = (a*d - b*c_) / (a*d + b*c_), or = (a*d) / (b*c_))

# 2. Vegyes kapcsolat: H^2 = eta^2, korrelációs hányados (H), ANOVA & nemparaméteres Kruskal-Wallis eta_H^2
df_v <- df %>% dplyr::select(valtozonev, csoport_valtozo) %>% drop_na()
anova_mod <- aov(valtozonev ~ as.factor(csoport_valtozo), data = df_v)
ss <- summary(anova_mod)[[1]]$`Sum Sq`; eta2 <- ss[1] / sum(ss)
kw <- kruskal.test(valtozonev ~ as.factor(csoport_valtozo), data = df_v)
c(H = sqrt(eta2), eta2 = eta2, anova_p = summary(anova_mod)[[1]][["Pr(>F)"]][1],
  eta2_H = (as.numeric(kw$statistic) - n_distinct(df_v$csoport_valtozo) + 1) / (nrow(df_v) - n_distinct(df_v$csoport_valtozo)), kw_p = kw$p.value)

# 3. Korrelációk (Pearson, súlyozott Pearson, Spearman, Kendall, parciális, szemiparciális + Delta R2) & ábra
df_k <- df %>% dplyr::select(valtozo1, valtozo2, kontroll_valtozo) %>% drop_na()
cor.test(df_k$valtozo1, df_k$valtozo2, method = "pearson")
cor.test(df_k$valtozo1, df_k$valtozo2, method = "spearman", exact = FALSE)
cor.test(df_k$valtozo1, df_k$valtozo2, method = "kendall", exact = FALSE)
pcor.test(df_k$valtozo1, df_k$valtozo2, df_k$kontroll_valtozo, method = "pearson")
sp <- spcor.test(df_k$valtozo1, df_k$valtozo2, df_k$kontroll_valtozo, method = "pearson")
c(szemiparcialis_r = sp$estimate, delta_R2 = sp$estimate^2, p = sp$p.value)

df_ks <- df %>% dplyr::select(valtozo1, valtozo2, suly_valtozo) %>% drop_na()
cov.wt(cbind(df_ks$valtozo1, df_ks$valtozo2), wt = df_ks$suly_valtozo, cor = TRUE)$cor[1, 2]

ggplot(df_k, aes(x = valtozo1, y = valtozo2, color = kontroll_valtozo)) +
  geom_point(alpha = 0.75, size = 2.2) + geom_smooth(method = "lm", se = FALSE, color = szin_fo) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed", color = szin_szoveg) +
  labs(title = "Korreláció vizuális ellenőrzése (lineáris vs. LOESS)", x = "valtozo1", y = "valtozo2")
ggsave("output/04_korrelacio_ellenorzes.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
