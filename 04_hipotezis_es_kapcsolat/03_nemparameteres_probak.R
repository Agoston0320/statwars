# Nemparaméteres próbák (illeszkedés, várt cellák, Fisher egzakt, 1- és 2-mintás KS, Mann-Whitney, Kruskal-Wallis)

library(tidyverse)

# 1. Illeszkedésvizsgálatok és várt cellagyakoriságok (min >= 5; 2x2-nél függetlenségnél korrekció nélkül)
khi_egyenl <- chisq.test(table(df$kategoria_valtozo)); min(khi_egyenl$expected) >= 5
chisq.test(table(df$kategoria_valtozo), p = c(0.50, 0.30, 0.20))

# Shapiro-Wilk (n > 5000-nél véletlen mintával, soha ne rendezett head-del!) & 1-mintás külső referencia KS
set.seed(123); x_ok <- na.omit(df$valtozonev)
shapiro.test(if (length(x_ok) > 5000) sample(x_ok, 5000) else x_ok)
ks.test(x_ok, "pnorm", mean = 400, sd = 50) # CSAK külső, nem mintából becsült paraméterrel!

# Osztályközös khi-négyzet normalitásvizsgálat becsült paraméterekkel (df = k - 1 - 2)
mu_hat <- mean(x_ok); sd_hat <- sd(x_ok)
hatarok <- c(-Inf, quantile(x_ok, probs = seq(0.2, 0.8, by = 0.2)), Inf)
obs <- as.numeric(table(cut(x_ok, breaks = hatarok, right = FALSE)))
vart <- length(x_ok) * diff(pnorm(hatarok, mean = mu_hat, sd = sd_hat))
X2_norm <- sum((obs - vart)^2 / vart); df_norm <- length(obs) - 3
c(X2 = X2_norm, df = df_norm, p = pchisq(X2_norm, df = df_norm, lower.tail = FALSE))

# 2. Homogenitásvizsgálatok (Khi2 + Fisher egzakt ritka cellára, 2-mintás KS, Mann-Whitney U, Kruskal-Wallis)
tab_hk <- table(df$csoport_valtozo, df$kategoria_valtozo)
khi_hk <- chisq.test(tab_hk, correct = FALSE)
c(min_vart = min(khi_hk$expected), ot_alatti_arany = mean(khi_hk$expected < 5))
if (min(khi_hk$expected) < 5) fisher.test(tab_hk) # ritka cellára egzakt próba (+ OR és CI 2x2-nél)

csop <- unique(na.omit(df$csoport_2szintu))
ks.test(df$valtozonev[df$csoport_2szintu == csop[1]], df$valtozonev[df$csoport_2szintu == csop[2]])
wilcox.test(valtozonev ~ csoport_2szintu, data = df)
kruskal.test(valtozonev ~ as.factor(csoport_valtozo), data = df)
