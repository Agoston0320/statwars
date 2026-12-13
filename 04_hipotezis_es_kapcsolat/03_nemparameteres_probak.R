# Nemparaméteres próbák (illeszkedés: egyenletes, normál, egyedi; homogenitás)

library(tidyverse)

# Illeszkedésvizsgálatok (egyenletes, normális, egyedi elméleti arányok)
chisq.test(table(df$kategoria_valtozo))
shapiro.test(head(na.omit(df$valtozonev), 5000))
chisq.test(table(df$kategoria_valtozo), p = c(0.50, 0.30, 0.20))

# Homogenitásvizsgálatok (Khi2, 2-mintás K-S, Mann-Whitney U, Kruskal-Wallis)
chisq.test(table(df$csoport_valtozo, df$kategoria_valtozo))
csop <- unique(na.omit(df$csoport_2szintu))
ks.test(df$valtozonev[df$csoport_2szintu == csop[1]], df$valtozonev[df$csoport_2szintu == csop[2]])
wilcox.test(valtozonev ~ csoport_2szintu, data = df)
kruskal.test(valtozonev ~ as.factor(csoport_valtozo), data = df)
