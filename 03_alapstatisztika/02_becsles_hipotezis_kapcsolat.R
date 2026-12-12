# ==============================================================================
# 03_alapstatisztika/02_becsles_hipotezis_kapcsolat.R - Próbák, kapcsolat, útelemzés, hatásméret
# ==============================================================================
library(tidyverse); library(ppcor); library(lavaan)

# --- 1. Becsléselmélet (95% konfidencia-intervallum átlagra és arányra) ---
t.test(df$y)$conf.int
prop.test(sum(df$siker == 1), nrow(df))$conf.int

# --- 2. Paraméteres hipotézisvizsgálatok ---
t.test(df$y, mu = 100)                        # egymintás t-próba
t.test(y ~ csoport2, data = df)               # kétmintás Welch t-próba
t.test(df$utana, df$elotte, paired = TRUE)    # páros t-próba
var.test(y ~ csoport2, data = df)             # szórás-egyezőség F-próba

# --- 3. Nemparaméteres próbák (illeszkedés & homogenitás) ---
chisq.test(table(df$kateg), p = c(0.5, 0.5))  # illeszkedésvizsgálat
ks.test(df$y, "pnorm", mean(df$y), sd(df$y))  # Kolmogorov-Smirnov illeszkedés
shapiro.test(df$y)                            # normalitás próba
wilcox.test(y ~ csoport2, data = df)          # Mann-Whitney homogenitás (2 csoport)
kruskal.test(y ~ csoport, data = df)          # Kruskal-Wallis (>2 csoport)

# --- 4. Kapcsolatvizsgálatok: asszociáció, ANOVA, korrelációk, regresszió, útelemzés ---
tab <- table(df$csoport, df$kateg)
chi <- chisq.test(tab)                        # asszociáció
m_aov <- aov(y ~ csoport, data = df); summary(m_aov); TukeyHSD(m_aov)

cor.test(df$x1, df$y, method = "pearson")     # Pearson korreláció
pcor.test(df$x1, df$y, df$z)                  # Parciális korreláció (z kontrollálva)
cor.test(df$x1, df$y, method = "spearman")    # Rangkorreláció (vagy "kendall")
m <- lm(y ~ x1 + x2, data = df); summary(m)   # Lineáris regresszió

# Útelemzés (Path analysis: X -> M -> Y közvetlen és közvetett hatás)
sem_mod <- "m ~ a * x1 \n y ~ c * x1 + b * m \n kozvetett := a * b \n teljes := c + (a * b)"
summary(sem(sem_mod, data = df), standardized = TRUE)

# --- 5. Hatásméretek: Cohen-d, Cramér-V, Eta-négyzet ---
cramer_v <- sqrt(chi$statistic / (sum(tab) * (min(dim(tab)) - 1)))
eta_sq   <- summary(m_aov)[[1]][1, "Sum Sq"] / sum(summary(m_aov)[[1]][, "Sum Sq"])
# Cohen-d két csoportra: (mean(g1) - mean(g2)) / sqrt(((n1-1)*var(g1) + (n2-1)*var(g2)) / (n1+n2-2))

# --- 6. Robusztusságvizsgálat ---
m_rob <- MASS::rlm(y ~ x1 + x2, data = df)
m_sub <- lm(y ~ x1 + x2, data = filter(df, megye != "Budapest"))
