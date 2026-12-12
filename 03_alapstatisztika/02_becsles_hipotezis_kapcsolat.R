# ==============================================================================
# 03_alapstatisztika/02_becsles_hipotezis_kapcsolat.R - Próbák, kapcsolat, útelemzés, hatásméret
# ==============================================================================
library(ppcor); library(lavaan); library(tidyverse) # ppcor a tidyverse ELŐTT (MASS ne takarja el select-et!)
# ADAT: 1 sor = 1 megfigyelés; csoport2 = pontosan 2 szintű, csoport/kateg = factor, siker = 0/1; páros t-próbához elotte/utana wide (1 sor = 1 alany).

# --- 1. Becsléselmélet (95% konfidencia-intervallum átlagra és arányra) ---
t.test(df$y)$conf.int
prop.test(sum(df$siker == 1, na.rm = TRUE), sum(!is.na(df$siker)))$conf.int

# --- 2. Paraméteres hipotézisvizsgálatok ---
t.test(df$y, mu = 100)                        # egymintás t-próba
t.test(y ~ csoport2, data = df)               # kétmintás Welch t-próba
t.test(df$utana, df$elotte, paired = TRUE)    # páros t-próba
var.test(y ~ csoport2, data = df)             # szórás-egyezőség F-próba

# --- 3. Nemparaméteres próbák (illeszkedés & homogenitás) ---
chisq.test(table(df$kateg), p = c(0.5, 0.5))  # illeszkedés (length(p) == kategóriák száma, sum(p) == 1)
ks.test(g1, g2)                               # kétminta KS; normalitásra NE használj becsült átlaggal KS-t -> Shapiro/Jarque-Bera!
shapiro.test(df$y)                            # normalitás próba (n <= 5000; nagy mintán: tseries::jarque.bera.test(na.omit(df$y)))
wilcox.test(y ~ csoport2, data = df)          # Mann-Whitney homogenitás (2 csoport)
kruskal.test(y ~ csoport, data = df)          # Kruskal-Wallis (>2 csoport)

# --- 4. Kapcsolatvizsgálatok: asszociáció, vegyes/ANOVA, korrelációk, regresszió, útelemzés ---
tab <- table(df$csoport, df$kateg)
chi <- chisq.test(tab, correct = FALSE)       # asszociáció (ha min(chi$expected) < 5 -> fisher.test(tab))
m_aov <- aov(y ~ factor(csoport), data = df); summary(m_aov); TukeyHSD(m_aov) # eltérő szórásnál: oneway.test(y ~ factor(csoport), data = df)

cor.test(df$x1, df$y, method = "pearson")     # Pearson korreláció
df_cc <- drop_na(df, x1, y, z); pcor.test(df_cc$x1, df_cc$y, df_cc$z) # Parciális korreláció
cor.test(df$x1, df$y, method = "spearman")    # Rangkorreláció (vagy "kendall")
m <- lm(y ~ x1 + x2, data = df); summary(m)   # Lineáris regresszió

# Útelemzés (Path analysis: X -> M -> Y közvetlen és közvetett hatás)
sem_mod <- "m ~ a * x1 \n y ~ c * x1 + b * m \n kozvetett := a * b \n teljes := c + (a * b)"
summary(sem(sem_mod, data = df), standardized = TRUE)

# --- 5. Hatásméretek: Cohen-d, Cramér-V, Eta-négyzet & Vegyes kapcsolat (H) ---
cramer_v <- sqrt(chi$statistic / (sum(tab) * (min(dim(tab)) - 1)))
eta_sq   <- summary(m_aov)[[1]][1, "Sum Sq"] / sum(summary(m_aov)[[1]][, "Sum Sq"])
H_vegyes <- sqrt(eta_sq)                      # Szórásarány-mutató (vegyes kapcsolat)
g1 <- na.omit(df$y[df$csoport2 == "A"]); g2 <- na.omit(df$y[df$csoport2 == "B"])
cohen_d <- (mean(g1) - mean(g2)) / sqrt(((length(g1)-1)*var(g1) + (length(g2)-1)*var(g2)) / (length(g1)+length(g2)-2))

# --- 6. Robusztusságvizsgálat ---
m_rob <- MASS::rlm(y ~ x1 + x2, data = df)
m_sub <- lm(y ~ x1 + x2, data = filter(df, megye != "Budapest"))
