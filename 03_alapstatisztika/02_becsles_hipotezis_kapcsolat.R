# ==============================================================================
# 03_alapstatisztika/02_becsles_hipotezis_kapcsolat.R - Próbák, kapcsolat, útelemzés, hatásméret
# ==============================================================================
library(tidyverse)

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 120
df <- tibble(
  csoport = factor(rep(c("A", "B", "C"), each = 40)),
  kateg   = sample(c("Kicsi", "Nagy"), n, replace = TRUE),
  x = rnorm(n, 20, 5), z = rnorm(n, 50, 10)
) |> mutate(
  m = 0.6 * x + rnorm(n, 0, 2),
  y = 10 + 0.5 * x + 0.8 * m + if_else(csoport == "A", 4, 0) + rnorm(n, 0, 3)
)

# 1. Becsléselmélet (95% CI) & Paraméteres próbák
print(t.test(df$y)$conf.int)
print(prop.test(sum(df$kateg == "Nagy"), nrow(df))$conf.int)
print(t.test(y ~ kateg, data = df))
print(var.test(y ~ kateg, data = df))

# 2. Nemparaméteres próbák: illeszkedés és homogenitás
print(chisq.test(table(df$csoport), p = c(1/3, 1/3, 1/3)))
print(shapiro.test(df$y))
print(wilcox.test(y ~ kateg, data = df))
print(kruskal.test(y ~ csoport, data = df))

# 3. Kapcsolatvizsgálatok: asszociáció, ANOVA, Pearson, parciális & rangkorreláció
tab <- table(df$csoport, df$kateg)
chi <- chisq.test(tab)
cramer_v <- sqrt(chi$statistic / (sum(tab) * (min(dim(tab)) - 1)))

m_aov <- aov(y ~ csoport, data = df); print(summary(m_aov)); print(TukeyHSD(m_aov))
eta_sq <- summary(m_aov)[[1]][1, "Sum Sq"] / sum(summary(m_aov)[[1]][, "Sum Sq"])

r_pearson  <- cor.test(df$x, df$y, method = "pearson")
r_partial  <- cor(resid(lm(x ~ z, df)), resid(lm(y ~ z, df)))
r_spearman <- cor.test(df$x, df$y, method = "spearman", exact = FALSE)

# 4. Hatásméretek: Cohen-d, Cramér-V, Eta-négyzet
g1 <- filter(df, kateg == "Kicsi") |> pull(y)
g2 <- filter(df, kateg == "Nagy")  |> pull(y)
s_pool <- sqrt(((length(g1) - 1) * var(g1) + (length(g2) - 1) * var(g2)) / (length(g1) + length(g2) - 2))
cohen_d <- (mean(g2) - mean(g1)) / s_pool
cat(sprintf("Hatásméret: Cohen-d=%.2f | Cramér-V=%.2f | Eta^2=%.2f | Parciális r=%.2f\n",
            cohen_d, cramer_v, eta_sq, r_partial))

# 5. Útelemzés (Path analysis: X -> M -> Y standardizált közvetlen & közvetett hatás)
dfs <- df |> mutate(across(c(x, m, y), ~ as.numeric(scale(.x))))
a <- coef(lm(m ~ x, dfs))["x"]; b_dir <- coef(lm(y ~ x + m, dfs))
cat(sprintf("Útelemzés: közvetlen=%.3f | közvetett (a*b)=%.3f | teljes=%.3f\n",
            b_dir["x"], a * b_dir["m"], b_dir["x"] + a * b_dir["m"]))

# 6. Robusztusságvizsgálat (OLS vs. robusztus MASS::rlm)
print(rbind(OLS = coef(lm(y ~ x + z, df)), RLM = coef(MASS::rlm(y ~ x + z, df))))
