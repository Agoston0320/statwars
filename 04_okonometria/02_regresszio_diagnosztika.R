# ==============================================================================
# 04_okonometria/02_regresszio_diagnosztika.R - SE típusok, tesztek, diagnosztika
# ==============================================================================
library(tidyverse); library(car); library(lmtest); library(sandwich); library(boot); library(tseries)

m <- lm(y ~ x1 + x2 + x3, data = df)

# --- 1. Standard hibák 4 típusa ---
summary(m)                                                     # homoszkedasztikus (klasszikus)
coeftest(m, vcov. = vcovHC(m, type = "HC3"))                   # heteroszkedasztikus (White HC3)
coeftest(m, vcov. = vcovCL(m, cluster = ~klaszter_id))         # klaszterezett SE
boot(df, \(d, i) coef(lm(y ~ x1 + x2 + x3, d[i, ])), R = 500)  # nemparaméteres bootstrap

# --- 2. F-teszt, Wald-teszt, globális F-próba & többszörös tesztelés korrekciója ---
summary(m)$fstatistic                                          # globális F-próba
anova(lm(y ~ x1, df), m)                                       # beágyazott F-teszt
linearHypothesis(m, c("x2 = 0", "x3 = 0"), vcov = vcovHC(m, "HC3")) # Wald-teszt

p_nyers <- coeftest(m, vcov. = vcovHC(m, "HC3"))[-1, 4]
p.adjust(p_nyers, method = "bonferroni")                       # Bonferroni-korrekció
p.adjust(p_nyers, method = "BH")                               # Benjamini-Hochberg (FDR)

# --- 3. Regressziós diagnosztika ---
vif(m)                        # multikollinearitás (< 5 jó)
bptest(m)                     # Breusch-Pagan heteroszkedaszticitás
dwtest(m)                     # Durbin-Watson autokorreláció (AR(1))
bgtest(m, order = 2)          # Breusch-Godfrey magasabb rendű autokorreláció
resettest(m)                  # Ramsey RESET specifikáció / nemlinearitás
shapiro.test(resid(m))        # Shapiro-Wilk normalitás
jarque.bera.test(resid(m))    # Jarque-Bera normalitás
