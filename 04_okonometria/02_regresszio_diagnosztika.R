# ==============================================================================
# 04_okonometria/02_regresszio_diagnosztika.R - SE típusok, tesztek, diagnosztika
# ==============================================================================
library(tidyverse); library(car); library(lmtest); library(sandwich); library(boot); library(tseries)
# ADAT: 1 sor = 1 megfigyelés; drop_na() a modellváltozókra (és klaszter_id-re), hogy F-teszt és SE azonos mintán fusson!

df_cc <- df |> drop_na(y, x1, x2, x3, klaszter_id)
m <- lm(y ~ x1 + x2 + x3, data = df_cc)

# --- 1. Standard hibák 4 típusa ---
summary(m)                                                     # homoszkedasztikus (klasszikus)
coeftest(m, vcov. = vcovHC(m, type = "HC3"))                   # heteroszkedasztikus (White HC3)
coeftest(m, vcov. = vcovCL(m, cluster = ~klaszter_id))         # klaszterezett SE
b <- boot(df_cc, \(d, i) coef(lm(y ~ x1 + x2 + x3, d[i, ])), R = 500)
boot.ci(b, type = "perc", index = 2)                           # nemparaméteres bootstrap CI (index = 2 -> x1)

# --- 2. F-teszt, Wald-teszt, globális F-próba & többszörös tesztelés korrekciója ---
summary(m)$fstatistic                                          # globális F-próba
anova(lm(y ~ x1, df_cc), m)                                    # beágyazott F-teszt
linearHypothesis(m, c("x2 = 0", "x3 = 0"), vcov = vcovHC(m, "HC3")) # Wald-teszt

p_nyers <- coeftest(m, vcov. = vcovHC(m, "HC3"))[-1, 4]
p.adjust(p_nyers, method = "bonferroni")                       # Bonferroni-korrekció
p.adjust(p_nyers, method = "BH")                               # Benjamini-Hochberg (FDR)

# --- 3. Regressziós diagnosztika ---
vif(m)                        # multikollinearitás (< 5 jó; faktornál GVIF^(1/(2*Df)) < 2.2)
bptest(m)                     # Breusch-Pagan heteroszkedaszticitás
dwtest(m)                     # Durbin-Watson AR(1) (CSAK időben rendezett arrange(datum) adatra!)
bgtest(m, order = 2)          # Breusch-Godfrey autokorreláció (CSAK időben rendezett adatra!)
resettest(m)                  # Ramsey RESET specifikáció / nemlinearitás
shapiro.test(resid(m))        # Shapiro-Wilk normalitás
jarque.bera.test(resid(m))    # Jarque-Bera normalitás
