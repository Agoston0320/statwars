# ==============================================================================
# 04_okonometria/03_valoszinusegi_modellek.R - LPM, Logit, Probit & Kalibráció
# ==============================================================================
library(tidyverse); library(lmtest); library(sandwich); library(marginaleffects)
# ADAT: 1 sor = 1 megfigyelés; y_01 kötelezően numerikus 0/1 (1 = cél esemény)!

# --- 1. LPM, Logit, Probit + Átlagos marginális hatások (AME) ---
m_lpm    <- lm(y_01 ~ x1 + x2, data = df)
coeftest(m_lpm, vcov. = vcovHC(m_lpm, type = "HC3"))

m_logit  <- glm(y_01 ~ x1 + x2, data = df, family = binomial(link = "logit"))
m_probit <- glm(y_01 ~ x1 + x2, data = df, family = binomial(link = "probit"))
avg_slopes(m_logit)                                            # AME százalékpontban
avg_slopes(m_probit)

# --- 2. Illeszkedési és kalibrációs mutatók ---
# out-of-sample kiértékeléshez: p <- predict(m_logit, newdata = test, type = "response"); y <- test$y_01
y <- m_logit$y; p <- pmin(pmax(fitted(m_logit), 1e-15), 1 - 1e-15)
summary(m_lpm)$r.squared                                       # R2 (LPM)
1 - m_logit$deviance / m_logit$null.deviance                   # McFadden Pseudo R2
mean((y - p)^2)                                                # Brier-score
-mean(y * log(p) + (1 - y) * log(1 - p))                       # Log-loss
mean((p >= 0.5) == y)                                          # PCP (hasonlítsd: max(mean(y), 1 - mean(y)))

# --- 3. Kalibrációs görbe ---
tibble(y = y, p = p, bin = ntile(p, 10)) |>
  summarise(pred = mean(p), teny = mean(y), .by = bin) |>
  ggplot(aes(pred, teny)) + geom_abline(linetype = "dashed") + geom_line() + geom_point()
