# ==============================================================================
# 04_okonometria/03_valoszinusegi_modellek.R - LPM, Logit, Probit & Kalibráció
# ==============================================================================
library(tidyverse); library(lmtest); library(sandwich); library(marginaleffects)

# --- 1. LPM, Logit, Probit + Átlagos marginális hatások (AME) ---
m_lpm    <- lm(y_01 ~ x1 + x2, data = df)
coeftest(m_lpm, vcov. = vcovHC(m_lpm, type = "HC3"))

m_logit  <- glm(y_01 ~ x1 + x2, data = df, family = binomial(link = "logit"))
m_probit <- glm(y_01 ~ x1 + x2, data = df, family = binomial(link = "probit"))
avg_slopes(m_logit)                                            # AME százalékpontban
avg_slopes(m_probit)

# --- 2. Illeszkedési és kalibrációs mutatók ---
p <- fitted(m_logit)
summary(m_lpm)$r.squared                                       # R2 (LPM)
1 - m_logit$deviance / m_logit$null.deviance                   # McFadden Pseudo R2
mean((df$y_01 - p)^2)                                          # Brier-score
-mean(df$y_01 * log(p) + (1 - df$y_01) * log(1 - p))           # Log-loss
mean((p >= 0.5) == df$y_01)                                    # Percent correctly predicted (PCP)

# --- 3. Kalibrációs görbe ---
tibble(y = df$y_01, p = p, bin = ntile(p, 10)) |>
  summarise(pred = mean(p), teny = mean(y), .by = bin) |>
  ggplot(aes(pred, teny)) + geom_abline(linetype = "dashed") + geom_line() + geom_point()
