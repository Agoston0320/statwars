# ==============================================================================
# 05_idosorelemzes/03_tobbvaltozos_var_vecm.R - VAR, Granger, IRF, Kointegráció, VECM
# ==============================================================================
library(vars); library(tidyverse); library(lmtest); library(urca); library(tseries) # vars a tidyverse ELŐTT!

# --- 1. VAR (vektor-autoregresszió, stacionárius / differenciált sorokon) ---
Y_diff <- df |> select(d_y1, d_y2) |> drop_na()
VARselect(Y_diff, lag.max = 8, type = "const")                 # optimális lagszám (AIC/BIC)
m_var <- VAR(Y_diff, p = 2, type = "const")

# --- 2. Granger-okság & Impulzus-válasz függvény (IRF) ---
grangertest(d_y1 ~ d_y2, order = 2, data = Y_diff)
irf_res <- irf(m_var, impulse = "d_y2", response = "d_y1", n.ahead = 12, boot = TRUE)
plot(irf_res)

# --- 3. Kointegráció (Engle-Granger, Johansen) & VECM (szinteken!) ---
m_eg <- lm(y1 ~ y2, data = df)
adf.test(resid(m_eg))                                          # Engle-Granger: stacionárius reziduum?

Y_lvl <- df |> select(y1, y2) |> drop_na()
jo <- ca.jo(Y_lvl, type = "trace", ecdet = "const", K = 2)
summary(jo)                                                    # Johansen-teszt (kointegrációs rang)
vecm <- cajorls(jo, r = 1)                                     # VECM (hibajavító modell)
