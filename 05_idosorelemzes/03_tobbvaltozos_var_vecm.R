# ==============================================================================
# 05_idosorelemzes/03_tobbvaltozos_var_vecm.R - VAR, Granger, IRF, Kointegráció, VECM
# ==============================================================================
library(vars); library(tidyverse); library(lmtest); library(urca); library(tseries) # vars a tidyverse ELŐTT!
# ADAT: 1 sor = 1 időpont, időben rendezve; VAR/Granger stacionárius (differenciált) sorokon, kointegráció/VECM I(1) szinteken!

# --- 1. VAR (vektor-autoregresszió, stacionárius / differenciált sorokon) ---
Y_diff <- df |> arrange(datum) |> mutate(d_y1 = y1 - lag(y1), d_y2 = y2 - lag(y2)) |> select(d_y1, d_y2) |> drop_na()
VARselect(Y_diff, lag.max = 8, type = "const")                 # optimális lagszám (AIC/BIC)
m_var <- VAR(Y_diff, p = 2, type = "const")
roots(m_var); serial.test(m_var)                               # stabil ha minden gyök < 1; maradék fehérzaj?

# --- 2. Granger-okság & Impulzus-válasz függvény (IRF) ---
grangertest(d_y1 ~ d_y2, order = 2, data = Y_diff)             # H0: d_y2 NEM Granger-oka d_y1-nek; teszteld fordítva is!
irf_res <- irf(m_var, impulse = "d_y2", response = "d_y1", n.ahead = 12, boot = TRUE) # Cholesky sorrend számít (exogénebb elöl)!
plot(irf_res)

# --- 3. Kointegráció (Engle-Granger, Johansen) & VECM (szinteken!) ---
m_eg <- lm(y1 ~ y2, data = df |> drop_na(y1, y2))              # mindkét sor I(1) legyen!
adf.test(resid(m_eg))                                          # Engle-Granger gyors check (pontos teszt: Johansen ca.jo!)

Y_lvl <- df |> arrange(datum) |> select(y1, y2) |> drop_na()
jo <- ca.jo(Y_lvl, type = "trace", ecdet = "const", K = 2)
summary(jo)                                                    # Johansen-teszt (kointegrációs rang)
vecm <- cajorls(jo, r = 1)                                     # VECM (hibajavító modell)
