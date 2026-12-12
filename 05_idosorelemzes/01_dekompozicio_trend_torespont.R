# ==============================================================================
# 05_idosorelemzes/01_dekompozicio_trend_torespont.R - Dekompozíció, X-13, ráták, törések
# ==============================================================================
library(tidyverse); library(zoo); library(seasonal); library(strucchange)

y_ts <- ts(df$ertek, start = c(2018, 1), frequency = 12)       # havi = 12, negyedéves = 4

# --- 1. Idősor-dekompozíció (additív vs. multiplikatív) & szezonális indexek ---
dec_add <- decompose(y_ts, type = "additive"); plot(dec_add)
dec_mul <- decompose(y_ts, type = "multiplicative"); dec_mul$figure # szezonális indexek
stl(y_ts, s.window = "periodic", robust = TRUE)                # robusztus LOESS bontás

# --- 2. Simítás, Holt-Winters & X-13ARIMA-SEATS / TRAMO-SEATS ---
df <- df |> mutate(ma_12 = rollmean(ertek, k = 12, fill = NA)) # mozgóátlag
HoltWinters(y_ts)                                              # exponenciális simítás
m_x13 <- seas(y_ts); df$sa <- as.numeric(final(m_x13))         # X-13ARIMA-SEATS szezonális igazítás

# --- 3. Növekedési ráták (YoY, MoM, QoQ) & bázishatás ---
df <- df |> arrange(datum) |> mutate(
  mom_pct = (ertek / lag(ertek, 1)  - 1) * 100,                # havi változás
  qoq_pct = (ertek / lag(ertek, 3)  - 1) * 100,                # negyedéves változás
  yoy_pct = (ertek / lag(ertek, 12) - 1) * 100                 # éves változás (bázishatás!)
)

# --- 4. Trendillesztés (lineáris, exponenciális, logaritmikus, polinomiális) ---
df <- df |> mutate(t_idx = row_number())
lm(ertek ~ t_idx, df); lm(log(ertek) ~ t_idx, df); lm(ertek ~ log(t_idx), df); lm(ertek ~ poly(t_idx, 2), df)

# --- 5. Strukturális törések (Chow-teszt, Bai-Perron-teszt) ---
sctest(ertek ~ t_idx, data = df, type = "Chow", point = 50)    # Chow-teszt adott pontra
breakpoints(ertek ~ t_idx, data = df)                          # Bai-Perron (több ismeretlen törés)
