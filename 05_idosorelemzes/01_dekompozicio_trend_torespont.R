# ==============================================================================
# 05_idosorelemzes/01_dekompozicio_trend_torespont.R - Dekompozíció, X-13, ráták, törések
# ==============================================================================
library(tidyverse); library(zoo); library(seasonal); library(strucchange)
# ADAT: 1 sor = 1 időpont, időben rendezve (arrange(datum)), kihagyott dátum és NA nélkül (NA pótlásra: zoo::na.approx)!

df <- df |> arrange(datum)
y_ts <- ts(df$ertek, start = c(2018, 1), frequency = 12)       # havi = 12, negyedéves = 4

# --- 1. Idősor-dekompozíció (additív vs. multiplikatív) & szezonális indexek ---
dec_add <- decompose(y_ts, type = "additive"); plot(dec_add)
dec_mul <- decompose(y_ts, type = "multiplicative"); dec_mul$figure # szezonális indexek
stl(y_ts, s.window = "periodic", robust = TRUE)                # robusztus LOESS bontás

# --- 2. Simítás, Holt-Winters & X-13ARIMA-SEATS / TRAMO-SEATS ---
df <- df |> mutate(ma_12 = rollmean(ertek, k = 12, fill = NA, align = "right")) # centrált: forecast::ma(y_ts, 12)
HoltWinters(y_ts)                                              # exponenciális simítás
m_x13 <- seas(y_ts); df$sa <- as.numeric(final(m_x13))         # min. 3 teljes év (36 havi / 12 negyedéves) kell NA nélkül!

# --- 3. Növekedési ráták (YoY, MoM, QoQ) & bázishatás ---
# havi adatra: lag 1 = MoM, lag 12 = YoY; negyedéves adatra: lag 1 = QoQ, lag 4 = YoY!
df <- df |> mutate(
  mom_pct = (ertek / lag(ertek, 1)  - 1) * 100,                # havi változás (havi adaton)
  qoq_pct = (ertek / lag(ertek, 3)  - 1) * 100,                # 3 havi változás (negyedéves adaton: lag 1)
  yoy_pct = (ertek / lag(ertek, 12) - 1) * 100                 # éves változás (negyedéves adaton: lag 4; bázishatás!)
)

# --- 4. Trendillesztés (lineáris, exponenciális, logaritmikus, polinomiális) ---
df <- df |> mutate(t_idx = row_number())
lm(ertek ~ t_idx, df); lm(log(ertek) ~ t_idx, df)              # log(ertek)-hez ertek > 0!
lm(ertek ~ log(t_idx), df); lm(ertek ~ poly(t_idx, 2, raw = TRUE), df)

# --- 5. Strukturális törések (Chow-teszt, Bai-Perron-teszt) ---
sctest(ertek ~ t_idx, data = df, type = "Chow", point = 50)    # point = sorszám (pl. which(df$datum == as.Date("2020-03-01")))
breakpoints(ertek ~ t_idx, data = df)                          # Bai-Perron (több ismeretlen törés)
