# ==============================================================================
# 03_alapstatisztika/01_leiro_koncentracio_index.R - Leíró, koncentráció & indexszámítás
# ==============================================================================
library(tidyverse); library(ineq); library(moments)

# --- 1. Viszonyszámok (megoszlási, dinamikus bázis/lánc, koordinációs, intenzitási) ---
df <- df |> mutate(
  megoszlas_pct = y / sum(y) * 100,
  bazis_index   = y / first(y) * 100,
  lanc_index    = y / lag(y) * 100,
  intenzitas    = ertek / nepesseg * 1000
)
# Koordinációs: mean(df$y[df$csoport == "A"]) / mean(df$y[df$csoport == "B"])

# --- 2. Leíró statisztika, kvantilisek, szóródás & momentumok (ferdeség, csúcsosság) ---
df |> summarise(
  atlag      = mean(y),
  mertani    = exp(mean(log(y))),
  harmonikus = n() / sum(1 / y),
  median     = median(y),
  sd = sd(y), iqr = IQR(y), cv_pct = sd(y) / mean(y) * 100,
  q10 = quantile(y, 0.1), q90 = quantile(y, 0.9),
  ferdeseg   = skewness(y),
  csucsossag = kurtosis(y) - 3
)

# --- 3. Koncentráció: Gini, Lorenz, HHI, S80/S20, Palma, Theil (between + within) ---
Gini(df$y)
plot(Lc(df$y), main = "Lorenz-görbe")
conc(df$y, type = "Herfindahl")              # HHI (0-1); * 10000 a klasszikus skála
ineq(df$y, type = "Theil")                   # Teljes Theil-index

sum(df$y[df$y >= quantile(df$y, 0.8)]) / sum(df$y[df$y <= quantile(df$y, 0.2)]) # S80/S20
sum(df$y[df$y >= quantile(df$y, 0.9)]) / sum(df$y[df$y <= quantile(df$y, 0.4)]) # Palma-ráta

# Theil-index felbontása csoportok közötti (Between) és belüli (Within) részre:
g <- df |> summarise(Ng = n(), Yg = sum(y), mug = mean(y), Tw = sum((y / Yg) * log(y / mug)), .by = csoport)
T_bet <- sum((g$Yg / sum(df$y)) * log((g$Yg / sum(df$y)) / (g$Ng / nrow(df))))
T_wit <- sum((g$Yg / sum(df$y)) * g$Tw)

# --- 4. Standardizálás & Időbeli / területi indexszámítás (Laspeyres, Paasche, Fisher) ---
df <- df |> mutate(z_y = as.numeric(scale(y)))
I_L <- sum(p1 * q0) / sum(p0 * q0); I_P <- sum(p1 * q1) / sum(p0 * q1); I_F <- sqrt(I_L * I_P)
