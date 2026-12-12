# ==============================================================================
# 03_alapstatisztika/01_leiro_koncentracio_index.R - Leíró, koncentráció & indexszámítás
# ==============================================================================
library(tidyverse); library(ineq); library(moments)

# --- 1. Viszonyszámok (megoszlási, dinamikus bázis/lánc, koordinációs, intenzitási) ---
df <- df |> mutate(
  megoszlas_pct = y / sum(y, na.rm = TRUE) * 100,
  bazis_index   = y / first(y) * 100,
  lanc_index    = y / lag(y) * 100,
  intenzitas    = ertek / nepesseg * 1000
)
# Koordinációs: mean(df$y[df$csoport == "A"], na.rm = TRUE) / mean(df$y[df$csoport == "B"], na.rm = TRUE)

# --- 2. Leíró statisztika, kvantilisek, szóródás & momentumok (ferdeség, csúcsosság) ---
df |> summarise(
  atlag      = mean(y, na.rm = TRUE),
  mertani    = exp(mean(log(y[y > 0]), na.rm = TRUE)),
  harmonikus = sum(!is.na(y)) / sum(1 / y, na.rm = TRUE),
  median     = median(y, na.rm = TRUE),
  sd = sd(y, na.rm = TRUE), iqr = IQR(y, na.rm = TRUE),
  cv_pct = sd(y, na.rm = TRUE) / mean(y, na.rm = TRUE) * 100,
  q10 = quantile(y, 0.1, na.rm = TRUE), q90 = quantile(y, 0.9, na.rm = TRUE),
  ferdeseg   = skewness(y, na.rm = TRUE),
  csucsossag = kurtosis(y, na.rm = TRUE) - 3
)
df |> count(kateg, sort = TRUE) |> slice(1)       # módusz (leggyakoribb kategória)

# --- 3. Koncentráció: Gini, Lorenz, HHI, S80/S20, Palma, Theil (between + within) ---
y_ok <- na.omit(df$y)
Gini(y_ok)
plot(Lc(y_ok), main = "Lorenz-görbe")
conc(y_ok, type = "Herfindahl")                   # HHI (0-1); * 10000 a klasszikus skála
ineq(y_ok, type = "Theil")                        # Teljes Theil-index

sum(y_ok[y_ok >= quantile(y_ok, 0.8)]) / sum(y_ok[y_ok <= quantile(y_ok, 0.2)]) # S80/S20
sum(y_ok[y_ok >= quantile(y_ok, 0.9)]) / sum(y_ok[y_ok <= quantile(y_ok, 0.4)]) # Palma-ráta

# Theil-index felbontása csoportok közötti (Between) és belüli (Within) részre:
df_t <- df |> drop_na(y, csoport)
g <- df_t |> summarise(Ng = n(), Yg = sum(y), mug = mean(y), Tw = sum((y / Yg) * log(y / mug)), .by = csoport)
T_bet <- sum((g$Yg / sum(df_t$y)) * log((g$Yg / sum(df_t$y)) / (g$Ng / nrow(df_t))))
T_wit <- sum((g$Yg / sum(df_t$y)) * g$Tw)

# --- 4. Standardizálás & Időbeli / területi indexszámítás (Laspeyres, Paasche, Fisher) ---
df <- df |> mutate(z_y = as.numeric(scale(y)), teruleti_index = y / mean(y, na.rm = TRUE) * 100)
sum(std_suly * csoport_rata)                      # Közvetlen standardizálás (összetétel-hatás szűrése)
I_L <- sum(p1 * q0) / sum(p0 * q0); I_P <- sum(p1 * q1) / sum(p0 * q1); I_F <- sqrt(I_L * I_P)
