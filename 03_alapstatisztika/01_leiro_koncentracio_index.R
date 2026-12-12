# ==============================================================================
# 03_alapstatisztika/01_leiro_koncentracio_index.R - Leíró, koncentráció & indexszámítás
# ==============================================================================
library(tidyverse); library(ineq); library(moments)

# --- 1. Viszonyszámok (megoszlási, dinamikus bázis/lánc, koordinációs, intenzitási) ---
# ADAT: időben rendezve (arrange(datum)); több csoportnál/megyénél tedd hozzá: .by = csoport
df <- df |> arrange(datum) |> mutate(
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
  harmonikus = 1 / mean(1 / y[y > 0], na.rm = TRUE),
  median     = median(y, na.rm = TRUE),
  sd = sd(y, na.rm = TRUE), iqr = IQR(y, na.rm = TRUE),
  cv_pct = sd(y, na.rm = TRUE) / mean(y, na.rm = TRUE) * 100,
  q10 = quantile(y, 0.1, na.rm = TRUE), q90 = quantile(y, 0.9, na.rm = TRUE),
  ferdeseg   = skewness(y, na.rm = TRUE),
  csucsossag = kurtosis(y, na.rm = TRUE) - 3
)
df |> count(kateg, sort = TRUE) |> slice(1)       # módusz (leggyakoribb kategória)

# --- 3. Koncentráció: Gini, Lorenz, HHI, S80/S20, Palma, Theil (between + within) ---
# ADAT: egyenlő súlyú egyedi/területi adatok; y > 0 (Theil-hez szigorúan pozitív!).
y_ok <- df$y[!is.na(df$y) & df$y > 0]
Gini(y_ok)
plot(Lc(y_ok), main = "Lorenz-görbe")
conc(y_ok, type = "Herfindahl")                   # HHI (0-1); * 10000 a klasszikus skála
ineq(y_ok, type = "Theil")                        # Teljes Theil-index

q5 <- ntile(y_ok, 5);   sum(y_ok[q5 == 5]) / sum(y_ok[q5 == 1])     # S80/S20
q10 <- ntile(y_ok, 10); sum(y_ok[q10 == 10]) / sum(y_ok[q10 <= 4])  # Palma-ráta

# Theil-index felbontása csoportok közötti (Between) és belüli (Within) részre:
df_t <- df |> filter(!is.na(y), !is.na(csoport), y > 0)
g <- df_t |> summarise(Ng = n(), Yg = sum(y), mug = mean(y), Tw = sum((y / Yg) * log(y / mug)), .by = csoport)
T_bet <- sum((g$Yg / sum(df_t$y)) * log((g$Yg / sum(df_t$y)) / (g$Ng / nrow(df_t))))
T_wit <- sum((g$Yg / sum(df_t$y)) * g$Tw)

# --- 4. Standardizálás (főátlag-felbontás részátlag- és összetétel-hatásra + SMR) ---
# ADAT: 1 sor = 1 részcsoport (pl. ágazat, korcsoport); y0, y1 = részátlag; f0, f1 = létszám/súly
df |> drop_na(y0, y1, f0, f1) |> summarise(
  v0     = weighted.mean(y0, f0),                   # bázis főátlag
  v1     = weighted.mean(y1, f1),                   # tárgyidőszaki főátlag
  v_std  = weighted.mean(y1, f0),                   # standardizált átlag (f0 súllyal)
  V      = v1 / v0,                                 # főátlag-index (V = V_resz * V_ossz)
  V_resz = v_std / v0,                              # részátlag-hatás (tiszta változás)
  V_ossz = v1 / v_std,                              # összetétel-hatás (struktúraváltás)
  d_resz = v_std - v0,                              # additív részátlag-hatás
  d_ossz = v1 - v_std                               # additív összetétel-hatás
)
# Közvetett standardizálás (SMR), ha csak össz-esetszám és csoportlétszám (f) ismert:
# SMR <- tenyleges_esetszam / sum(df$f * df$std_rata, na.rm = TRUE)

# --- 5. Időbeli indexszámítás (érték-, ár- és volumenindexek: Laspeyres, Paasche, Fisher) ---
# ADAT: 1 sor = 1 termék/ágazat; p0, p1 = árak; q0, q1 = mennyiségek (NA-k együtt eldobva!)
df |> drop_na(p0, p1, q0, q1) |> summarise(
  Iv   = sum(p1 * q1) / sum(p0 * q0),               # értékindex (Iv = Ip_L*Iq_P = Ip_P*Iq_L = Ip_F*Iq_F)
  Ip_L = sum(p1 * q0) / sum(p0 * q0),               # Laspeyres árindex
  Ip_P = sum(p1 * q1) / sum(p0 * q1),               # Paasche árindex
  Ip_F = sqrt(Ip_L * Ip_P),                         # Fisher árindex
  Iq_L = sum(q1 * p0) / sum(q0 * p0),               # Laspeyres volumenindex
  Iq_P = sum(q1 * p1) / sum(q0 * p1),               # Paasche volumenindex
  Iq_F = sqrt(Iq_L * Iq_P)                          # Fisher volumenindex
)
# Ha p és q helyett érték (v0, v1) és egyedi árindex (ip = p1/p0) adott:
# Ip_L <- weighted.mean(df$ip, df$v0); Ip_P <- sum(df$v1) / sum(df$v1 / df$ip)

# --- 6. Területi indexszámítás (relatív területi mutató + két térség A/B összetett indexe) ---
# ADAT: egyváltozósnál 1 sor = 1 térség; összetettnél 1 sor = 1 termék (pA, pB, qA, qB)
df <- df |> mutate(teruleti_visz = y / weighted.mean(y, nepesseg, na.rm = TRUE) * 100) # országos átlag = 100%

df |> drop_na(pA, pB, qA, qB) |> summarise(
  Ip_B = sum(pA * qB) / sum(pB * qB),               # B-súlyozású területi árindex
  Ip_A = sum(pA * qA) / sum(pB * qA),               # A-súlyozású területi árindex
  Ip_F = sqrt(Ip_B * Ip_A),                         # Fisher területi árindex (terület-felcserélhető)
  Iq_F = sqrt((sum(qA * pB) / sum(qB * pB)) * (sum(qA * pA) / sum(qB * pA))) # Fisher területi volumenindex
)
