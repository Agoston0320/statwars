# ==============================================================================
# 04_okonometria/04_oksagi_es_panel_modellek.R - Rubin, PSM, IV, RDD, DiD, Synth, Panel FE/RE
# ==============================================================================
library(plm); library(tidyverse); library(MatchIt); library(AER); library(rdrobust); library(fixest) # plm a tidyverse ELŐTT!

# --- 1. Rubin potenciális kimenetek, CIA & Propensity Score Matching (PSM) ---
# ADAT: drop_na() kötelező (matchit NA-ra elszáll!), kezelt numerikus 0/1.
df_psm <- df |> drop_na(y, kezelt, x1, x2)
m_psm <- matchit(kezelt ~ x1 + x2, data = df_psm, method = "nearest", ratio = 1)
summary(m_psm)
m_att <- lm(y ~ kezelt + x1 + x2, data = match.data(m_psm), weights = weights) # ATT becslés
lmtest::coeftest(m_att, vcov. = sandwich::vcovCL(m_att, cluster = ~subclass))

# --- 2. IV / 2SLS (eszközváltozós becslés) ---
summary(ivreg(y ~ endog_x + x2 | instrumentum + x2, data = df), diagnostics = TRUE)
m_iv <- feols(y ~ x2 | 0 | endog_x ~ instrumentum, data = df) # fixest 2SLS
fitstat(m_iv, "ivf")                                           # első fázis F-stat (> 10 jó)

# --- 3. Regressziós diszkontinuitás (RDD) ---
summary(rdrobust(df$y, df$futovalt, c = kuszob))               # sharp RDD (fuzzy-hoz: fuzzy = df$kezelt)
m_rdd <- lm(y ~ I(futovalt >= kuszob) * I(futovalt - kuszob), data = filter(df, abs(futovalt - kuszob) <= sav))
lmtest::coeftest(m_rdd, vcov. = sandwich::vcovHC(m_rdd, type = "HC3"))

# --- 4. DiD & Eseményvizsgálat (Event Study) ---
# ADAT: long panel (1 sor = id x ev); kezelt = 0/1 (időben állandó), utana = 0/1, rel_ev = ev - beav_ev (kontrollnál NE legyen NA, pl. -1!).
feols(y ~ i(utana, kezelt, ref = 0) + x1 | id + ev, data = df, cluster = ~id)
m_es <- feols(y ~ i(rel_ev, kezelt, ref = -1) + x1 | id + ev, data = df, cluster = ~id)
iplot(m_es, main = "Event Study (t < 0: parallel trends)")

# --- 5. Szintetikus kontroll (tidysynth / Synth alap séma) ---
# tidysynth::synthetic_control(df, outcome = y, unit = id, time = ev, i_unit = "Kezelt", i_time = 2021) |>
#   generate_predictor(time_window = 2015:2020, y_atlag = mean(y)) |>
#   generate_weights(optimization_window = 2015:2020) |> generate_control() |> plot_trends()

# --- 6. Panelmodellek: FE, RE, Hausman-teszt & Two-Way Fixed Effects (TWFE) ---
# ADAT: long panel (1 sor = id x ev, NINCS duplikált id-ev pár!).
m_fe   <- plm(y ~ x1 + x2, data = df, index = c("id", "ev"), model = "within")
m_re   <- plm(y ~ x1 + x2, data = df, index = c("id", "ev"), model = "random")
phtest(m_fe, m_re)                                             # Hausman-teszt (p < 0.05 -> FE!)
phtest(m_fe, m_re, vcov = vcovHC)                              # klaszterezett robusztus Hausman
feols(y ~ x1 + x2 | id + ev, data = df, cluster = ~id)         # TWFE klaszterezett SE-vel
