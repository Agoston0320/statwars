# ==============================================================================
# 04_okonometria/04b_panel_modellek.R - Panel FE, RE, TWFE & Hausman-teszt
# ==============================================================================
library(dplyr); library(fixest); library(car)

# --- Demo panel adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- expand.grid(id = 1:30, ev = 2016:2024) |> arrange(id, ev) |>
  mutate(u_i = rep(rnorm(30, 0, 5), each = 9),
         x1 = 0.6 * u_i + rnorm(n(), 20, 3), # x1 korrelál u_i-vel -> FE szükséges!
         x2 = rnorm(n(), 50, 10),
         y  = 10 + u_i + 1.5 * x1 - 0.4 * x2 + 0.5 * (ev - 2016) + rnorm(n(), 0, 2))

# 1. Fix hatású (FE) és Two-Way Fixed Effects (TWFE) klaszterezett SE-vel
m_fe   <- feols(y ~ x1 + x2 | id, data = df, cluster = ~id)
m_twfe <- feols(y ~ x1 + x2 | id + ev, data = df, cluster = ~id)
print(etable(m_fe, m_twfe))

# 2. Véletlen hatású modell (RE - Swamy-Arora kvázi-demeaning; plm alternatíva: plm(..., model = "random"))
s_e2 <- sum(resid(m_fe)^2) / (nrow(df) - 30 - 2)
m_be <- lm(y ~ x1 + x2, data = df |> group_by(id) |> summarise(across(c(y, x1, x2), mean)))
T_len <- 9; s_u2 <- max(0, sum(resid(m_be)^2) / (30 - 3) - s_e2 / T_len)
theta <- 1 - sqrt(s_e2 / (s_e2 + T_len * s_u2))
df_re <- df |> group_by(id) |> mutate(across(c(y, x1, x2), ~ .x - theta * mean(.x))) |> ungroup()
m_re <- lm(y ~ x1 + x2, data = df_re)
cat("RE becslés (theta =", round(theta, 3), "):\n"); print(round(coef(m_re)[-1], 3))

# 3. Hausman-teszt: Mundlak-féle klaszter-robusztus teszt (H0: RE konzisztens vs. FE kell!)
df_mund <- df |> group_by(id) |> mutate(x1_bar = mean(x1), x2_bar = mean(x2)) |> ungroup()
m_mund  <- feols(y ~ x1 + x2 + x1_bar + x2_bar, data = df_mund, cluster = ~id)
print(linearHypothesis(m_mund, c("x1_bar = 0", "x2_bar = 0")))
