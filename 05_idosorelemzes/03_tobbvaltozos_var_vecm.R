# ==============================================================================
# 05_idosorelemzes/03_tobbvaltozos_var_vecm.R - VAR, Granger, IRF, Kointegráció, VECM
# ==============================================================================
library(tidyverse); library(lmtest); library(sandwich); library(urca)
source("00_setup/00_theme_helpers.R")

# --- Demo kointegrált és dinamikus makró sorok (döntőben cseréld!) ---
set.seed(2026)
T_len <- 100
u1 <- cumsum(rnorm(T_len, 0, 1))
x_lvl <- 20 + u1 + rnorm(T_len, 0, 0.4)
y_lvl <- 10 + 1.5 * x_lvl + as.numeric(arima.sim(list(ar = 0.5), T_len)) * 0.8
df <- tibble(x_lvl, y_lvl, dx = x_lvl - lag(x_lvl), dy = y_lvl - lag(y_lvl))

# 1. VAR (vektor-autoregresszió, differenciázott sorokon) & Granger-okság
var_d <- tibble(dy = df$dy, dx = df$dx, dy1 = lag(df$dy, 1), dx1 = lag(df$dx, 1),
                dy2 = lag(df$dy, 2), dx2 = lag(df$dx, 2)) |> drop_na()
m_var <- lm(cbind(dy, dx) ~ dy1 + dx1 + dy2 + dx2, data = var_d) # vars::VAR(var_d[,1:2], p = 2)
print(coef(m_var))
print(grangertest(dy ~ dx, order = 2, data = df))

# 2. Impulzus-válasz függvény (IRF - Jordà Local Projections, Newey-West SE)
irf_df <- map(0:8, \(h) {
  d_h <- tibble(yh = lead(df$dy, h), x0 = df$dx, x1 = lag(df$dx, 1), y1 = lag(df$dy, 1)) |> drop_na()
  m <- lm(yh ~ ., d_h); se <- sqrt(NeweyWest(m, lag = max(1, h), prewhite = FALSE)["x0", "x0"])
  b <- coef(m)["x0"]; tibble(h = h, est = b, lo = b - 1.645 * se, hi = b + 1.645 * se)
}) |> list_rbind()

p_irf <- ggplot(irf_df, aes(h, est)) + geom_hline(yintercept = 0, linetype = "dashed") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS["terracotta"], alpha = 0.22) +
  geom_line(color = SW_COLORS["terracotta"], linewidth = 1.2) + geom_point(color = SW_COLORS["terracotta"]) +
  theme_statwars(13) + labs(title = "Impulzus-válasz függvény (IRF, 90% CI)", x = "Horizont (h)", y = "Válasz")
save_plot(p_irf, "ts_irf.png", "wide")

# 3. Kointegráció: Engle-Granger 2 lépéses teszt & Johansen-teszt + VECM
m_eg <- lm(y_lvl ~ x_lvl, df)
cat("Engle-Granger reziduum ADF:\n"); print(summary(ur.df(resid(m_eg), type = "none", selectlags = "AIC"))@teststat)

jo <- ca.jo(select(df, y_lvl, x_lvl), type = "trace", ecdet = "const", K = 2)
print(summary(jo))
vecm <- cajorls(jo, r = 1)
cat("VECM együtthatók:\n"); print(round(coef(vecm$rlm), 3))
