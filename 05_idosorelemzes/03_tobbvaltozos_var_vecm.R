# ==============================================================================
# 05_idosorelemzes/03_tobbvaltozos_var_vecm.R - VAR, Granger, IRF, Kointegráció, VECM
# ==============================================================================
library(dplyr); library(ggplot2); library(lmtest); library(sandwich); library(urca)
source("00_setup/00_theme_helpers.R")

# --- Demo kointegrált és dinamikus makró sorok (döntőben cseréld!) ---
set.seed(2026)
T_len <- 100
u1 <- cumsum(rnorm(T_len, 0, 1))
x_lvl <- 20 + u1 + rnorm(T_len, 0, 0.4)
y_lvl <- 10 + 1.5 * x_lvl + arima.sim(list(ar = 0.5), T_len) * 0.8 # Kointegrált (együtt mozog hosszú távon!)
dx <- c(NA, diff(x_lvl)); dy <- c(NA, diff(y_lvl))
df <- data.frame(x_lvl, y_lvl, dx, dy)

# 1. VAR (vektor-autoregresszió, differenciázott sorokon) & Granger-okság
var_d <- data.frame(dy = dy, dx = dx, dy1 = lag(dy, 1), dx1 = lag(dx, 1),
                    dy2 = lag(dy, 2), dx2 = lag(dx, 2)) |> na.omit()
m_var <- lm(cbind(dy, dx) ~ dy1 + dx1 + dy2 + dx2, data = var_d) # vars::VAR(var_d[,1:2], p = 2)
print(coef(m_var))
print(grangertest(dy ~ dx, order = 2, data = df))

# 2. Impulzus-válasz függvény (IRF - Jordà Local Projections, Newey-West SE)
irf_df <- bind_rows(lapply(0:8, function(h) {
  d_h <- data.frame(yh = lead(dy, h), x0 = dx, x1 = lag(dx, 1), y1 = lag(dy, 1)) |> na.omit()
  m <- lm(yh ~ ., d_h); se <- sqrt(NeweyWest(m, lag = max(1, h), prewhite = FALSE)["x0", "x0"])
  b <- coef(m)["x0"]; data.frame(h = h, est = b, lo = b - 1.645 * se, hi = b + 1.645 * se)
}))
p_irf <- ggplot(irf_df, aes(h, est)) + geom_hline(yintercept = 0, linetype = "dashed") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS["terracotta"], alpha = 0.22) +
  geom_line(color = SW_COLORS["terracotta"], linewidth = 1.2) + geom_point(color = SW_COLORS["terracotta"]) +
  theme_statwars(13) + labs(title = "Impulzus-válasz függvény (IRF, 90% CI)", x = "Horizont (h)", y = "Válasz")
save_plot(p_irf, "ts_irf.png", "wide")

# 3. Kointegráció: a) Engle-Granger 2 lépéses teszt, b) Johansen-teszt + VECM
m_eg <- lm(y_lvl ~ x_lvl, df)
cat("Engle-Granger reziduum ADF:\n"); print(summary(ur.df(resid(m_eg), type = "none", selectlags = "AIC"))@teststat)

jo <- ca.jo(df[, c("y_lvl", "x_lvl")], type = "trace", ecdet = "const", K = 2)
print(summary(jo))
vecm <- cajorls(jo, r = 1)                   # VECM (hibajavító taggal!)
cat("VECM együtthatók (hibajavítás + rövid táv):\n"); print(round(coef(vecm$rlm), 3))
