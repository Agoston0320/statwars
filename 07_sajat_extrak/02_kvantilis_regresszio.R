# ==============================================================================
# 07_sajat_extrak/02_kvantilis_regresszio.R - Kvantilis regresszió
# ==============================================================================
library(tidyverse); library(quantreg)
# ADAT: 1 sor = 1 megfigyelés; folytonos y (szélsőértékekre és heterogén hatásokra erős).

set.seed(42)
taus <- c(0.10, 0.25, 0.50, 0.75, 0.90)
m_qr <- rq(y ~ x1 + x2, tau = taus, data = df)
qr_df <- broom::tidy(m_qr, se.type = "boot", conf.int = TRUE)
summary(m_qr, se = "boot")
plot(summary(m_qr, se = "boot"))
