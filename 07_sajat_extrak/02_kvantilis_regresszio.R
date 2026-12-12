# ==============================================================================
# 07_sajat_extrak/02_kvantilis_regresszio.R - Kvantilis regresszió
# ==============================================================================
library(tidyverse); library(quantreg)

taus <- c(0.10, 0.25, 0.50, 0.75, 0.90)
m_qr <- rq(y ~ x1 + x2, tau = taus, data = df)
summary(m_qr, se = "boot")
plot(summary(m_qr, se = "boot"))
