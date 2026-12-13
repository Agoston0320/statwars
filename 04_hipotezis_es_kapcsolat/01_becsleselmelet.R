# Becsléselmélet (FAE, EV, Rétegzett minta: átlag, arány, variancia, összesen, mintanagyság)

library(tidyverse)
source("00_setup/00_stilus.R")

N <- 10000; alpha <- 0.05; z <- qnorm(1 - alpha / 2)
df_s <- df %>% filter(!is.na(valtozonev))
df_a <- df %>% filter(!is.na(binaris_valtozo))

n <- nrow(df_s); atlag <- mean(df_s$valtozonev); s2 <- var(df_s$valtozonev); se <- sd(df_s$valtozonev) / sqrt(n); tk <- qt(1 - alpha / 2, n - 1)
k <- sum(df_a$binaris_valtozo == 1); n_a <- nrow(df_a); p <- k / n_a

# FAE: átlag CI, arány Wilson-CI, variancia CI
c(atlag, atlag - tk * se, atlag + tk * se)
prop.test(k, n_a, conf.level = 1 - alpha)$conf.int
c(var = s2, also = (n - 1) * s2 / qchisq(1 - alpha / 2, n - 1), felso = (n - 1) * s2 / qchisq(alpha / 2, n - 1))

# EV (véges N korrekcióval: 1 - n/N): átlag, összeg (N*atlag) és arány
se_ev <- se * sqrt(1 - n / N)
se_ep <- sqrt((p * (1 - p) / (n_a - 1)) * (1 - n_a / N))
c(ev_atlag = atlag, ev_also = atlag - tk * se_ev, ev_felso = atlag + tk * se_ev, ev_osszeg = N * atlag)
c(ev_arany = p, ev_p_also = p - z * se_ep, ev_p_felso = p + z * se_ep)

# Rétegzett minta (N_reteg oszlopból)
ret <- df %>% filter(!is.na(valtozonev), !is.na(N_reteg)) %>% group_by(reteg_valtozo) %>%
  summarise(N_h = first(N_reteg), n_h = n(), m_h = mean(valtozonev), v_h = var(valtozonev), p_h = mean(binaris_valtozo, na.rm = TRUE), .groups = "drop") %>%
  mutate(W_h = N_h / sum(N_h), fpc = 1 - n_h / N_h)

c(
  ret_atlag = sum(ret$W_h * ret$m_h),
  ret_se    = sqrt(sum(ret$W_h^2 * (ret$v_h / ret$n_h) * ret$fpc)),
  ret_arany = sum(ret$W_h * ret$p_h),
  ret_se_p  = sqrt(sum(ret$W_h^2 * (ret$p_h * (1 - ret$p_h) / (ret$n_h - 1)) * ret$fpc))
)
