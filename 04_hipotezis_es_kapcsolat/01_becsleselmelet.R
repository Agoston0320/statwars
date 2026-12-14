# Becsléselmélet (EV = visszatevéses FPC nélkül, FAE = FPC-vel, Rétegzett, Neyman-allokáció, DEFF, variancia CI)

library(tidyverse)
source("00_setup/00_stilus.R")

N <- 10000; alpha <- 0.05; z <- qnorm(1 - alpha / 2)
df_s <- df %>% filter(!is.na(valtozonev))
df_a <- df %>% filter(!is.na(binaris_valtozo))

n <- nrow(df_s); atlag <- mean(df_s$valtozonev); s2 <- var(df_s$valtozonev); se_ev <- sd(df_s$valtozonev) / sqrt(n); tk <- qt(1 - alpha / 2, n - 1)
k <- sum(df_a$binaris_valtozo == 1); n_a <- nrow(df_a); p <- k / n_a
f <- n / N; if (f > 0.05) message("f = ", round(f * 100, 1), "% > 5%: FAE-nél az FPC kötelező!")

# 1. EV (visszatevéses / végtelen sokaság, FPC nélkül!): átlag CI, arány CI, variancia CI (+ bootstrap ferde adatra)
c(ev_atlag = atlag, ev_also = atlag - tk * se_ev, ev_felso = atlag + tk * se_ev)
prop.test(k, n_a, conf.level = 1 - alpha, correct = FALSE)$conf.int
c(var = s2, also = (n - 1) * s2 / qchisq(1 - alpha / 2, n - 1), felso = (n - 1) * s2 / qchisq(alpha / 2, n - 1))
set.seed(42); quantile(replicate(2000, var(sample(df_s$valtozonev, replace = TRUE))), c(alpha / 2, 1 - alpha / 2))

# 2. FAE (visszatevés nélküli véges sokaság, FPC = sqrt(1 - n/N)-nel): átlag, összeg (N*átlag) és arány Wald-CI
se_fae   <- se_ev * sqrt(1 - n / N)
se_fae_p <- sqrt((p * (1 - p) / (n_a - 1)) * (1 - n_a / N))
c(fae_atlag = atlag, fae_also = atlag - tk * se_fae, fae_felso = atlag + tk * se_fae, fae_osszeg = N * atlag)
c(fae_arany = p, fae_p_also = p - z * se_fae_p, fae_p_felso = p + z * se_fae_p)

# 3. Rétegzett minta (külön n_h folytonosra és n_ha binárisra!), 95% CI, DEFF, n_eff és tervezési súly (d_h = N_h/n_h)
ret <- df %>% filter(!is.na(N_reteg)) %>% group_by(reteg_valtozo) %>%
  summarise(N_h = first(N_reteg), n_h = sum(!is.na(valtozonev)), n_ha = sum(!is.na(binaris_valtozo)),
            m_h = mean(valtozonev, na.rm = TRUE), v_h = var(valtozonev, na.rm = TRUE),
            p_h = mean(binaris_valtozo, na.rm = TRUE), .groups = "drop") %>%
  mutate(W_h = N_h / sum(N_h), fpc = 1 - n_h / N_h, fpc_p = 1 - n_ha / N_h)

ret_atlag <- sum(ret$W_h * ret$m_h); ret_se <- sqrt(sum(ret$W_h^2 * (ret$v_h / ret$n_h) * ret$fpc))
ret_arany <- sum(ret$W_h * ret$p_h); ret_se_p <- sqrt(sum(ret$W_h^2 * (ret$p_h * (1 - ret$p_h) / pmax(ret$n_ha - 1, 1)) * ret$fpc_p))
tk_ret <- qt(1 - alpha / 2, sum(ret$n_h) - nrow(ret))
c(ret_atlag = ret_atlag, ci_also = ret_atlag - tk_ret * ret_se, ci_felso = ret_atlag + tk_ret * ret_se,
  ret_arany = ret_arany, ret_se_p = ret_se_p)

var_fae <- (1 - n / N) * (s2 / n); var_prop <- sum(ret$W_h^2 * (1 - n / N) * ret$v_h / pmax(round(n * ret$W_h), 1))
tibble(Eljaras = c("FAE", "Arányos rétegzett", "Rétegzett (minta)"), SE = c(sqrt(var_fae), sqrt(var_prop), ret_se),
       DEFF = c(1, var_prop / var_fae, ret_se^2 / var_fae), n_eff = n / DEFF)

# 4. Arányos és Neyman-allokáció + telített cenzusréteg (n_neym > N_h) túlcsordulás-kezelése
n_cel <- 240
allok <- ret %>% mutate(n_prop = round(n_cel * W_h), n_neym = n_cel * (N_h * sqrt(v_h)) / sum(N_h * sqrt(v_h)),
                        cenzus = n_neym > N_h, n_veg = if_else(cenzus, N_h, NA_real_))
if (any(allok$cenzus)) {
  rem <- n_cel - sum(allok$N_h[allok$cenzus]); ok <- !allok$cenzus
  allok$n_veg[ok] <- round(rem * (allok$N_h[ok] * sqrt(allok$v_h[ok])) / sum(allok$N_h[ok] * sqrt(allok$v_h[ok])))
} else { allok$n_veg <- round(allok$n_neym) }
df_suly_d <- df %>% left_join(ret %>% transmute(reteg_valtozo, d_h = N_h / n_h), by = "reteg_valtozo")
