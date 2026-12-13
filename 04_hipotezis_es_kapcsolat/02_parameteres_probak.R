# Paraméteres hipotézisvizsgálatok (FAE, EV, Rétegzett minta: t, arány, variancia, ANOVA)

library(tidyverse)
library(car)

mu0 <- 100; p0 <- 0.50; sigma0 <- 10; N <- 10000
df_s <- df %>% filter(!is.na(valtozonev))
df_a <- df %>% filter(!is.na(binaris_valtozo))

# FAE próbák (egymintás, Welch-t, párosított t, variancia Khi2, 2-mintás arány, Levene, Welch-ANOVA)
t.test(df_s$valtozonev, mu = mu0)
prop.test(sum(df_a$binaris_valtozo == 1), nrow(df_a), p = p0)
chi2 <- (nrow(df_s) - 1) * var(df_s$valtozonev) / sigma0^2
2 * min(pchisq(chi2, nrow(df_s) - 1), 1 - pchisq(chi2, nrow(df_s) - 1))

t.test(valtozonev ~ csoport_2szintu, data = df_s)
t.test(df$elotte, df$utana, paired = TRUE)
arany_tab <- df_a %>% group_by(csoport_2szintu) %>% summarise(k = sum(binaris_valtozo == 1), n = n(), .groups = "drop")
prop.test(arany_tab$k, arany_tab$n)
leveneTest(valtozonev ~ as.factor(csoport_valtozo), data = df_s)
oneway.test(valtozonev ~ as.factor(csoport_valtozo), data = df_s, var.equal = FALSE)

# EV próbák (FPC-vel)
p_ev_t     <- 2 * pt(-abs((mean(df_s$valtozonev) - mu0) / ((sd(df_s$valtozonev) / sqrt(nrow(df_s))) * sqrt(1 - nrow(df_s) / N))), df = nrow(df_s) - 1)
p_ev_arany <- 2 * pnorm(-abs((mean(df_a$binaris_valtozo == 1) - p0) / sqrt((p0 * (1 - p0) / nrow(df_a)) * (1 - nrow(df_a) / N))))
c(p_ev_t = p_ev_t, p_ev_arany = p_ev_arany)

# Rétegzett próbák
ret <- df %>% filter(!is.na(valtozonev), !is.na(N_reteg)) %>% group_by(reteg_valtozo) %>%
  summarise(N_h = first(N_reteg), n_h = n(), m_h = mean(valtozonev), v_h = var(valtozonev), p_h = mean(binaris_valtozo, na.rm = TRUE), .groups = "drop") %>%
  mutate(W_h = N_h / sum(N_h), fpc = 1 - n_h / N_h)

c(
  p_ret_atlag = 2 * pt(-abs((sum(ret$W_h * ret$m_h) - mu0) / sqrt(sum(ret$W_h^2 * (ret$v_h / ret$n_h) * ret$fpc))), df = sum(ret$n_h) - nrow(ret)),
  p_ret_arany = 2 * pnorm(-abs((sum(ret$W_h * ret$p_h) - p0) / sqrt(sum(ret$W_h^2 * (ret$p_h * (1 - ret$p_h) / (ret$n_h - 1)) * ret$fpc))))
)
