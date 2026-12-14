# Paraméteres próbák (EV = FPC nélkül, FAE = FPC-vel, t, arány, F/Levene, ANOVA + Tukey/Games-Howell)

library(tidyverse)
library(car)
library(effectsize)
library(rstatix)
source("00_setup/00_stilus.R")

mu0 <- 100; p0 <- 0.50; sigma0 <- 10; N <- 10000
df_s <- df %>% filter(!is.na(valtozonev))
df_a <- df %>% filter(!is.na(binaris_valtozo))

# 1. EV próbák (FPC nélkül: egymintás t, arány korrekció nélkül, variancia Khi2, Welch-t, páros t, F-próba, Levene)
t.test(df_s$valtozonev, mu = mu0)
prop.test(sum(df_a$binaris_valtozo == 1), nrow(df_a), p = p0, correct = FALSE)
chi2 <- (nrow(df_s) - 1) * var(df_s$valtozonev) / sigma0^2
2 * min(pchisq(chi2, nrow(df_s) - 1), 1 - pchisq(chi2, nrow(df_s) - 1))

t.test(valtozonev ~ csoport_2szintu, data = df_s)
hedges_g(valtozonev ~ csoport_2szintu, data = df_s)
t.test(df$elotte, df$utana, paired = TRUE)
var.test(valtozonev ~ csoport_2szintu, data = df_s)

arany_tab <- df_a %>% filter(!is.na(csoport_2szintu)) %>% group_by(csoport_2szintu) %>%
  summarise(k = sum(binaris_valtozo == 1), n = n(), np_ok = k >= 5 & (n - k) >= 5, .groups = "drop")
prop.test(arany_tab$k, arany_tab$n, correct = FALSE)

# 2. ANOVA & homogenitás + post-hoc (Tukey HSD ill. szórásheterogenitásnál Welch-ANOVA + Games-Howell)
df_aov <- df_s %>% filter(!is.na(csoport_valtozo)) %>% mutate(csoport_valtozo = droplevels(as.factor(csoport_valtozo)))
df_aov %>% group_by(csoport_valtozo) %>%
  summarise(n = n(), atlag = mean(valtozonev), sd = sd(valtozonev), se = sd / sqrt(n),
            ci_lo = atlag - qt(0.975, n - 1) * se, ci_hi = atlag + qt(0.975, n - 1) * se, .groups = "drop")
leveneTest(valtozonev ~ csoport_valtozo, data = df_aov, center = median)
mod_aov <- aov(valtozonev ~ csoport_valtozo, data = df_aov); summary(mod_aov)
eta_squared(mod_aov); omega_squared(mod_aov)
TukeyHSD(mod_aov)
oneway.test(valtozonev ~ csoport_valtozo, data = df_aov, var.equal = FALSE)
games_howell_test(df_aov, valtozonev ~ csoport_valtozo)

# 3. FAE próbák (visszatevés nélküli FPC = 1 - n/N korrekcióval!) & Rétegzett próbák
p_fae_t     <- 2 * pt(-abs((mean(df_s$valtozonev) - mu0) / ((sd(df_s$valtozonev) / sqrt(nrow(df_s))) * sqrt(1 - nrow(df_s) / N))), df = nrow(df_s) - 1)
p_fae_arany <- 2 * pnorm(-abs((mean(df_a$binaris_valtozo == 1) - p0) / sqrt((p0 * (1 - p0) / nrow(df_a)) * (1 - nrow(df_a) / N))))
c(p_fae_t = p_fae_t, p_fae_arany = p_fae_arany)

ret <- df %>% filter(!is.na(N_reteg)) %>% group_by(reteg_valtozo) %>%
  summarise(N_h = first(N_reteg), n_h = sum(!is.na(valtozonev)), n_ha = sum(!is.na(binaris_valtozo)),
            m_h = mean(valtozonev, na.rm = TRUE), v_h = var(valtozonev, na.rm = TRUE), p_h = mean(binaris_valtozo, na.rm = TRUE), .groups = "drop") %>%
  mutate(W_h = N_h / sum(N_h), fpc = 1 - n_h / N_h, fpc_p = 1 - n_ha / N_h)
c(
  p_ret_atlag = 2 * pt(-abs((sum(ret$W_h * ret$m_h) - mu0) / sqrt(sum(ret$W_h^2 * (ret$v_h / ret$n_h) * ret$fpc))), df = sum(ret$n_h) - nrow(ret)),
  p_ret_arany = 2 * pnorm(-abs((sum(ret$W_h * ret$p_h) - p0) / sqrt(sum(ret$W_h^2 * (ret$p_h * (1 - ret$p_h) / pmax(ret$n_ha - 1, 1)) * ret$fpc_p))))
)

# 4. Ábrák: 2-csoportos sűrűség + CI, és ANOVA csoportátlagok + jitter
ci_2 <- df_s %>% filter(!is.na(csoport_2szintu)) %>% group_by(csoport_2szintu) %>%
  summarise(atlag = mean(valtozonev), se = sd(valtozonev) / sqrt(n()), ci_lo = atlag - qt(0.975, n() - 1) * se, ci_hi = atlag + qt(0.975, n() - 1) * se, .groups = "drop")
ggplot(filter(df_s, !is.na(csoport_2szintu)), aes(x = valtozonev, fill = csoport_2szintu, color = csoport_2szintu)) +
  geom_density(alpha = 0.25, linewidth = 0.9) + geom_vline(data = ci_2, aes(xintercept = atlag, color = csoport_2szintu), linetype = "dashed") +
  geom_errorbar(data = ci_2, aes(xmin = ci_lo, xmax = ci_hi, y = 0, color = csoport_2szintu), inherit.aes = FALSE, orientation = "y", width = 0) +
  labs(title = "Csoporteloszlások és 95%-os átlag-CI", x = "Érték", y = "Sűrűség", fill = NULL, color = NULL)
ggsave("output/02_csoport_suruseg_ci.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

ggplot(df_aov, aes(x = csoport_valtozo, y = valtozonev)) +
  geom_jitter(width = 0.15, alpha = 0.4, color = szin_taupe) +
  stat_summary(fun.data = mean_cl_normal, geom = "pointrange", color = szin_fo, size = 0.7) +
  labs(title = "Csoportátlagok (95% CI) és egyedi értékek", x = "Csoport", y = "Érték")
ggsave("output/02_anova_csoportatlagok.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
