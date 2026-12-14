# Nemlineáris kapcsolatok: polinom, szakaszos regresszió, természetes szplájn (ns), FWL-binscatter, LOESS & GAM

library(tidyverse)
library(splines)
library(mgcv)
source("00_setup/00_stilus.R")

df_nl <- df %>% drop_na(cel_valtozo, x_valtozo, z1)
c1    <- median(df_nl$x_valtozo) # lehetőleg elméleti/intézményi küszöbérték legyen!

# 1. Lineáris OLS, 2. fokú polinom, szakaszos regresszió, természetes köbös szplájn (ns) & anova F-teszt
mod_lin  <- lm(cel_valtozo ~ x_valtozo + z1, data = df_nl)
mod_poly <- lm(cel_valtozo ~ poly(x_valtozo, 2, raw = TRUE) + z1, data = df_nl)
mod_szak <- lm(cel_valtozo ~ x_valtozo + I(pmax(x_valtozo - c1, 0)) + z1, data = df_nl)
mod_ns   <- lm(cel_valtozo ~ ns(x_valtozo, df = 4) + z1, data = df_nl)
anova(mod_lin, mod_ns)

b_sz <- coef(mod_szak); c(elott = b_sz[["x_valtozo"]], utan = b_sz[["x_valtozo"]] + b_sz[["I(pmax(x_valtozo - c1, 0))"]])
list(Linearis = mod_lin, Polinom_2 = mod_poly, Szakaszos = mod_szak, Szplajn_ns4 = mod_ns) %>%
  imap_dfr(~ tibble(Modell = .y, df_res = df.residual(.x), Adj_R2 = formaz_hu(summary(.x)$adj.r.squared, 4),
                    AIC = formaz_hu(AIC(.x), 1), RMSE = formaz_hu(sqrt(mean(residuals(.x)^2)), 2)))

# 2. FWL-rezidualizált kontrollált binscatter + kombinált görbeábra (OLS + ns + LOESS)
df_fwl <- df_nl %>% mutate(x_fwl = resid(lm(x_valtozo ~ z1, .)) + mean(x_valtozo), y_fwl = resid(lm(cel_valtozo ~ z1, .)) + mean(cel_valtozo))
bin_df <- df_fwl %>% mutate(bin = ntile(x_fwl, 15)) %>% group_by(bin) %>% summarise(x = mean(x_fwl), y = mean(y_fwl), .groups = "drop")

ggplot(df_fwl, aes(x = x_fwl, y = y_fwl)) +
  geom_point(alpha = 0.25, color = szin_taupe, size = 1.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linetype = "dotted", color = szin_szoveg, linewidth = 0.9) +
  geom_smooth(method = "lm", formula = y ~ ns(x, df = 4), se = FALSE, color = szin_masodik, linewidth = 1.1) +
  geom_smooth(method = "loess", span = 0.75, se = FALSE, color = szin_fo, linewidth = 1.1) +
  geom_point(data = bin_df, aes(x = x, y = y), color = szin_fo, size = 3.2) +
  labs(title = "Kontrollált nemlineáris profil (FWL-Binscatter, ns(4), LOESS)", x = "Kontrollált X", y = "Kontrollált célváltozó")
ggsave("output/05_nemlinearis_fwl.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# 3. Többváltozós GAM (k = 10 + faktor) + k.check(), concurvity() & parciális hatásgörbék
df_gam  <- df %>% drop_na(cel_valtozo, x1, x2, kategoria_valtozo)
mod_gam <- gam(cel_valtozo ~ s(x1, k = 10) + s(x2, k = 10) + as.factor(kategoria_valtozo), data = df_gam, method = "REML")
sum_g   <- summary(mod_gam); sum_g
c(Adj_R2 = formaz_hu(sum_g$r.sq, 4), Dev_expl_pct = formaz_hu(sum_g$dev.expl * 100, 1), REML = formaz_hu(mod_gam$gcv.ubre, 2))
k.check(mod_gam)                  # ha edf ~ k' és p < 0.05 -> növeld k-t!
concurvity(mod_gam, full = TRUE)  # > 0.80 kritikus kollinearitás

png("output/05_gam_parcialis.png", width = 10, height = 5.6, units = "in", res = 300, bg = szin_hatter)
par(mfrow = c(1, 2)); plot(mod_gam, residuals = TRUE, seWithMean = TRUE, shade = TRUE, col = szin_fo, lwd = 2); dev.off()
