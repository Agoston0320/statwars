# Többváltozós idősorok: ADF/KPSS, VAR stabilitás & páronkénti Granger, IRF + FEVD, Engle-Granger (-3.34), Johansen & VECM

library(vars)      # vars (MASS és zoo függőségekkel) a tidyverse ELŐTT!
library(tidyverse)
library(urca)
library(car)
source("00_setup/00_stilus.R")

adat_mat  <- df %>% arrange(datum_valtozo) %>% dplyr::select(y1, y2, y3) %>% drop_na()
adat_diff <- adat_mat %>% mutate(across(everything(), ~ . - dplyr::lag(.))) %>% drop_na()

# 0. Előzetes integrációs rend ellenőrzése (szinten I(1), differencián I(0))
map_dfr(names(adat_mat), ~ tibble(
  Valtozo = .x,
  ADF_lvl = ur.df(adat_mat[[.x]], "trend", selectlags = "AIC")@teststat[1], KPSS_lvl = ur.kpss(adat_mat[[.x]], "tau")@teststat,
  ADF_dif = ur.df(diff(adat_mat[[.x]]), "drift", selectlags = "AIC")@teststat[1], KPSS_dif = ur.kpss(diff(adat_mat[[.x]]), "mu")@teststat
))

# 1. Stacionárius VAR: lagszám-választás, kísérőmátrix-stabilitás (MaxMod < 1), fehérzaj-próba, páronkénti Granger & FEVD + IRF
lag_sel <- VARselect(adat_diff, lag.max = 6, type = "const"); print(lag_sel$criteria)
p_opt   <- max(1, as.numeric(lag_sel$selection["SC(n)"]))
var_mod <- VAR(adat_diff, p = p_opt, type = "const")
c(MaxMod_lt1 = max(roots(var_mod, modulus = TRUE)))
serial.test(var_mod, lags.pt = 12, type = "PT.asymptotic"); summary(var_mod)

# Páronkénti irányított Granger-okság (minden párra!)
expand_grid(ok = names(adat_diff), cel = names(adat_diff)) %>% filter(ok != cel) %>%
  pmap_dfr(\(ok, cel) { lh <- linearHypothesis(var_mod$varresult[[cel]], paste0(ok, ".l", 1:p_opt)); tibble(Irany = paste(ok, "->", cel), F_stat = lh$F[2], p = lh$`Pr(>F)`[2]) })

# Cholesky reziduális korreláció (> 0.3 esetén sorrendcsere ellenőrzendő!), FEVD & bootstrap IRF (runs = 300)
round(summary(var_mod)$corres, 3)
irf_res  <- irf(var_mod, impulse = "y1", response = c("y2", "y3"), n.ahead = 12, boot = TRUE, runs = 300)
fevd_res <- fevd(var_mod, n.ahead = 12)
map_dfr(c("y2", "y3"), ~ tibble(Horizont = 0:12, Valasz = .x, IRF = as.numeric(irf_res$irf$y1[, .x]),
                                lo = as.numeric(irf_res$Lower$y1[, .x]), hi = as.numeric(irf_res$Upper$y1[, .x]))) %>%
  ggplot(aes(x = Horizont, y = IRF)) + geom_hline(yintercept = 0, linetype = "dashed") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = szin_fo, alpha = 0.25) + geom_line(color = szin_fo, linewidth = 1) +
  facet_wrap(~ Valasz, scales = "free_y") + labs(title = "Cholesky IRF (+1 SD y1 sokk, 95% CI)", x = "Horizont", y = "Válasz")
ggsave("output/04_var_irf.png", width = 10, height = 5, dpi = 300, bg = szin_hatter)

# 2. Engle-Granger (konstans nélküli ur.df a reziduumon, MacKinnon 5% = -3.34!), Johansen (szinten K_opt!) & VECM + felezési idő
eg_ols <- lm(y1 ~ y2, data = adat_mat); eg_adf <- ur.df(residuals(eg_ols), type = "none", selectlags = "AIC")
c(EG_R2 = summary(eg_ols)$r.squared, EG_ADF = eg_adf@teststat[1], Kointegralt_5pct = eg_adf@teststat[1] < -3.34)

K_opt    <- max(2, as.numeric(VARselect(adat_mat, lag.max = 6, type = "const")$selection["SC(n)"]))
jo_teszt <- ca.jo(adat_mat, type = "trace", ecdet = "const", K = K_opt); summary(jo_teszt)
vecm_res <- cajorls(jo_teszt, r = 1); print(vecm_res$beta); summary(vecm_res$rlm)
# Felezési idő (-1 < alpha < 0, p < 0.05): log(0.5) / log(1 + alpha)
ect_sor <- as.numeric(as.matrix(cbind(adat_mat, const = 1)) %*% vecm_res$beta[, 1])
tibble(t = seq_along(ect_sor), ECT = ect_sor) %>% ggplot(aes(x = t, y = ECT)) +
  geom_hline(yintercept = 0, linetype = "dashed") + geom_line(color = szin_fo, linewidth = 0.9) +
  labs(title = "Stacionárius egyensúlyi hiba (ECT)", x = "Idő", y = "ECT")
ggsave("output/04_vecm_ect.png", width = 10, height = 5, dpi = 300, bg = szin_hatter)
