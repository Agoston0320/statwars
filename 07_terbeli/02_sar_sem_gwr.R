# Térökonometria: LM tesztek (4 db), VIF, SAR (lagsarlm + impacts), SEM (errorsarlm), LogLik & GWR (CV Gaussian / bisquare)

library(tidyverse)
library(sf)
library(spdep)
library(spatialreg)
library(car)
library(GWmodel)
source("00_setup/00_stilus.R")

# Beépített magyar .rds (vagy terkep.geojson) -> EOV (23700) + közös drop_na + szigetek kizárása
terkep_sf <- readRDS("00_setup/geo_rds/hun_jarasok.rds") %>% mutate(k = clean_hun_name(clean_name)) %>%
  left_join(mutate(df, k = clean_hun_name(terulet_valtozo)), by = "k") %>% st_as_sf() %>% st_transform(23700) %>%
  drop_na(cel_valtozo, x1, x2)
nb_q <- poly2nb(terkep_sf, queen = TRUE); terkep_sf <- terkep_sf[card(nb_q) > 0, ]
w_queen <- nb2listw(poly2nb(terkep_sf, queen = TRUE), style = "W")

# 1. OLS diagnosztika (VIF + 4 LM teszt: előbb alap LMerr/LMlag, ha mindkettő szignifikáns -> RLMerr/RLMlag!)
ols_mod <- lm(cel_valtozo ~ x1 + x2, data = terkep_sf)
vif(ols_mod); lm.morantest(ols_mod, listw = w_queen)
lm.RStests(ols_mod, listw = w_queen, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"))

# 2. SAR, SEM, modell-összehasonlító táblázat & SAR direkt/indirekt (spillover) hatások + oszlopdiagram
sar_mod <- lagsarlm(cel_valtozo ~ x1 + x2, data = terkep_sf, listw = w_queen)
sem_mod <- errorsarlm(cel_valtozo ~ x1 + x2, data = terkep_sf, listw = w_queen)
summary(sar_mod); summary(sem_mod)

tibble(Modell = c("OLS", "SAR (ML)", "SEM (ML)"),
       LogLik = c(as.numeric(logLik(ols_mod)), as.numeric(logLik(sar_mod)), as.numeric(logLik(sem_mod))),
       AIC = c(AIC(ols_mod), AIC(sar_mod), AIC(sem_mod)), Teri_param = c(NA, sar_mod$rho, sem_mod$lambda))

imp_res <- impacts(sar_mod, listw = w_queen, R = 300); summary(imp_res, zstats = TRUE, short = TRUE)
hatas_df <- tibble(valtozo = names(coef(sar_mod))[-1], Direkt = imp_res$res$direct, Indirekt = imp_res$res$indirect,
                   Teljes = imp_res$res$total, Indirekt_arany = Indirekt / Teljes)
hatas_df %>% pivot_longer(c(Direkt, Indirekt), names_to = "Tipus", values_to = "Hatas") %>%
  ggplot(aes(x = valtozo, y = Hatas, fill = Tipus)) + geom_col() +
  scale_fill_manual(values = c("Direkt" = szin_fo, "Indirekt" = szin_masodik)) +
  labs(title = "SAR: direkt és indirekt (átgyűrűző) hatások", x = NULL, y = "Hatás", fill = NULL)
ggsave("output/02_sar_hatasfelbontas.png", width = 9, height = 5.4, dpi = 300, bg = szin_hatter)

# 3. GWR (CV + fix Gaussian alapértelmezés PDF 07b szerint; egyenetlen sűrűségnél: approach="AICc", kernel="bisquare", adaptive=TRUE)
terkep_sp <- as(terkep_sf, "Spatial")
bw_opt    <- bw.gwr(cel_valtozo ~ x1 + x2, data = terkep_sp, approach = "CV", kernel = "gaussian", adaptive = FALSE)
gwr_mod   <- gwr.basic(cel_valtozo ~ x1 + x2, data = terkep_sp, bw = bw_opt, kernel = "gaussian", adaptive = FALSE)
gwr.collin.diagno(cel_valtozo ~ x1 + x2, data = terkep_sp, bw = bw_opt, kernel = "gaussian", adaptive = FALSE)
c(bw = bw_opt, R2 = gwr_mod$GW.diagnostic$gw.R2, R2_adj = gwr_mod$GW.diagnostic$gwR2.adj)
quantile(gwr_mod$SDF$x1, c(0, 0.5, 1), na.rm = TRUE); summary(gwr_mod$SDF$Local_R2) # > 0,90 túltanulás-ellenőrzés!

ggplot(mutate(terkep_sf, helyi_beta = gwr_mod$SDF$x1)) +
  geom_sf(aes(fill = helyi_beta), color = szin_hatter, linewidth = 0.2) +
  scale_fill_gradient2(low = "#4A3728", mid = "#EDE9E2", high = szin_fo, midpoint = 0, labels = label_number(decimal.mark = ",")) +
  theme_void(base_size = 13) + theme(plot.background = element_rect(fill = szin_hatter, color = NA), legend.position = "bottom") +
  labs(title = "GWR: x1 helyi hatásának térképe", subtitle = paste0("CV Gaussian fix sávszélesség = ", formaz_hu(bw_opt, 1)), fill = "Helyi béta")
ggsave("output/02_gwr_helyi_beta.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
