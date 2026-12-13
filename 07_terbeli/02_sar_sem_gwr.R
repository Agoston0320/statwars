# Térökonometria: LM tesztek, SAR (lagsarlm + impacts), SEM (errorsarlm) és GWR térkép

library(tidyverse)
library(sf)
library(spdep)
library(spatialreg)
library(GWmodel)
source("00_setup/00_stilus.R")

terkep_sf <- st_read("terkep.geojson") %>% st_make_valid() %>% st_transform(23700) %>% left_join(df, by = c("terkep_kulcs" = "df_kulcs")) %>% drop_na(cel_valtozo, x1, x2)
w_queen   <- nb2listw(poly2nb(terkep_sf, queen = TRUE), style = "W", zero.policy = TRUE)

# OLS, LM modellválasztás, SAR + impacts és SEM
ols_mod <- lm(cel_valtozo ~ x1 + x2, data = terkep_sf)
lm.RStests(ols_mod, listw = w_queen, test = c("RLMlag", "RLMerr"), zero.policy = TRUE)
sar_mod <- lagsarlm(cel_valtozo ~ x1 + x2, data = terkep_sf, listw = w_queen, zero.policy = TRUE)
sem_mod <- errorsarlm(cel_valtozo ~ x1 + x2, data = terkep_sf, listw = w_queen, zero.policy = TRUE)

summary(impacts(sar_mod, listw = w_queen, R = 300), zstats = TRUE, short = TRUE)
AIC(ols_mod, sar_mod, sem_mod)

# GWR (helyi béta térkép)
terkep_sp <- as(terkep_sf, "Spatial")
bw_opt    <- bw.gwr(cel_valtozo ~ x1 + x2, data = terkep_sp, approach = "AICc", kernel = "bisquare", adaptive = TRUE)
gwr_mod   <- gwr.basic(cel_valtozo ~ x1 + x2, data = terkep_sp, bw = bw_opt, kernel = "bisquare", adaptive = TRUE)

ggplot(mutate(terkep_sf, helyi_beta = gwr_mod$SDF$x1)) +
  geom_sf(aes(fill = helyi_beta), color = szin_hatter, linewidth = 0.2) +
  scale_fill_gradient2(low = "#4A3728", mid = "#EDE9E2", high = szin_fo, midpoint = 0, labels = label_number(decimal.mark = ",")) +
  theme_void(base_size = 13) +
  theme(plot.background = element_rect(fill = szin_hatter, color = NA), text = element_text(color = szin_szoveg), plot.title = element_text(face = "bold")) +
  labs(title = "GWR: x1 helyi hatásának térképe", subtitle = paste0("Adaptív sávszélesség: ", bw_opt, " szomszéd"), fill = "Helyi béta")
ggsave("output/02_gwr_helyi_beta.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
