# ==============================================================================
# 06_teruleti_terokonometria/02_sar_sem_gwr.R - SLM/SAR, SEM & GWR
# ==============================================================================
library(tidyverse); library(sf); library(spdep); library(spatialreg); library(spgwr)
sf_use_s2(FALSE)
# ADAT: map_df sf objektum (1 sor = 1 poligon); NA-mentesítés MINDEN modellváltozóra (y, x1, x2) a súlymátrix előtt!

map_cc <- map_df |> drop_na(y, x1, x2)
lw_q   <- nb2listw(poly2nb(map_cc, queen = TRUE), style = "W", zero.policy = TRUE)

# --- 1. Térbeli diagnosztika: OLS -> SAR (SLM) vagy SEM? ---
m_ols <- lm(y ~ x1 + x2, data = map_cc)
lm.RStests(m_ols, lw_q, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"), zero.policy = TRUE)

m_sar <- lagsarlm(y ~ x1 + x2, data = map_cc, listw = lw_q, zero.policy = TRUE)   # Spatial Lag (SLM/SAR)
impacts(m_sar, listw = lw_q)                                                      # Direct + Indirect (spillover) = Total!
m_sem <- errorsarlm(y ~ x1 + x2, data = map_cc, listw = lw_q, zero.policy = TRUE) # Spatial Error (SEM)
summary(m_sar); summary(m_sem)

# --- 2. Geographically Weighted Regression (GWR) — sok egység kell (pl. 175 járás, nem 20 megye)! ---
pts   <- st_coordinates(st_centroid(map_cc))
bw    <- gwr.sel(y ~ x1 + x2, data = st_drop_geometry(map_cc), coords = pts, adapt = TRUE, longlat = TRUE)
m_gwr <- gwr(y ~ x1 + x2, data = st_drop_geometry(map_cc), coords = pts, adapt = bw, longlat = TRUE)
map_cc$gwr_b1 <- m_gwr$SDF$x1                                                     # területileg változó béta_1
