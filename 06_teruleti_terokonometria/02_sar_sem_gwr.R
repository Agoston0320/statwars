# ==============================================================================
# 06_teruleti_terokonometria/02_sar_sem_gwr.R - SLM/SAR, SEM & GWR
# ==============================================================================
library(tidyverse); library(sf); library(spdep); library(spatialreg); library(spgwr)
sf_use_s2(FALSE)

# --- 1. Térbeli diagnosztika: OLS -> SAR (SLM) vagy SEM? ---
m_ols <- lm(y ~ x1 + x2, data = map_df)
lm.RStests(m_ols, lw_q, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"), zero.policy = TRUE)

m_sar <- lagsarlm(y ~ x1 + x2, data = map_df, listw = lw_q, zero.policy = TRUE)   # Spatial Lag (SLM/SAR)
m_sem <- errorsarlm(y ~ x1 + x2, data = map_df, listw = lw_q, zero.policy = TRUE) # Spatial Error (SEM)
summary(m_sar); summary(m_sem)

# --- 2. Geographically Weighted Regression (GWR) ---
pts <- st_coordinates(st_centroid(map_df))
bw  <- gwr.sel(y ~ x1 + x2, data = st_drop_geometry(map_df), coords = pts, adapt = TRUE)
m_gwr <- gwr(y ~ x1 + x2, data = st_drop_geometry(map_df), coords = pts, adapt = bw)
map_df$gwr_b1 <- m_gwr$SDF$x1                                  # területileg változó béta_1
