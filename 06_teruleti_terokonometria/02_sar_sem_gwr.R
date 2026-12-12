# ==============================================================================
# 06_teruleti_terokonometria/02_sar_sem_gwr.R - SLM/SAR, SEM & GWR
# ==============================================================================
library(sf); library(spdep); library(spatialreg); library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")
sf_use_s2(FALSE)

geo <- readRDS("00_setup/geo_rds/hun_megyek.rds")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
pts <- st_coordinates(st_centroid(geo))
df <- data.frame(megye = geo$megye_nev, x1 = runif(20, 10, 40), x2 = runif(20, 30, 80)) |>
  mutate(y = 20 + (1.2 + (20 - pts[, 1]) * 0.15) * x1 + 0.3 * x2 + rnorm(20, 0, 3))
map_df <- join_geo(geo, df, "megye")

nb <- poly2nb(map_df, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

# 1. OLS + Rao-Score (LM) tesztek -> Spatial Lag (SAR) vs. Spatial Error (SEM)
m_ols <- lm(y ~ x1 + x2, data = map_df)
print(lm.RStests(m_ols, lw, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"), zero.policy = TRUE))

m_sar <- lagsarlm(y ~ x1 + x2, data = map_df, listw = lw, zero.policy = TRUE)   # Spatial Lag (SLM/SAR)
m_sem <- errorsarlm(y ~ x1 + x2, data = map_df, listw = lw, zero.policy = TRUE) # Spatial Error (SEM)
print(data.frame(Modell = c("OLS", "SAR/SLM", "SEM"), AIC = round(c(AIC(m_ols), AIC(m_sar), AIC(m_sem)), 2)))

# 2. Geographically Weighted Regression (GWR): területileg változó béta_1 becslése!
dist_km <- matrix(as.numeric(st_distance(st_centroid(map_df))), nrow(map_df)) / 1000
bw_km <- 120 # Gauss-kernel sávszélesség (km)
map_df$gwr_b1 <- sapply(1:nrow(map_df), function(i) {
  w <- exp(-0.5 * (dist_km[i, ] / bw_km)^2)
  coef(lm(y ~ x1 + x2, data = map_df, weights = w))["x1"]
})

p_gwr <- ggplot(map_df) + geom_sf(aes(fill = gwr_b1), color = SW_COLORS["bg"], linewidth = 0.35) +
  scale_fill_gradient(low = "#E6ECF2", high = SW_COLORS["navy"], name = "Helyi β(x1)") +
  theme_statwars_map() + labs(title = "GWR: x1 helyi hatása térségenként (sávszél = 120 km)")
save_plot(p_gwr, "ter_gwr_beta1.png", "map")
