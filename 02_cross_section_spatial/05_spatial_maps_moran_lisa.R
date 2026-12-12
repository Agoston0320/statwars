# ==============================================================================
# 02_cross_section_spatial/05_spatial_maps_moran_lisa.R - Térkép + Moran + LISA + SAR/SEM
# ==============================================================================
library(sf); library(spdep); library(spatialreg); library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")
sf_use_s2(FALSE)

# 1. Előkészített térkép betöltése (megye: hun_megyek.rds | járás: hun_jarasok.rds)
geo <- readRDS("00_setup/geo_rds/hun_megyek.rds")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
pts <- st_coordinates(st_centroid(geo))
df <- data.frame(megye = geo$megye_nev, x1 = 20 + (19.5 - pts[, 1]) * 3.5 + rnorm(20, 0, 2), x2 = runif(20, 40, 80)) |>
  mutate(mutato = 35 + 1.4 * x1 + 0.2 * x2 + rnorm(20, 0, 3))

map_df <- join_geo(geo, df, "megye")

# 2. Folytonos & medián-központú divergens térkép
p1 <- ggplot(map_df) +
  geom_sf(aes(fill = mutato), color = SW_COLORS["bg"], linewidth = 0.35) +
  scale_fill_gradient(low = "#E6ECF2", high = SW_COLORS["navy"], name = "Mutató") +
  theme_statwars_map() + labs(title = "Területi eloszlás (folytonos skála)")
save_plot(p1, "terkep_folytonos.png", "map")

med <- median(map_df$mutato, na.rm = TRUE)
p2 <- ggplot(map_df) +
  geom_sf(aes(fill = mutato), color = SW_COLORS["ink"], linewidth = 0.25) +
  scale_fill_sw_div(midpoint = med, name = sprintf("Mutató (Med=%.1f)", med)) +
  theme_statwars_map() + labs(title = "Mediánhoz viszonyított területi helyzet")
save_plot(p2, "terkep_divergens.png", "map")

# 3. Globális Moran's I és LISA Hotspot/Coldspot térkép
nb <- poly2nb(map_df, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)
mor <- moran.test(map_df$mutato, lw, zero.policy = TRUE)
cat(sprintf("Globális Moran's I = %.3f (p = %.4g)\n", mor$estimate[1], mor$p.value))

lisa <- localmoran(map_df$mutato, lw, zero.policy = TRUE)
yz <- as.numeric(scale(map_df$mutato)); lz <- lag.listw(lw, yz, zero.policy = TRUE)
sig <- lisa[, ncol(lisa)] < 0.05
map_df$lisa <- case_when(
  sig & yz > 0 & lz > 0 ~ "High-High (Hotspot)",
  sig & yz < 0 & lz < 0 ~ "Low-Low (Coldspot)",
  sig & yz > 0 & lz < 0 ~ "High-Low (Sziget)",
  sig & yz < 0 & lz > 0 ~ "Low-High (Enklávé)",
  TRUE ~ "Nem szignifikáns"
)

p_lisa <- ggplot(map_df) +
  geom_sf(aes(fill = lisa), color = SW_COLORS["bg"], linewidth = 0.35) +
  scale_fill_manual(values = c("High-High (Hotspot)" = unname(SW_COLORS["navy"]),
                               "Low-Low (Coldspot)" = unname(SW_COLORS["terracotta"]),
                               "High-Low (Sziget)" = unname(SW_COLORS["amber"]),
                               "Low-High (Enklávé)" = unname(SW_COLORS["plum"]),
                               "Nem szignifikáns" = unname(SW_COLORS["neutral"])), name = "LISA (p<0,05)") +
  theme_statwars_map() + labs(title = sprintf("LISA gócok (Moran's I = %.3f)", mor$estimate[1]))
save_plot(p_lisa, "terkep_lisa_hotspot.png", "map")

# 4. Térbeli regresszió: OLS vs. SAR vs. SEM
m_ols <- lm(mutato ~ x1 + x2, data = map_df)
print(lm.RStests(m_ols, lw, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"), zero.policy = TRUE))
m_sar <- lagsarlm(mutato ~ x1 + x2, data = map_df, listw = lw, zero.policy = TRUE)
m_sem <- errorsarlm(mutato ~ x1 + x2, data = map_df, listw = lw, zero.policy = TRUE)
print(data.frame(Modell = c("OLS", "SAR", "SEM"), AIC = round(c(AIC(m_ols), AIC(m_sar), AIC(m_sem)), 2)))
