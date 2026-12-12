# ==============================================================================
# 06_teruleti_terokonometria/01_sulyok_moran_hotspot.R - Súlymátrixok, Moran's I, LISA, Gi*
# ==============================================================================
library(sf); library(spdep); library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")
sf_use_s2(FALSE)

geo <- readRDS("00_setup/geo_rds/hun_megyek.rds")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
pts <- st_coordinates(st_centroid(geo))
df <- data.frame(megye = geo$megye_nev, y = 40 + (19.5 - pts[, 1]) * 4 + rnorm(20, 0, 2.5))
map_df <- join_geo(geo, df, "megye")

# 1. Térbeli súlymátrixok (Queen, Rook, KNN, Inverz távolság)
nb_q   <- poly2nb(map_df, queen = TRUE)
nb_r   <- poly2nb(map_df, queen = FALSE)
nb_knn <- knn2nb(knearneigh(pts, k = 4))
inv_d  <- lapply(nbdists(nb_q, pts), function(d) 1 / pmax(d, 0.01))

lw_q   <- nb2listw(nb_q, style = "W", zero.policy = TRUE)
lw_r   <- nb2listw(nb_r, style = "W", zero.policy = TRUE)
lw_knn <- nb2listw(nb_knn, style = "W")
lw_idw <- nb2listw(nb_q, glist = inv_d, style = "W", zero.policy = TRUE)

# 2. Globális Moran's I összehasonlítása
cat("Moran's I (Queen):", round(moran.test(map_df$y, lw_q, zero.policy = TRUE)$estimate[1], 3),
    "| (KNN4):", round(moran.test(map_df$y, lw_knn)$estimate[1], 3),
    "| (IDW):", round(moran.test(map_df$y, lw_idw, zero.policy = TRUE)$estimate[1], 3), "\n")

# 3. Hotspot-elemzés I: LISA (Local Moran's I)
lisa <- localmoran(map_df$y, lw_q, zero.policy = TRUE)
yz <- as.numeric(scale(map_df$y)); lz <- lag.listw(lw_q, yz, zero.policy = TRUE)
sig <- lisa[, ncol(lisa)] < 0.05
map_df$lisa <- case_when(
  sig & yz > 0 & lz > 0 ~ "High-High", sig & yz < 0 & lz < 0 ~ "Low-Low",
  sig & yz > 0 & lz < 0 ~ "High-Low",  sig & yz < 0 & lz > 0 ~ "Low-High", TRUE ~ "Nem szign."
)
p_lisa <- ggplot(map_df) + geom_sf(aes(fill = lisa), color = SW_COLORS["bg"]) +
  scale_fill_manual(values = c("High-High" = unname(SW_COLORS["navy"]), "Low-Low" = unname(SW_COLORS["terracotta"]),
                               "High-Low" = unname(SW_COLORS["amber"]), "Low-High" = unname(SW_COLORS["plum"]),
                               "Nem szign." = unname(SW_COLORS["neutral"])), name = "LISA") +
  theme_statwars_map() + labs(title = "LISA Hotspot / Coldspot térkép")
save_plot(p_lisa, "ter_lisa_hotspot.png", "map")

# 4. Hotspot-elemzés II: Getis-Ord Gi* (önmagával együtt: include.self)
lw_star <- nb2listw(include.self(nb_q), style = "W", zero.policy = TRUE)
map_df$gi_star <- as.numeric(localG(map_df$y, lw_star, zero.policy = TRUE))
p_gi <- ggplot(map_df) + geom_sf(aes(fill = gi_star), color = SW_COLORS["bg"]) +
  scale_fill_sw_div(midpoint = 0, name = "Gi* Z-score") + theme_statwars_map() +
  labs(title = "Getis-Ord Gi* Hotspot térkép (|Z| > 1,96 szignifikáns)")
save_plot(p_gi, "ter_getis_ord_gi.png", "map")
