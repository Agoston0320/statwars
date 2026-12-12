# ==============================================================================
# 06_teruleti_terokonometria/01_sulyok_moran_hotspot.R - Súlymátrixok, Moran's I, LISA, Gi*
# ==============================================================================
library(tidyverse); library(sf); library(spdep)
source("00_setup/00_theme_helpers.R")
sf_use_s2(FALSE)
# ADAT: 1 sor = 1 területi egység (megye/járás)! Ha panel adatod van, ELŐTTE filter(ev == 2024)!

# --- 1. Térkép betöltése & összekapcsolása az adatokkal ---
geo <- readRDS("00_setup/geo_rds/hun_megyek.rds") |> mutate(k = clean_hun_name(clean_name))
map_df <- df |> mutate(k = clean_hun_name(megye)) |> right_join(geo, by = "k") |> st_as_sf() |> drop_na(y)
# ellenőrizd: nrow(map_df) == nrow(geo) (anti_join(geo, df |> mutate(k = clean_hun_name(megye)), by = "k"))

# --- 2. Térbeli súlymátrixok (Queen, Rook, KNN, Inverz távolság — longlat = TRUE km-ben mér!) ---
pts    <- st_coordinates(st_centroid(map_df))
nb_q   <- poly2nb(map_df, queen = TRUE)                        # Queen (közös határ/csúcspont)
nb_r   <- poly2nb(map_df, queen = FALSE)                       # Rook (csak közös él)
nb_knn <- knn2nb(knearneigh(pts, k = 4, longlat = TRUE))       # k legközelebbi szomszéd
inv_d  <- map(nbdists(nb_q, pts, longlat = TRUE), ~ 1 / pmax(.x, 0.1))

lw_q   <- nb2listw(nb_q, style = "W", zero.policy = TRUE)
lw_idw <- nb2listw(nb_q, glist = inv_d, style = "W", zero.policy = TRUE)

# --- 3. Globális Moran's I & Hotspot-elemzés (LISA / Getis-Ord Gi*) ---
moran.test(map_df$y, lw_q, zero.policy = TRUE)                 # Globális térbeli autokorreláció
lisa <- localmoran(map_df$y, lw_q, zero.policy = TRUE)         # LISA / Local Moran's I
z_y <- as.numeric(scale(map_df$y)); lag_z <- lag.listw(lw_q, z_y, zero.policy = TRUE)
map_df <- map_df |> mutate(
  lisa_p = lisa[, "Pr(z != E(Ii))"],
  lisa_kat = case_when(
    lisa_p >= 0.05      ~ "Nem szign.",
    z_y > 0 & lag_z > 0 ~ "High-High", z_y < 0 & lag_z < 0 ~ "Low-Low",
    z_y > 0 & lag_z < 0 ~ "High-Low",  TRUE ~ "Low-High"
  ) |> factor(levels = c("High-High", "Low-Low", "High-Low", "Low-High", "Nem szign."))
)
gi_z <- localG(map_df$y, nb2listw(include.self(nb_q), style = "B", zero.policy = TRUE)) # > 1.96 Hotspot, < -1.96 Coldspot
