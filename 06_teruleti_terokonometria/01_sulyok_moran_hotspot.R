# ==============================================================================
# 06_teruleti_terokonometria/01_sulyok_moran_hotspot.R - Súlymátrixok, Moran's I, LISA, Gi*
# ==============================================================================
library(tidyverse); library(sf); library(spdep)
source("00_setup/00_theme_helpers.R")
sf_use_s2(FALSE)

# --- 1. Térkép betöltése & összekapcsolása az adatokkal ---
geo <- readRDS("00_setup/geo_rds/hun_megyek.rds") |> mutate(k = clean_hun_name(clean_name))
map_df <- df |> mutate(k = clean_hun_name(megye)) |> right_join(geo, by = "k") |> st_as_sf() |> drop_na(y)

# --- 2. Térbeli súlymátrixok (Queen, Rook, KNN, Inverz távolság) ---
pts    <- st_coordinates(st_centroid(map_df))
nb_q   <- poly2nb(map_df, queen = TRUE)                        # Queen (közös határ/csúcspont)
nb_r   <- poly2nb(map_df, queen = FALSE)                       # Rook (csak közös él)
nb_knn <- knn2nb(knearneigh(pts, k = 4))                       # k legközelebbi szomszéd
inv_d  <- map(nbdists(nb_q, pts), ~ 1 / pmax(.x, 0.01))

lw_q   <- nb2listw(nb_q, style = "W", zero.policy = TRUE)
lw_idw <- nb2listw(nb_q, glist = inv_d, style = "W", zero.policy = TRUE)

# --- 3. Globális Moran's I & Hotspot-elemzés (LISA / Getis-Ord Gi*) ---
moran.test(map_df$y, lw_q, zero.policy = TRUE)                 # Globális térbeli autokorreláció
lisa <- localmoran(map_df$y, lw_q, zero.policy = TRUE)         # LISA / Local Moran's I
gi_z <- localG(map_df$y, nb2listw(include.self(nb_q), style = "W", zero.policy = TRUE)) # Getis-Ord Gi*
