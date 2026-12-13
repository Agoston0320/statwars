# Területi súlymátrixok (Queen, Rook, KNN, inverz), Moran's I, LISA és Gi* hotspot térkép

library(tidyverse)
library(sf)
library(spdep)
source("00_setup/00_stilus.R")

terkep_sf <- st_read("terkep.geojson") %>% st_make_valid() %>% st_transform(23700) %>% left_join(df, by = c("terkep_kulcs" = "df_kulcs")) %>% filter(!is.na(valtozonev))
koord     <- st_coordinates(st_centroid(st_geometry(terkep_sf)))

# Súlymátrixok
nb_queen <- poly2nb(terkep_sf, queen = TRUE)
w_queen  <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)
w_rook   <- nb2listw(poly2nb(terkep_sf, queen = FALSE), style = "W", zero.policy = TRUE)
nb_knn5  <- knearneigh(koord, k = 5) %>% knn2nb()
w_knn5   <- nb2listw(nb_knn5, style = "W")
w_inverz <- nb2listw(nb_knn5, glist = lapply(nbdists(nb_knn5, koord), function(d) 1 / d), style = "W")

# Globális Moran's I, LISA és Getis-Ord Gi*
moran_res <- moran.test(terkep_sf$valtozonev, listw = w_queen, zero.policy = TRUE)
moran_res
lisa      <- localmoran(terkep_sf$valtozonev, listw = w_queen, zero.policy = TRUE)
gi_z      <- as.numeric(localG(terkep_sf$valtozonev, listw = nb2listw(include.self(nb_queen), style = "W", zero.policy = TRUE), zero.policy = TRUE))

terkep_sf <- terkep_sf %>%
  mutate(lisa_tipus = if_else(lisa[, 5] < 0.05, as.character(attr(lisa, "quadr")$mean), "Nem szignifikáns"), gi_z = gi_z)

lisa_szinek <- c("High-High" = szin_fo, "Low-Low" = "#4A3728", "High-Low" = szin_masodik, "Low-High" = "#D49B7E", "Nem szignifikáns" = "#EDE9E2")
ggplot(terkep_sf) +
  geom_sf(aes(fill = lisa_tipus), color = szin_hatter, linewidth = 0.2) +
  scale_fill_manual(values = lisa_szinek) +
  theme_void(base_size = 13) +
  theme(plot.background = element_rect(fill = szin_hatter, color = NA), text = element_text(color = szin_szoveg), plot.title = element_text(face = "bold")) +
  labs(title = "LISA klasztertérkép (p < 0,05)", subtitle = paste0("Globális Moran's I = ", formaz_hu(moran_res$estimate[1], 3)), fill = NULL)
ggsave("output/01_lisa_terkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
