# Területi súlymátrixok (Queen, Rook, KNN, d_max inverz), Moran's I robusztusság, 999 perm LISA (FDR), Gi* & Moran-szórásdiagram

library(tidyverse)
library(sf)
library(spdep)
source("00_setup/00_stilus.R")

# Térkép beolvasása (beépített .rds vagy geojson) + EOV (EPSG:23700) vetület a méterben pontos távolságokhoz!
terkep_sf <- readRDS("00_setup/geo_rds/hun_megyek.rds") %>% mutate(k = clean_hun_name(clean_name)) %>%
  left_join(mutate(df, k = clean_hun_name(terulet_valtozo)), by = "k") %>% st_as_sf() %>% st_transform(23700) %>% filter(!is.na(valtozonev))
# Szigetek (0 szomszédos egységek) kiszűrése, és súlymátrixok építése (d_max dnearneigh-vel!)
nb_q <- poly2nb(terkep_sf, queen = TRUE); terkep_sf <- terkep_sf[card(nb_q) > 0, ]
nb_q <- poly2nb(terkep_sf, queen = TRUE); w_queen <- nb2listw(nb_q, style = "W")
w_rook <- nb2listw(poly2nb(terkep_sf, queen = FALSE), style = "W", zero.policy = TRUE)
koord  <- st_coordinates(st_centroid(st_geometry(terkep_sf)))
w_knn5 <- nb2listw(knn2nb(knearneigh(koord, k = 5)), style = "W")
d_max  <- max(unlist(nbdists(knn2nb(knearneigh(koord, k = 1)), koord))) * 1.5
nb_dst <- dnearneigh(koord, d1 = 0, d2 = d_max)
w_inv  <- nb2listw(nb_dst, glist = lapply(nbdists(nb_dst, koord), \(d) 1 / pmax(d, 1)), style = "W", zero.policy = TRUE)

# 1. Globális Moran's I több súlymátrixon + 999 permutációs teszt (+ OLS reziduális Moran-próba)
imap_dfr(list(Queen = w_queen, Rook = w_rook, KNN5 = w_knn5, IDW = w_inv), ~ {
  r <- moran.test(terkep_sf$valtozonev, listw = .x, zero.policy = TRUE)
  tibble(Matrix = .y, Moran_I = r$estimate[1], Z = r$statistic, p = r$p.value)
})
moran_res <- moran.test(terkep_sf$valtozonev, listw = w_queen)
moran.mc(terkep_sf$valtozonev, listw = w_queen, nsim = 999)
# OLS reziduumok térbeli autokorrelációja: lm.morantest(lm(cel_valtozo ~ x1 + x2, terkep_sf), listw = w_queen)

# 2. 999 permutációs LISA (FDR korrekcióval!) + Getis-Ord Gi* (|Gi*| > 1,96)
set.seed(123)
lisa_perm <- localmoran_perm(terkep_sf$valtozonev, listw = w_queen, nsim = 999)
z_std     <- as.numeric(scale(terkep_sf$valtozonev))
gi_z      <- as.numeric(localG(terkep_sf$valtozonev, nb2listw(include.self(nb_q), style = "B")))

terkep_sf <- terkep_sf %>% mutate(
  z_std = z_std, wz_std = lag.listw(w_queen, z_std),
  lisa_I = lisa_perm[, "Ii"], lisa_p = lisa_perm[, "Pr(z != E(Ii)) Sim"], lisa_p_fdr = p.adjust(lisa_p, "fdr"),
  lisa_tipus = if_else(lisa_p < 0.05, as.character(attr(lisa_perm, "quadr")$mean), "Nem szignifikáns", missing = "Nem szignifikáns"),
  gi_z = gi_z, gi_kat = case_when(gi_z > 1.96 ~ "Forró gócpont", gi_z < -1.96 ~ "Hideg gócpont", TRUE ~ "Nem szignifikáns")
)
count(st_drop_geometry(terkep_sf), lisa_tipus)

# 3. Ábrák: Moran-szórásdiagram, LISA klasztertérkép & Gi* gócpont-térkép
lisa_szinek <- c("High-High" = szin_fo, "Low-Low" = "#4A3728", "High-Low" = szin_masodik, "Low-High" = "#D49B7E", "Nem szignifikáns" = "#EDE9E2")
ggplot(terkep_sf, aes(x = z_std, y = wz_std, color = lisa_tipus)) +
  geom_hline(yintercept = 0, linetype = "dashed") + geom_vline(xintercept = 0, linetype = "dashed") +
  geom_point(size = 2.6, alpha = 0.85) + geom_smooth(aes(group = 1), method = "lm", se = FALSE, color = szin_szoveg) +
  scale_color_manual(values = lisa_szinek) +
  labs(title = "Moran-szórásdiagram", subtitle = paste0("Moran's I = ", formaz_hu(moran_res$estimate[1], 3)), x = "z", y = "Wz", color = NULL)
ggsave("output/01_moran_szorasdiagram.png", width = 8, height = 5.6, dpi = 300, bg = szin_hatter)

ggplot(terkep_sf) + geom_sf(aes(fill = lisa_tipus), color = szin_hatter, linewidth = 0.2) + scale_fill_manual(values = lisa_szinek) +
  theme_void(base_size = 13) + theme(plot.background = element_rect(fill = szin_hatter, color = NA), legend.position = "bottom") +
  labs(title = "LISA klasztertérkép (999 permutáció, p < 0,05)", fill = NULL)
ggsave("output/01_lisa_terkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

ggplot(terkep_sf) + geom_sf(aes(fill = gi_kat), color = szin_hatter, linewidth = 0.2) +
  scale_fill_manual(values = c("Forró gócpont" = szin_fo, "Hideg gócpont" = "#4A3728", "Nem szignifikáns" = "#EDE9E2")) +
  theme_void(base_size = 13) + theme(plot.background = element_rect(fill = szin_hatter, color = NA), legend.position = "bottom") +
  labs(title = "Getis–Ord Gi* gócpont-térkép (|Gi*| > 1,96)", fill = NULL)
ggsave("output/01_gi_hotspot_terkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
