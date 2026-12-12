# ==============================================================================
# 07_sajat_extrak/01_klaszterezes.R - K-means, Hierarchikus (Ward) & Silhouette
# ==============================================================================
library(dplyr); library(tidyr); library(ggplot2); library(cluster)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 80; lat <- rnorm(n)
df <- data.frame(
  egyseg = paste0("Térség_", 1:n), jovedelem = 450 + 80*lat + rnorm(n, 0, 25),
  digitalis = 30 + 9*lat + rnorm(n, 0, 4), foglalk = 72 + 6*lat + rnorm(n, 0, 3)
)
X <- scale(df[, -1])

# 1. Optimális klaszterszám (Silhouette), K-means és Hierarchikus klaszterezés (Ward.D2)
sil <- sapply(2:6, function(k) mean(silhouette(kmeans(X, k, nstart = 25)$cluster, dist(X))[, 3]))
cat("Silhouette (K=2..6):", round(sil, 3), "-> Legjobb K =", (2:6)[which.max(sil)], "\n")

set.seed(2026)
df$klaszter_km   <- paste0("K", kmeans(X, centers = 4, nstart = 50)$cluster)
df$klaszter_ward <- cutree(hclust(dist(X), method = "ward.D2"), k = 4)

# 2. Klaszter profil hőtérkép
p_heat <- as.data.frame(X) |> mutate(k = df$klaszter_km) |>
  group_by(k) |> summarise(across(everything(), mean)) |> pivot_longer(-k) |>
  ggplot(aes(name, k, fill = value)) +
  geom_tile(color = SW_COLORS["bg"], linewidth = 0.7) +
  geom_text(aes(label = sprintf("%+.2f", value), color = abs(value) > 0.7), fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = c("FALSE" = unname(SW_COLORS["ink"]), "TRUE" = "white")) +
  scale_fill_sw_div(midpoint = 0, name = "Z-átlag") + theme_statwars(13) +
  theme(panel.grid.major.y = element_blank()) +
  labs(title = "Klaszter profilok (standardizált Z-átlagok)", x = NULL, y = "Klaszter")
save_plot(p_heat, "extra_klaszter_hoterkep.png", "wide")
