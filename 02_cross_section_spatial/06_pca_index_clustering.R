# ==============================================================================
# 02_cross_section_spatial/06_pca_index_clustering.R - Komplex Index (PCA) & Klaszterezés
# ==============================================================================
library(dplyr); library(tidyr); library(ggplot2); library(ggrepel); library(cluster)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 100; lat <- rnorm(n)
df <- data.frame(
  egyseg = paste0("Térség_", 1:n), jovedelem = 450 + 80*lat + rnorm(n, 0, 25),
  digitalis = 30 + 9*lat + rnorm(n, 0, 4), foglalk = 72 + 6*lat + rnorm(n, 0, 3),
  orvos = 5.2 + 0.4*lat + rnorm(n, 0, 0.9), vallalkozas = 60 + 12*lat + rnorm(n, 0, 6)
)
idx_vars <- c("jovedelem", "digitalis", "foglalk", "orvos", "vallalkozas")

# 1. Standardizálás + Cronbach-alfa + PCA (Kaiser: sajátérték >= 1)
X <- scale(df[, idx_vars])
k <- ncol(X)
cronbach <- (k / (k - 1)) * (1 - sum(diag(cov(X))) / sum(cov(X)))
pca <- prcomp(X, center = FALSE, scale. = FALSE)
eigs <- pca$sdev^2; var_pct <- 100 * eigs / sum(eigs)
keep <- max(1L, sum(eigs >= 1))
cat(sprintf("Cronbach-alfa = %.3f | Megtartott PC = %d\n", cronbach, keep))

# Polaritás igazítása + OECD variancia-súlyozott index (1-100)
loads <- pca$rotation[, 1:2]; scores <- pca$x[, 1:2]
for (j in 1:2) if (sum(loads[, j]) < 0) { loads[, j] <- -loads[, j]; scores[, j] <- -scores[, j] }
w <- var_pct[1:keep] / sum(var_pct[1:keep])
raw_idx <- as.numeric(scores[, 1:keep, drop = FALSE] %*% w)
df$komplex_index <- 1 + 99 * (raw_idx - min(raw_idx)) / diff(range(raw_idx))

load_df <- data.frame(PC1 = loads[, 1], PC2 = loads[, 2], nev = rownames(loads))
p_pca <- ggplot(load_df, aes(PC1, PC2)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_segment(aes(x = 0, y = 0, xend = PC1, yend = PC2), arrow = arrow(length = unit(0.25, "cm")), color = SW_COLORS["navy"], linewidth = 1.1) +
  geom_text_repel(aes(x = PC1 * 1.1, y = PC2 * 1.1, label = nev), fontface = "bold") +
  theme_statwars(13) + labs(title = sprintf("PCA Biplot (Cronbach-α = %.2f)", cronbach))
save_plot(p_pca, "pca_biplot.png", "square")

# 2. Optimális klaszterszám (Silhouette) + K-means Profil Hőtérkép
set.seed(2026)
sil <- sapply(2:6, function(kk) mean(silhouette(kmeans(X, kk, nstart = 25)$cluster, dist(X))[, 3]))
cat("Silhouette (K=2..6):", round(sil, 3), "-> Legjobb K =", (2:6)[which.max(sil)], "\n")

km <- kmeans(X, centers = 4, nstart = 50)
df$klaszter <- paste0("K", km$cluster)

p_heat <- as.data.frame(X) |> mutate(klaszter = df$klaszter) |>
  group_by(klaszter) |> summarise(across(everything(), mean)) |>
  pivot_longer(-klaszter, names_to = "valtozo", values_to = "z") |>
  ggplot(aes(valtozo, klaszter, fill = z)) +
  geom_tile(color = SW_COLORS["bg"], linewidth = 0.7) +
  geom_text(aes(label = sprintf("%+.2f", z), color = abs(z) > 0.7), fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = c("FALSE" = unname(SW_COLORS["ink"]), "TRUE" = "white")) +
  scale_fill_sw_div(midpoint = 0, name = "Z-átlag") + theme_statwars(13) +
  theme(panel.grid.major.y = element_blank()) +
  labs(title = "Klaszter profilok (standardizált Z-átlagok)", x = NULL, y = "Klaszter")
save_plot(p_heat, "klaszter_profil_hoterkep.png", "wide")
