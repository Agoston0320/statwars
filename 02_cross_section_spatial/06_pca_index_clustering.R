# ==============================================================================
# 02_cross_section_spatial/06_pca_index_clustering.R
# KSH STAT WARS UNI 2026 - Komplex Index (PCA + Cronbach) & Klaszterezés (Heatmap)
# ==============================================================================
# Mikor használd?
#   1) Ha több részmutatóból kell egyetlen, jól védhető Komplex Indexet (1-100)
#      alkotni: polaritás-igazítás, Cronbach-alfa, Kaiser (lambda > 1) PCA.
#   2) Ha térségeket / cégeket / ágazatokat akarsz tipizálni -> könyök- és
#      Silhouette-teszt az optimális K-hoz, K-means + Klaszter Profil Hőtérkép!
# Mit ad ki? abrak/pca_biplot.png, abrak/klaszter_silhouette.png,
#   abrak/klaszter_profil_hoterkep.png
# Csomagigény: dplyr, tidyr, ggplot2, cluster (alap R része)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "tidyr", "ggplot2", "cluster"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO    <- TRUE
ID_COL      <- "egyseg"
INDEX_VARS  <- c("jovedelem", "digitalis", "foglalkoztatott", "orvos_ellatas", "vallalkozas")
DESTIM_VARS <- c("munkanélküli") # Ha van olyan nyers változó, ahol kisebb=jobb, előbb invertáld: max - x
K_CLUSTERS  <- 4                 # Végleges klaszterszám (nézd meg előbb a Silhouette ábrát!)
SAVE_DIR    <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  n <- 100
  latens <- rnorm(n)
  df <- data.frame(
    egyseg          = paste0("T\u00e9rs\u00e9g_", 1:n),
    jovedelem       = 450 + 80 * latens + rnorm(n, 0, 25),
    digitalis       = 30 + 9 * latens + rnorm(n, 0, 4),
    foglalkoztatott = 72 + 6 * latens + rnorm(n, 0, 3),
    orvos_ellatas   = 5.2 + 0.4 * latens + rnorm(n, 0, 0.9),
    vallalkozas     = 60 + 12 * latens + rnorm(n, 0, 6)
  )
}

# === 1. KOMPLEX INDEX (CRONBACH-ALFA + KAISER PCA + OECD SÚLYOZÁS) ===========
X_raw <- df %>% dplyr::select(dplyr::all_of(INDEX_VARS))
X_std <- scale(X_raw)

# Cronbach-alfa (belső konzisztencia)
k_vars <- ncol(X_std)
cov_m  <- stats::cov(X_std)
cronbach_alpha <- (k_vars / (k_vars - 1)) * (1 - sum(diag(cov_m)) / sum(cov_m))

pca <- stats::prcomp(X_std, center = FALSE, scale. = FALSE)
eigs <- pca$sdev^2
var_pct <- 100 * eigs / sum(eigs)
keep_k <- max(1L, sum(eigs >= 1)) # Kaiser-kritérium (legalább 1 komponens)

cat("\n=== 1. PCA KOMPLEX INDEX & CRONBACH-ALFA ===\n")
cat(sprintf("Cronbach-alfa = %.3f (0.7+ már jó belső konzisztencia)\n", cronbach_alpha))
print(round(data.frame(Sajatertek = eigs, Var_pct = var_pct, Kum_pct = cumsum(var_pct)), 2))
cat("Kaiser-kritérium szerint megtartott komponensek száma:", keep_k, "\n")

# Polaritás igazítása: az első változóval azonos előjelű legyen a PC1
loads <- pca$rotation[, 1:max(2, keep_k), drop = FALSE]
scores <- pca$x[, 1:max(2, keep_k), drop = FALSE]
for (j in seq_len(ncol(loads))) {
  if (sum(loads[, j]) < 0) {
    loads[, j] <- -loads[, j]
    scores[, j] <- -scores[, j]
  }
}

# OECD variancia-arányos súlyozás a megtartott komponensekre
w_comp <- var_pct[1:keep_k] / sum(var_pct[1:keep_k])
raw_index <- as.numeric(scores[, 1:keep_k, drop = FALSE] %*% w_comp)
df$komplex_index <- 1 + 99 * (raw_index - min(raw_index)) / (max(raw_index) - min(raw_index))

# Biplot / Faktor-töltés ábra
load_df <- as.data.frame(loads[, 1:2, drop = FALSE])
colnames(load_df) <- c("PC1", "PC2")
load_df$Valtozo <- rownames(load_df)

p_pca <- ggplot(load_df, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_segment(aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.28, "cm")), color = SW_COLORS["navy"], linewidth = 1.2) +
  ggrepel::geom_text_repel(aes(x = PC1 * 1.12, y = PC2 * 1.12, label = Valtozo),
                           fontface = "bold", size = 4.2, color = SW_COLORS["ink"]) +
  theme_statwars(base_size = 13) +
  labs(
    title = "PCA Faktor-t\u00f6lt\u00e9sek (Komplex index szerkezete)",
    subtitle = sprintf("PC1 = %.1f%% | PC2 = %.1f%% | Cronbach-\u03b1 = %.3f", var_pct[1], var_pct[2], cronbach_alpha),
    x = sprintf("PC1 (%.1f%%)", var_pct[1]),
    y = sprintf("PC2 (%.1f%%)", var_pct[2])
  )
save_plot(p_pca, "pca_biplot.png", layout = "square", dir = SAVE_DIR)

# === 2. KLASZTEREZÉS: SILHOUETTE OPTIMÁLIS K + PROFIL HŐTÉRKÉP ================
set.seed(2026)
k_grid <- 2:7
sil_avg <- numeric(length(k_grid))
dist_m <- stats::dist(X_std)

for (idx in seq_along(k_grid)) {
  km_tmp <- stats::kmeans(X_std, centers = k_grid[idx], nstart = 25)
  sil_obj <- cluster::silhouette(km_tmp$cluster, dist_m)
  sil_avg[idx] <- mean(sil_obj[, 3])
}

sil_df <- data.frame(K = k_grid, Silhouette = sil_avg)
best_k <- sil_df$K[which.max(sil_df$Silhouette)]
cat("\n=== 2. KLASZTEREZÉS & SILHOUETTE ===\n")
print(sil_df)
cat("Silhouette-alapján optimális klaszterszám K =", best_k, "| Használt K =", K_CLUSTERS, "\n")

p_sil <- ggplot(sil_df, aes(x = K, y = Silhouette)) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.2) +
  geom_point(size = 3.5, color = ifelse(sil_df$K == best_k, SW_COLORS["terracotta"], SW_COLORS["navy"])) +
  theme_statwars(base_size = 13) +
  labs(
    title = "Optim\u00e1lis klasztersz\u00e1m kiv\u00e1laszt\u00e1sa (Silhouette-mutat\u00f3)",
    subtitle = sprintf("Legtiszt\u00e1bb elk\u00fcl\u00f6n\u00fcl\u00e9s: K = %d (magasabb Silhouette jobb)", best_k),
    x = "Klaszterek sz\u00e1ma (K)", y = "\u00c1tlagos Silhouette-sz\u00e9less\u00e9g"
  )
save_plot(p_sil, "klaszter_silhouette.png", layout = "half", dir = SAVE_DIR)

# Végleges K-means futtatása és rendezése átlagos komplex index szerint (K1 = legfejlettebb)
km_final <- stats::kmeans(X_std, centers = K_CLUSTERS, nstart = 50)
df$klaszter_raw <- km_final$cluster
rank_map <- df %>%
  dplyr::group_by(klaszter_raw) %>%
  dplyr::summarise(m_idx = mean(komplex_index), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(m_idx)) %>%
  dplyr::mutate(klaszter = paste0("K", dplyr::row_number()))

df <- df %>%
  dplyr::left_join(rank_map %>% dplyr::select(klaszter_raw, klaszter), by = "klaszter_raw") %>%
  dplyr::select(-klaszter_raw)

# Klaszter profil táblázat (nyers átlagok + Z-értékek hőtérképhez)
prof_raw <- df %>%
  dplyr::group_by(klaszter) %>%
  dplyr::summarise(
    N = dplyr::n(),
    Index_atlag = round(mean(komplex_index), 1),
    dplyr::across(dplyr::all_of(INDEX_VARS), ~ round(mean(.x, na.rm = TRUE), 1)),
    .groups = "drop"
  )
cat("\n--- Klaszter profilok (nyers átlagok) ---\n")
print(prof_raw)

z_df <- as.data.frame(X_std) %>%
  dplyr::mutate(klaszter = df$klaszter) %>%
  dplyr::group_by(klaszter) %>%
  dplyr::summarise(dplyr::across(dplyr::everything(), mean), .groups = "drop") %>%
  tidyr::pivot_longer(-klaszter, names_to = "valtozo", values_to = "z_atlag")

p_heat <- ggplot(z_df, aes(x = valtozo, y = factor(klaszter, levels = rev(sort(unique(klaszter)))), fill = z_atlag)) +
  geom_tile(color = SW_COLORS["bg"], linewidth = 0.8) +
  geom_text(aes(label = sprintf("%+.2f", z_atlag)),
            color = ifelse(abs(z_df$z_atlag) > 0.7, "white", SW_COLORS["ink"]),
            fontface = "bold", size = 4) +
  scale_fill_sw_div(midpoint = 0, name = "Standardiz\u00e1lt elt\u00e9r\u00e9s (Z)") +
  theme_statwars(base_size = 13) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1), panel.grid.major.y = element_blank()) +
  labs(
    title = "Klaszter-profilok h\u0151t\u00e9rk\u00e9pe (Z-score elt\u00e9r\u00e9s az orsz\u00e1gos \u00e1tlagt\u00f3l)",
    subtitle = "K1 = legmagasabb komplex index\u0171 csoport | K\u00e9k = \u00e1tlag felett, Terrakotta = \u00e1tlag alatt",
    x = NULL, y = "Klaszter"
  )
save_plot(p_heat, "klaszter_profil_hoterkep.png", layout = "wide", dir = SAVE_DIR)
