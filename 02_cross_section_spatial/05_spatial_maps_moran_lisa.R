# ==============================================================================
# 02_cross_section_spatial/05_spatial_maps_moran_lisa.R
# KSH STAT WARS UNI 2026 - Térképek + Globális Moran's I + LISA Hotspot + SAR/SEM
# ==============================================================================
# Mikor használd? Ha megyei, járási vagy régiós adataid vannak! 5 sorból gyárt
#   publikációs minőségű térképet, majd bizonyítja a térbeli autokorrelációt
#   (Moran's I), feltárja a szignifikáns High-High / Low-Low gócokat (LISA),
#   és összehasonlítja az OLS-t a SAR/SEM térbeli ökonometriai modellekkel.
# Mit ad ki? abrak/terkep_folytonos.png, abrak/terkep_divergens.png,
#   abrak/terkep_lisa_hotspot.png
# Csomagigény: sf, spdep, spatialreg, dplyr, ggplot2
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("sf", "spdep", "spatialreg", "dplyr", "ggplot2"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

sf::sf_use_s2(FALSE)

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
GEO_LEVEL  <- "megye"     # "megye" | "jaras" | "regio_8" | "regio_7"
DROP_BP    <- FALSE       # TRUE ha Budapest nem része a mintának (pl. vidéki járások)
DF_KEY_COL <- "megye"     # Az adatbázisban szereplő területi oszlop neve
Y_VAR      <- "mutato"    # Térképezendő és Moran-tesztelendő mutató
X_VARS     <- c("x1", "x2") # Térbeli regresszióhoz (SAR/SEM) használt X változók
SAVE_DIR   <- "abrak"
# ==============================================================================

geo_file <- switch(GEO_LEVEL,
  megye   = "00_setup/geo_rds/hun_megyek.rds",
  jaras   = "00_setup/geo_rds/hun_jarasok.rds",
  regio_8 = "00_setup/geo_rds/hun_regiok_8.rds",
  regio_7 = "00_setup/geo_rds/hun_regiok_7.rds"
)
geo_sf <- readRDS(geo_file)
if (isTRUE(DROP_BP) && "is_budapest" %in% names(geo_sf)) {
  geo_sf <- dplyr::filter(geo_sf, !is_budapest)
} else if (isTRUE(DROP_BP) && "megye_nev" %in% names(geo_sf)) {
  geo_sf <- dplyr::filter(geo_sf, megye_nev != "Budapest")
}

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  # Szintetikus kelet-nyugati + fővárosi térbeli mintázat megyékre
  coords <- sf::st_coordinates(sf::st_centroid(geo_sf))
  df <- data.frame(
    megye = geo_sf$megye_nev,
    x1    = 20 + (19.5 - coords[, 1]) * 3.5 + rnorm(nrow(geo_sf), 0, 2.5),
    x2    = runif(nrow(geo_sf), 40, 80),
    stringsAsFactors = FALSE
  )
  df$mutato <- 35 + 1.4 * df$x1 + 0.2 * df$x2 + (48 - coords[, 2]) * (-2) + rnorm(nrow(geo_sf), 0, 3)
}

# === 1. TÁBLA ÉS TÉRKÉP ÖSSZEKAPCSOLÁSA ========================================
map_df <- safe_join_geo(geo_sf, df, df_key_col = DF_KEY_COL)
map_ok <- map_df %>% dplyr::filter(!is.na(.data[[Y_VAR]]))

# === 2. TÉRKÉP 1 & 2: FOLYTONOS ÉS MEDIÁN-DIVERGENS ===========================
p_cont <- ggplot(map_df) +
  geom_sf(aes(fill = .data[[Y_VAR]]), color = SW_COLORS["bg"], linewidth = 0.35) +
  scale_fill_gradient(low = "#E6ECF2", high = SW_COLORS["navy"], na.value = SW_COLORS["neutral"],
                      name = Y_VAR) +
  theme_statwars_map(base_size = 13) +
  labs(
    title = paste("Ter\u00fcleti megoszl\u00e1s:", Y_VAR),
    subtitle = "Folytonos sk\u00e1la (s\u00f6t\u00e9tebb k\u00e9k = magasabb \u00e9rt\u00e9k)",
    caption = "Forr\u00e1s: KSH | K\u00e9sz\u00edtve: Statwars R Playbook"
  )
save_plot(p_cont, "terkep_folytonos.png", layout = "map", dir = SAVE_DIR)

med_y <- stats::median(map_ok[[Y_VAR]], na.rm = TRUE)
p_div <- ggplot(map_df) +
  geom_sf(aes(fill = .data[[Y_VAR]]), color = SW_COLORS["ink"], linewidth = 0.22) +
  scale_fill_sw_div(midpoint = med_y, na.value = SW_COLORS["neutral"],
                    name = sprintf("%s\n(Med=%.1f)", Y_VAR, med_y)) +
  theme_statwars_map(base_size = 13) +
  labs(
    title = paste("Relat\u00edv ter\u00fcleti helyzet a medi\u00e1nhoz k\u00e9pest:", Y_VAR),
    subtitle = sprintf("K\u00e9k = orsz\u00e1gos medi\u00e1n (%.1f) felett | Terrakotta = medi\u00e1n alatt", med_y),
    caption = "Forr\u00e1s: KSH | Medi\u00e1n-k\u00f6zpont\u00fa divergens sz\u00ednsk\u00e1la"
  )
save_plot(p_div, "terkep_divergens.png", layout = "map", dir = SAVE_DIR)

# === 3. GLOBÁLIS MORAN'S I ÉS LISA HOTSPOT TÉRKÉP =============================
nb <- spdep::poly2nb(map_ok, queen = TRUE)
lw <- spdep::nb2listw(nb, style = "W", zero.policy = TRUE)

cat("\n=== 1. GLOBÁLIS MORAN'S I (TÉRBELI AUTOKORRELÁCIÓ) ===\n")
moran_res <- spdep::moran.test(map_ok[[Y_VAR]], lw, zero.policy = TRUE)
print(moran_res)

# LISA (Local Moran's I) klaszterek: High-High, Low-Low, High-Low, Low-High
lisa <- spdep::localmoran(map_ok[[Y_VAR]], lw, zero.policy = TRUE)
p_col_idx <- ncol(lisa) # utolsó oszlop jellemzően a Pr(z != E(Ii))
y_z <- as.numeric(scale(map_ok[[Y_VAR]]))
lag_z <- spdep::lag.listw(lw, y_z, zero.policy = TRUE)
p_vals <- lisa[, p_col_idx]

lisa_cat <- rep("Nem szignifik\u00e1ns (p >= 0,05)", nrow(map_ok))
sig <- !is.na(p_vals) & p_vals < 0.05
lisa_cat[sig & y_z > 0 & lag_z > 0] <- "High-High (Fejlett g\u00f3c / Hotspot)"
lisa_cat[sig & y_z < 0 & lag_z < 0] <- "Low-Low (Lemarad\u00f3 g\u00f3c / Coldspot)"
lisa_cat[sig & y_z > 0 & lag_z < 0] <- "High-Low (Kiemelked\u0151 sziget)"
lisa_cat[sig & y_z < 0 & lag_z > 0] <- "Low-High (Lemarad\u00f3 enkl\u00e1v\u00e9)"

map_ok$lisa_klaszter <- factor(
  lisa_cat,
  levels = c(
    "High-High (Fejlett g\u00f3c / Hotspot)",
    "Low-Low (Lemarad\u00f3 g\u00f3c / Coldspot)",
    "High-Low (Kiemelked\u0151 sziget)",
    "Low-High (Lemarad\u00f3 enkl\u00e1v\u00e9)",
    "Nem szignifik\u00e1ns (p >= 0,05)"
  )
)

cat("\n--- LISA Klaszterek eloszlása (p < 0.05) ---\n")
print(table(map_ok$lisa_klaszter))

lisa_pal <- c(
  "High-High (Fejlett g\u00f3c / Hotspot)"   = unname(SW_COLORS["navy"]),
  "Low-Low (Lemarad\u00f3 g\u00f3c / Coldspot)" = unname(SW_COLORS["terracotta"]),
  "High-Low (Kiemelked\u0151 sziget)"         = unname(SW_COLORS["amber"]),
  "Low-High (Lemarad\u00f3 enkl\u00e1v\u00e9)"  = unname(SW_COLORS["plum"]),
  "Nem szignifik\u00e1ns (p >= 0,05)"          = unname(SW_COLORS["neutral"])
)

p_lisa <- ggplot(map_ok) +
  geom_sf(aes(fill = lisa_klaszter), color = SW_COLORS["bg"], linewidth = 0.35) +
  scale_fill_manual(values = lisa_pal, drop = FALSE, name = "LISA klaszter (p < 0,05)") +
  theme_statwars_map(base_size = 13) +
  labs(
    title = paste("LISA t\u00e9rbeli g\u00f3cpontok (Hotspot / Coldspot):", Y_VAR),
    subtitle = sprintf("Glob\u00e1lis Moran's I = %.3f (p = %.4g) | Queen szomsz\u00e9ds\u00e1g",
                       moran_res$estimate[["Moran I statistic"]], moran_res$p.value)
  ) +
  guides(fill = guide_legend(nrow = 2))
save_plot(p_lisa, "terkep_lisa_hotspot.png", layout = "map", dir = SAVE_DIR)

# === 4. TÉRBELI ÖKONOMETRIA: OLS vs. SAR (Spatial Lag) vs. SEM (Spatial Error) ==
if (length(X_VARS) >= 1 && all(X_VARS %in% names(map_ok))) {
  cat("\n=== 2. TÉRBELI REGRESSZIÓ (OLS vs. SAR vs. SEM) ===\n")
  fmla <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + ")))
  m_ols <- stats::lm(fmla, data = map_ok)

  # LM / Rao Score tesztek a megfelelő térbeli specifikáció kiválasztásához
  rs_fn <- if (exists("lm.RStests", where = asNamespace("spdep"), inherits = FALSE)) {
    spdep::lm.RStests
  } else {
    spdep::lm.LMtests
  }
  rs_res <- rs_fn(m_ols, lw, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"), zero.policy = TRUE)
  print(rs_res)

  m_sar <- spatialreg::lagsarlm(fmla, data = map_ok, listw = lw, zero.policy = TRUE)
  m_sem <- spatialreg::errorsarlm(fmla, data = map_ok, listw = lw, zero.policy = TRUE)

  cmp <- data.frame(
    Modell     = c("OLS (T\u00e9rbeli f\u00fcggetlens\u00e9g)", "SAR (Spatial Lag: rho)", "SEM (Spatial Error: lambda)"),
    AIC        = round(c(stats::AIC(m_ols), stats::AIC(m_sar), stats::AIC(m_sem)), 2),
    Moran_Res  = round(c(
      spdep::moran.test(stats::residuals(m_ols), lw, zero.policy = TRUE)$estimate[["Moran I statistic"]],
      spdep::moran.test(stats::residuals(m_sar), lw, zero.policy = TRUE)$estimate[["Moran I statistic"]],
      spdep::moran.test(stats::residuals(m_sem), lw, zero.policy = TRUE)$estimate[["Moran I statistic"]]
    ), 3)
  )
  cat("\n--- Modell-összehasonlítás (kisebb AIC jobb, kisebb |Moran_Res| jobb) ---\n")
  print(cmp)
  cat(sprintf("SAR rho = %.3f | SEM lambda = %.3f\n", m_sar$rho, m_sem$lambda))
}
