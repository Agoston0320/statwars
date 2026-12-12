# ==============================================================================
# 04_panel_causal_inequality/02_inequality_convergence.R
# KSH STAT WARS UNI 2026 - Egyenlőtlenség (Gini, Lorenz, Theil, HHI) & Konvergencia
# ==============================================================================
# Mikor használd? Területi különbségek, piaci koncentráció vagy felzárkózás
#   vizsgálatánál! Minden mutató tiszta alap-R + ggplot2 (0 extra csomag-kockázat!).
#   - Gini + Lorenz-görbe
#   - Theil-index felbontás: Térségek KÖZÖTTI vs. Térségeken BELÜLI egyenlőtlenség
#   - HHI (Herfindahl-Hirschman koncentrációs index)
#   - Béta- és Szigma-konvergencia (zárul vagy nyílik a területi olló?)
# Mit ad ki? abrak/lorenz_gini.png, abrak/theil_felbontas.png,
#   abrak/konvergencia_beta_szigma.png
# Csomagigény: dplyr, ggplot2, ggrepel (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "ggplot2", "ggrepel"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
ID_COL     <- "jaras"
GROUP_COL  <- "regio"       # Nagyobb területi egység a Theil within/between bontáshoz
TIME_COL   <- "ev"
VAL_COL    <- "egy_fore_jovedelem"
SAVE_DIR   <- "abrak"
# ==============================================================================

# 1. Tiszta alap-R Gini & Lorenz számító ---------------------------------------
calc_gini <- function(x) {
  x <- sort(x[is.finite(x) & x >= 0])
  n <- length(x)
  if (n == 0 || sum(x) == 0) return(NA_real_)
  (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
}

build_lorenz_df <- function(x) {
  x <- sort(x[is.finite(x) & x >= 0])
  n <- length(x)
  data.frame(
    cum_pop   = c(0, seq_len(n) / n),
    cum_share = c(0, cumsum(x) / sum(x))
  )
}

# 2. Theil-T index pontos additív felbontása (Between + Within) ----------------
theil_decompose <- function(df, val_col, group_col) {
  d <- df[!is.na(df[[val_col]]) & df[[val_col]] > 0 & !is.na(df[[group_col]]), ]
  y <- d[[val_col]]
  g <- as.character(d[[group_col]])
  N <- length(y)
  Y <- sum(y)
  mu <- mean(y)

  T_tot <- sum((y / Y) * log(y / mu))
  T_bet <- 0
  T_wit <- 0
  for (grp in unique(g)) {
    yg <- y[g == grp]
    Ng <- length(yg)
    Yg <- sum(yg)
    mug <- mean(yg)
    T_bet <- T_bet + (Yg / Y) * log((Yg / Y) / (Ng / N))
    T_wit <- T_wit + (Yg / Y) * sum((yg / Yg) * log(yg / mug))
  }

  list(
    total       = T_tot,
    between     = T_bet,
    within      = T_wit,
    between_pct = 100 * T_bet / T_tot,
    within_pct  = 100 * T_wit / T_tot
  )
}

# 3. HHI (Herfindahl-Hirschman koncentrációs index) ----------------------------
calc_hhi <- function(x) {
  x <- x[is.finite(x) & x > 0]
  s <- x / sum(x)
  hhi_01 <- sum(s^2)
  list(hhi_01 = hhi_01, hhi_10000 = hhi_01 * 10000, n_eff = 1 / hhi_01)
}

# === 4. DEMO ADATOK & FUTTATÁS ================================================
if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  evek <- 2015:2024
  n_u  <- 60
  regiok <- rep(c("K\u00f6z\u00e9p-Mo.", "Nyugat-Dun\u00e1nt\u00fal", "\u00c9szak-Magyarorsz\u00e1g", "Alf\u00f6ld"), each = 15)
  base_lvl <- c(rep(420, 15), rep(340, 15), rep(230, 15), rep(250, 15)) + rnorm(n_u, 0, 35)
  df_list <- lapply(seq_len(n_u), function(i) {
    # Enyhe béta-konvergencia: alacsonyabb bázis -> kicsit gyorsabb növekedés
    g_rate <- 0.055 - 0.025 * (log(base_lvl[i]) - mean(log(base_lvl))) + rnorm(1, 0, 0.006)
    vals <- base_lvl[i] * exp(g_rate * (evek - 2015) + rnorm(length(evek), 0, 0.018))
    data.frame(jaras = paste0("Jaras_", i), regio = regiok[i], ev = evek, egy_fore_jovedelem = vals)
  })
  df <- dplyr::bind_rows(df_list)
}

last_yr  <- max(df[[TIME_COL]], na.rm = TRUE)
first_yr <- min(df[[TIME_COL]], na.rm = TRUE)
df_last  <- df[df[[TIME_COL]] == last_yr, ]

# Gini, Lorenz, HHI, Theil az utolsó évre
gini_val <- calc_gini(df_last[[VAL_COL]])
hhi_res  <- calc_hhi(df_last[[VAL_COL]])
theil    <- theil_decompose(df_last, VAL_COL, GROUP_COL)

cat("\n=== 1. EGYENLŐTLENSÉG & KONCENTRÁCIÓ (", last_yr, ") ===\n", sep = "")
cat(sprintf("Gini-együttható = %.4f\n", gini_val))
cat(sprintf("HHI (0-1) = %.4f | HHI (0-10000) = %.1f | Effektív egységszám = %.1f\n",
            hhi_res$hhi_01, hhi_res$hhi_10000, hhi_res$n_eff))
cat(sprintf("Theil-T összes = %.5f | Csoportok KÖZÖTTI = %.1f%% | Csoportokon BELÜLI = %.1f%%\n",
            theil$total, theil$between_pct, theil$within_pct))

# Ábra 1: Lorenz-görbe
lor_df <- build_lorenz_df(df_last[[VAL_COL]])
p_lor <- ggplot(lor_df, aes(x = cum_pop * 100, y = cum_share * 100)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = SW_COLORS["taupe"], linewidth = 0.9) +
  geom_ribbon(aes(ymin = cum_share * 100, ymax = cum_pop * 100), fill = SW_COLORS["navy"], alpha = 0.16) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.4) +
  theme_statwars(base_size = 13) +
  labs(
    title = sprintf("Lorenz-g\u00f6rbe \u00e9s Gini-egy\u00fctthat\u00f3 (%d)", last_yr),
    subtitle = sprintf("Gini = %.3f | HHI = %.1f (10 000-es sk\u00e1l\u00e1n)", gini_val, hhi_res$hhi_10000),
    x = "Egys\u00e9gek kumul\u00e1lt ar\u00e1nya (%)",
    y = paste(VAL_COL, "kumul\u00e1lt r\u00e9szesed\u00e9se (%)")
  )
save_plot(p_lor, "lorenz_gini.png", layout = "square", dir = SAVE_DIR)

# Ábra 2: Theil within/between felbontás
theil_df <- data.frame(
  tipus = factor(c("Csoportok k\u00f6z\u00f6tti\n(Between)", "Csoportokon bel\u00fcli\n(Within)"),
                 levels = c("Csoportok k\u00f6z\u00f6tti\n(Between)", "Csoportokon bel\u00fcli\n(Within)")),
  arany = c(theil$between_pct, theil$within_pct)
)
p_theil <- ggplot(theil_df, aes(x = "Teljes egyenl\u0151tlens\u00e9g (100%)", y = arany, fill = tipus)) +
  geom_col(width = 0.45) +
  geom_text(aes(label = sprintf("%s\n(%.1f%%)", tipus, arany)),
            position = position_stack(vjust = 0.5), color = "white", fontface = "bold", size = 4.2) +
  coord_flip() +
  scale_fill_manual(values = c("Csoportok k\u00f6z\u00f6tti\n(Between)" = unname(SW_COLORS["navy"]),
                               "Csoportokon bel\u00fcli\n(Within)" = unname(SW_COLORS["terracotta"])),
                    guide = "none") +
  theme_statwars(base_size = 13) +
  labs(
    title = sprintf("Theil-index felbont\u00e1sa: %s szinten", GROUP_COL),
    subtitle = sprintf("Teljes Theil-T = %.4f | %s bel\u00fcli vs. k\u00f6z\u00f6tti egyenl\u0151tlens\u00e9g ar\u00e1nya",
                       theil$total, GROUP_COL),
    x = NULL, y = "R\u00e9szesed\u00e9s a teljes egyenl\u0151tlens\u00e9gb\u0151l (%)"
  )
save_plot(p_theil, "theil_felbontas.png", layout = "wide", dir = SAVE_DIR)

# === 5. BÉTA- ÉS SZIGMA-KONVERGENCIA ===========================================
n_years <- last_yr - first_yr
if (n_years > 0) {
  d_start <- df[df[[TIME_COL]] == first_yr, c(ID_COL, GROUP_COL, VAL_COL)]
  d_end   <- df[df[[TIME_COL]] == last_yr, c(ID_COL, VAL_COL)]
  names(d_start)[3] <- "y_start"
  names(d_end)[2]   <- "y_end"

  conv_df <- dplyr::inner_join(d_start, d_end, by = ID_COL) %>%
    dplyr::mutate(
      ln_start   = log(y_start),
      cagr_ann   = (log(y_end) - log(y_start)) / n_years * 100
    )

  m_beta <- stats::lm(cagr_ann ~ ln_start, data = conv_df)
  beta_slope <- stats::coef(m_beta)["ln_start"]
  beta_p     <- summary(m_beta)$coefficients["ln_start", "Pr(>|t|)"]

  sigma_df <- df %>%
    dplyr::group_by(.data[[TIME_COL]]) %>%
    dplyr::summarise(
      sd_log = stats::sd(log(.data[[VAL_COL]]), na.rm = TRUE),
      cv_pct = 100 * stats::sd(.data[[VAL_COL]], na.rm = TRUE) / mean(.data[[VAL_COL]], na.rm = TRUE),
      .groups = "drop"
    )

  cat(sprintf("\n=== 2. KONVERGENCIA (%d -> %d) ===\n", first_yr, last_yr))
  cat(sprintf("Béta-konvergencia meredekség = %.3f (p = %.4g) %s\n",
              beta_slope, beta_p, ifelse(beta_slope < 0 & beta_p < 0.05, "(SZIGNIFIKÁNS FELZÁRKÓZÁS!)", "(Nincs szign. felzárkózás)")))
  cat(sprintf("Szigma-konvergencia: SD(log y) %d = %.3f -> %d = %.3f\n",
              first_yr, sigma_df$sd_log[1], last_yr, sigma_df$sd_log[nrow(sigma_df)]))

  p_beta <- ggplot(conv_df, aes(x = y_start, y = cagr_ann)) +
    geom_point(aes(color = .data[[GROUP_COL]]), size = 3, alpha = 0.85) +
    geom_smooth(method = "lm", se = TRUE, color = SW_COLORS["ink"], fill = SW_COLORS["taupe"], alpha = 0.2) +
    scale_x_log10() +
    scale_color_sw(name = GROUP_COL) +
    theme_statwars(base_size = 13) +
    labs(
      title = sprintf("\u03b2-konvergencia (%d\u2013%d): Z\u00e1r\u00f3dik vagy ny\u00edlik az oll\u00f3?", first_yr, last_yr),
      subtitle = sprintf("Meredeks\u00e9g = %.2f (p = %.4g) | Negat\u00edv lejt\u0151 = a szeg\u00e9nyebbek gyorsabban n\u0151nek",
                         beta_slope, beta_p),
      x = sprintf("Kezdeti szint (%d, log sk\u00e1la)", first_yr),
      y = "\u00c9ves\u00edtett \u00e1tlagos n\u00f6veked\u00e9s (%/\u00e9v)"
    )
  save_plot(p_beta, "konvergencia_beta_szigma.png", layout = "wide", dir = SAVE_DIR)
}
