# ==============================================================================
# 01_eda_clean/03_feature_engineering.R
# KSH STAT WARS UNI 2026 - Változó-transzformációk (Feature Engineering)
# ==============================================================================
# Mikor használd? Ha a nyers KSH mutatókból összehasonlítható mutatókat kell
#   képezni: egy főre jutó arányok, reálértékre deflálás, YoY/MoM növekedés,
#   bázis=100 index, CAGR, winsorizálás vagy 1-100 skálázás.
# Csomagigény: dplyr (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr"), install_missing = FALSE)

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO <- TRUE
# ==============================================================================

# 1. Kész újrafelhasználható transzformációs függvények -------------------------

# Min-Max skálázás (pl. 1-100 vagy 0-1 közé; destim = TRUE ha kisebb érték a jobb)
minmax_scale <- function(x, min_out = 1, max_out = 100, destim = FALSE) {
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(rep((min_out + max_out) / 2, length(x)))
  norm01 <- if (isTRUE(destim)) (rng[2] - x) / diff(rng) else (x - rng[1]) / diff(rng)
  min_out + (max_out - min_out) * norm01
}

# Winsorizálás extrém outlierek tompítására (pl. 1% és 99% percentilisnél levágás)
winsorize <- function(x, probs = c(0.01, 0.99)) {
  qs <- stats::quantile(x, probs = probs, na.rm = TRUE)
  pmin(pmax(x, qs[1]), qs[2])
}

# Összetett éves növekedési ráta (CAGR, arányként vagy %-ban)
calc_cagr <- function(start_val, end_val, n_periods, as_pct = TRUE) {
  res <- (end_val / start_val)^(1 / n_periods) - 1
  if (isTRUE(as_pct)) res * 100 else res
}

# Reálérték számítása árindexből (cpi_index bázisévben = 100)
deflate_real <- function(nominal, cpi_index, base_cpi = 100) {
  nominal * (base_cpi / cpi_index)
}

# Panel / idősor növekedések és bázis=100 index számítása csoportonként
calc_growth_panel <- function(df, id_col, time_col, value_col,
                              yoy_lag = 1, base_time = NULL) {
  df %>%
    dplyr::arrange(.data[[id_col]], .data[[time_col]]) %>%
    dplyr::group_by(.data[[id_col]]) %>%
    dplyr::mutate(
      lag_1    = dplyr::lag(.data[[value_col]], n = 1),
      lag_yoy  = dplyr::lag(.data[[value_col]], n = yoy_lag),
      diff_1   = .data[[value_col]] - lag_1,
      pct_chg1 = (.data[[value_col]] / lag_1 - 1) * 100,
      yoy_pct  = (.data[[value_col]] / lag_yoy - 1) * 100,
      base_val = if (is.null(base_time)) dplyr::first(.data[[value_col]])
                 else .data[[value_col]][match(base_time, .data[[time_col]])],
      index_100 = (.data[[value_col]] / base_val) * 100
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-base_val)
}

# Gyakori népességarányos mutatók gyors képzése
add_per_capita <- function(df, num_col, pop_col, per = 1000, new_name = NULL) {
  if (is.null(new_name)) new_name <- paste0(num_col, "_per", per)
  df[[new_name]] <- (df[[num_col]] / df[[pop_col]]) * per
  df
}

# === 2. DEMO FUTTATÁS =========================================================
if (isTRUE(RUN_DEMO)) {
  demo_panel <- expand.grid(
    megye = c("Budapest", "Gy\u0151r-Moson-Sopron", "Borsod-Aba\u00faj-Zempl\u00e9n"),
    ev    = 2020:2024,
    stringsAsFactors = FALSE
  ) %>%
    dplyr::arrange(megye, ev) %>%
    dplyr::mutate(
      nominal_ber = c(520, 570, 635, 710, 790,
                      430, 470, 520, 580, 645,
                      330, 355, 390, 430, 470),
      cpi_2020_100 = rep(c(100, 105.1, 120.3, 141.5, 146.7), 3)
    ) %>%
    dplyr::mutate(
      real_ber_2020 = deflate_real(nominal_ber, cpi_2020_100, base_cpi = 100),
      real_ber_wins = winsorize(real_ber_2020, probs = c(0.05, 0.95)),
      ber_pont_1_100 = minmax_scale(real_ber_2020, 1, 100),
      ber_kvartilis = dplyr::ntile(real_ber_2020, 4)
    ) %>%
    calc_growth_panel(id_col = "megye", time_col = "ev", value_col = "real_ber_2020",
                      yoy_lag = 1, base_time = 2020)

  cat("=== DEMO FEATURE ENGINEERING EREDMÉNY ===\n")
  print(demo_panel %>% dplyr::select(megye, ev, nominal_ber, real_ber_2020, yoy_pct, index_100))
  cat("\nCAGR példa (Budapest nominális 2020->2024):",
      round(calc_cagr(520, 790, 4), 2), "%/év\n")
}
