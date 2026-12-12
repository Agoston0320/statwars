# ==============================================================================
# 03_timeseries/01_ts_stl_hp_breaks.R
# KSH STAT WARS UNI 2026 - Idősor dekompozíció (STL), HP-szűrő & Töréspontok
# ==============================================================================
# Mikor használd? Havi vagy negyedéves makró / energia / inflációs idősoroknál!
#   Szétválasztja a trendet, a szezonalitást és a sokkokat (STL), kiszámítja
#   a Hodrick-Prescott trend-ciklus bontást (tiszta alap-R, 0 extra csomag!),
#   és adatvezérelten megtalálja a strukturális töréspontokat (strucchange vagy
#   beépített Sup-F / Chow-teszt fallback).
# Mit ad ki? abrak/ts_stl_dekompozicio.png, abrak/ts_hp_ciklus.png,
#   abrak/ts_toresepont_esemenyek.png
# Csomagigény: dplyr, tidyr, ggplot2 (CORE_PKGS); opcionális: strucchange
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "tidyr", "ggplot2"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
DATE_COL   <- "datum"
VAL_COL    <- "ertek"
FREQ       <- 12        # 12 = havi, 4 = negyedéves, 1 = éves
HP_LAMBDA  <- 14400     # Havi = 14400 | Negyedéves = 1600 | Éves = 100
EVENT_FROM <- as.Date("2022-03-01") # Opcionális válság/esemény sáv kezdete
EVENT_TO   <- as.Date("2023-06-01") # Opcionális válság/esemény sáv vége
EVENT_LAB  <- "Energiav\u00e1ls\u00e1g / infl\u00e1ci\u00f3s sokk"
SAVE_DIR   <- "abrak"
# ==============================================================================

# 1. Tiszta alap-R Hodrick-Prescott (HP) szűrő ---------------------------------
hp_filter <- function(y, lambda = 14400) {
  y <- as.numeric(y)
  n <- length(y)
  if (n < 5) stop("A HP-szűrőhöz legalább 5 időpont szükséges.")
  # Másodrendű differencia mátrix D ((n-2) x n)
  D <- matrix(0, nrow = n - 2, ncol = n)
  for (i in seq_len(n - 2)) {
    D[i, i]     <- 1
    D[i, i + 1] <- -2
    D[i, i + 2] <- 1
  }
  trend <- as.numeric(solve(diag(n) + lambda * crossprod(D), y))
  list(trend = trend, cycle = y - trend, cycle_pct = 100 * (y - trend) / trend)
}

# 2. Strukturális töréspont kereső (strucchange vagy alap-R Sup-F Chow fallback)
detect_breaks <- function(y, dates, min_frac = 0.15) {
  if (requireNamespace("strucchange", quietly = TRUE)) {
    bp <- strucchange::breakpoints(y ~ seq_along(y), h = min_frac)
    idx <- bp$breakpoints
    idx <- idx[!is.na(idx)]
    method <- "Bai-Perron (strucchange)"
  } else {
    # Alap-R egyszeres/kettős Sup-F töréspont kereső
    n <- length(y)
    t_idx <- seq_len(n)
    m0 <- stats::lm(y ~ t_idx)
    rss0 <- sum(stats::residuals(m0)^2)
    margin <- max(4L, floor(n * min_frac))
    f_stats <- rep(NA_real_, n)
    for (k in (margin + 1):(n - margin)) {
      d_brk <- as.numeric(t_idx >= k)
      m1 <- stats::lm(y ~ t_idx * d_brk)
      rss1 <- sum(stats::residuals(m1)^2)
      f_stats[k] <- ((rss0 - rss1) / 2) / (rss1 / (n - 4))
    }
    best_k <- which.max(f_stats)
    # p-érték szigorúbb küszöb (F > 8 ~ jelentős törés)
    idx <- if (!is.na(f_stats[best_k]) && f_stats[best_k] > 8) best_k else integer(0)
    method <- "Alap-R Sup-F (Chow) teszt"
  }
  list(indices = idx, dates = dates[idx], method = method)
}

# === 3. DEMO VAGY VALÓS ADAT BETÖLTÉSE ========================================
if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  dates <- seq.Date(as.Date("2018-01-01"), as.Date("2025-12-01"), by = "month")
  t_seq <- seq_along(dates)
  seas  <- 4.5 * sin(2 * pi * t_seq / 12) + 2.0 * cos(4 * pi * t_seq / 12)
  # Strukturális törés 2022 elején (szintugrás + meredekség változás)
  shock <- ifelse(dates >= as.Date("2022-03-01"), 16 + 0.35 * pmax(0, t_seq - 50), 0)
  trend_true <- 100 + 0.32 * t_seq + shock
  df <- data.frame(
    datum = dates,
    ertek = trend_true + seas + rnorm(length(dates), 0, 1.8)
  )
}

df <- df %>% dplyr::arrange(.data[[DATE_COL]])
y_vec <- df[[VAL_COL]]
d_vec <- as.Date(df[[DATE_COL]])

# YoY és mozgóátlag számítása
df <- df %>%
  dplyr::mutate(
    yoy_pct = (ertek / dplyr::lag(ertek, FREQ) - 1) * 100,
    ma_sima = as.numeric(stats::filter(ertek, rep(1 / min(FREQ, 6), min(FREQ, 6)), sides = 1))
  )

# === 4. STL DEKOMPOZÍCIÓ ======================================================
if (FREQ > 1 && length(y_vec) >= 2 * FREQ) {
  start_yr <- as.integer(format(d_vec[1], "%Y"))
  start_pr <- if (FREQ == 12) as.integer(format(d_vec[1], "%m")) else 1L
  ts_obj <- stats::ts(y_vec, start = c(start_yr, start_pr), frequency = FREQ)
  stl_res <- stats::stl(ts_obj, s.window = "periodic", robust = TRUE)
  stl_mat <- stl_res$time.series

  stl_df <- data.frame(
    datum      = rep(d_vec, 4),
    komponens  = factor(rep(c("1. Nyers adat", "2. Trend", "3. Szezon\u00e1lis hat\u00e1s", "4. Marad\u00e9k (sokk)"),
                            each = length(d_vec)),
                        levels = c("1. Nyers adat", "2. Trend", "3. Szezon\u00e1lis hat\u00e1s", "4. Marad\u00e9k (sokk)")),
    ertek      = c(y_vec, as.numeric(stl_mat[, "trend"]), as.numeric(stl_mat[, "seasonal"]), as.numeric(stl_mat[, "remainder"]))
  )

  p_stl <- ggplot(stl_df, aes(x = datum, y = ertek)) +
    geom_line(color = SW_COLORS["navy"], linewidth = 0.95) +
    facet_wrap(~komponens, ncol = 1, scales = "free_y") +
    theme_statwars(base_size = 12) +
    labs(
      title = "STL id\u0151sor-dekompoz\u00edci\u00f3 (Robusztus LOESS bont\u00e1s)",
      subtitle = "Trend, ism\u00e9tl\u0151d\u0151 szezonalit\u00e1s \u00e9s egyszeri sokkok sz\u00e9tv\u00e1laszt\u00e1sa",
      x = NULL, y = NULL
    )
  save_plot(p_stl, "ts_stl_dekompozicio.png", layout = "full", dir = SAVE_DIR)

  df$sa_ertek <- as.numeric(y_vec - stl_mat[, "seasonal"])
} else {
  df$sa_ertek <- y_vec
}

# === 5. HODRICK-PRESCOTT SZŰRŐ (TREND vs. CIKLUS) =============================
hp <- hp_filter(df$sa_ertek, lambda = HP_LAMBDA)
df$hp_trend <- hp$trend
df$hp_ciklus_pct <- hp$cycle_pct

p_hp <- ggplot(df, aes(x = .data[[DATE_COL]])) +
  geom_col(aes(y = hp_ciklus_pct, fill = hp_ciklus_pct > 0), alpha = 0.85, show.legend = FALSE) +
  geom_hline(yintercept = 0, color = SW_COLORS["ink"], linewidth = 0.6) +
  scale_fill_manual(values = c("TRUE" = unname(SW_COLORS["navy"]), "FALSE" = unname(SW_COLORS["terracotta"]))) +
  theme_statwars(base_size = 13) +
  labs(
    title = "Ciklikus elt\u00e9r\u00e9s a hossz\u00fa t\u00e1v\u00fa trendt\u0151l (Hodrick-Prescott sz\u0171r\u0151)",
    subtitle = sprintf("Szezon\u00e1lisan igaz\u00edtott sor ciklikus r\u00e9sze (\u03bb = %s) | Pozit\u00edv = t\u00falf\u0171t\u00f6tts\u00e9g / cs\u00facs",
                       fmt_hu(HP_LAMBDA, 0)),
    x = NULL, y = "Elt\u00e9r\u00e9s a trendt\u0151l (%)"
  )
save_plot(p_hp, "ts_hp_ciklus.png", layout = "wide", dir = SAVE_DIR)

# === 6. STRUKTURÁLIS TÖRÉSPONTOK & ESEMÉNYSÁVOS ÁBRA ==========================
brk <- detect_breaks(df$sa_ertek, d_vec)
cat("\n=== STRUKTURÁLIS TÖRÉSPONT ELEMZÉS ===\n")
cat("Módszer:", brk$method, "\n")
cat("Észlelt töréspont dátumok:", if (length(brk$dates) > 0) paste(brk$dates, collapse = ", ") else "Nincs szignifikáns törés", "\n")

p_brk <- ggplot(df, aes(x = .data[[DATE_COL]])) +
  annotate("rect", xmin = EVENT_FROM, xmax = EVENT_TO, ymin = -Inf, ymax = Inf,
           fill = SW_COLORS["amber"], alpha = 0.16) +
  annotate("text", x = EVENT_FROM + (EVENT_TO - EVENT_FROM) / 2, y = max(df$sa_ertek, na.rm = TRUE),
           label = EVENT_LAB, vjust = 1.2, size = 3.6, fontface = "bold", color = SW_COLORS["bronze"]) +
  geom_line(aes(y = .data[[VAL_COL]], color = "Nyers sor"), linewidth = 0.85, alpha = 0.65) +
  geom_line(aes(y = hp_trend, color = "HP-trend"), linewidth = 1.3) +
  scale_color_manual(values = c("Nyers sor" = unname(SW_COLORS["taupe"]), "HP-trend" = unname(SW_COLORS["navy"])), name = NULL) +
  theme_statwars(base_size = 13) +
  labs(
    title = "Id\u0151sor alakul\u00e1sa, trend \u00e9s struktur\u00e1lis t\u00f6r\u00e9spontok",
    subtitle = sprintf("Detekt\u00e1lt t\u00f6r\u00e9s (%s): %s", brk$method,
                       ifelse(length(brk$dates) > 0, paste(brk$dates, collapse = ", "), "nincs")),
    x = NULL, y = VAL_COL
  )

if (length(brk$dates) > 0) {
  p_brk <- p_brk +
    geom_vline(xintercept = as.numeric(brk$dates), linetype = "dashed",
               color = SW_COLORS["terracotta"], linewidth = 1.0)
}
save_plot(p_brk, "ts_toresepont_esemenyek.png", layout = "wide", dir = SAVE_DIR)
