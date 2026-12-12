# ==============================================================================
# 01_eda_clean/02_instant_eda.R
# KSH STAT WARS UNI 2026 - Villám feltáró adatelemzés (Instant EDA Dashboard)
# ==============================================================================
# Mikor használd? Közvetlenül adatbeolvasás után (5-10. perc). Egy futtatással
#   kiírja a hiányzó értékeket, alapstatisztikákat, ferdeséget, IQR-outliereket,
#   a Top/Bottom 5 rekordot, és legyárt 3 Canva-stílusú EDA ábrát.
# Mit ad ki? Konzolos riport + abrak/eda_na_terkep.png, eda_korrelacio.png,
#   eda_eloszlasok.png
# Csomagigény: dplyr, tidyr, ggplot2, scales (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "tidyr", "ggplot2", "scales"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO <- TRUE
ID_COL   <- "megye"     # Azonosító oszlop neve (Top/Bottom riportáláshoz)
FOCUS_Y  <- "ber_ezer"  # Fő célváltozó neve (Top/Bottom 5 és korrelációhoz)
SAVE_DIR <- "abrak"
# ==============================================================================

# 1. Segédfüggvény: teljes numerikus EDA tábla --------------------------------
calc_skewness <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || stats::sd(x) == 0) return(NA_real_)
  m <- mean(x)
  s <- stats::sd(x)
  mean(((x - m) / s)^3)
}

run_instant_eda <- function(df, id_col = NULL, focus_y = NULL, save_dir = "abrak") {
  cat("\n==================== INSTANT EDA RIPORT ====================\n")
  cat("Méretek:", nrow(df), "sor x", ncol(df), "oszlop | Duplikált sorok:", sum(duplicated(df)), "\n")

  # Hiányzó értékek elemzése
  na_tbl <- data.frame(
    valtozo = names(df),
    tipus   = sapply(df, function(x) class(x)[1]),
    na_db   = sapply(df, function(x) sum(is.na(x))),
    na_pct  = round(100 * sapply(df, function(x) mean(is.na(x))), 1),
    egyedi  = sapply(df, function(x) length(unique(x[!is.na(x)]))),
    stringsAsFactors = FALSE
  ) %>% dplyr::arrange(dplyr::desc(na_pct))

  cat("\n--- Változók és hiányzó értékek ---\n")
  print(na_tbl, row.names = FALSE)

  # Numerikus változók összefoglalója
  num_cols <- names(df)[sapply(df, is.numeric)]
  if (length(num_cols) == 0) stop("Nincs numerikus oszlop az adathalmazban.")

  num_stats <- do.call(rbind, lapply(num_cols, function(cl) {
    v <- df[[cl]]
    v_ok <- v[is.finite(v)]
    qs <- stats::quantile(v_ok, probs = c(0.25, 0.50, 0.75), na.rm = TRUE)
    iqr_val <- qs[3] - qs[1]
    outliers <- sum(v_ok < (qs[1] - 1.5 * iqr_val) | v_ok > (qs[3] + 1.5 * iqr_val))
    data.frame(
      valtozo  = cl,
      n        = length(v_ok),
      atlag    = round(mean(v_ok), 2),
      sd       = round(stats::sd(v_ok), 2),
      min      = round(min(v_ok), 2),
      q25      = round(qs[1], 2),
      median   = round(qs[2], 2),
      q75      = round(qs[3], 2),
      max      = round(max(v_ok), 2),
      ferdeseg = round(calc_skewness(v_ok), 2),
      iqr_out  = outliers,
      stringsAsFactors = FALSE
    )
  }))

  cat("\n--- Numerikus változók leíró statisztikái ---\n")
  print(num_stats, row.names = FALSE)

  # Top 5 és Bottom 5 a fő változó alapján
  if (!is.null(focus_y) && focus_y %in% names(df)) {
    show_cols <- unique(c(intersect(id_col, names(df)), focus_y))
    cat("\n--- TOP 5 (", focus_y, ") ---\n", sep = "")
    print(df %>% dplyr::arrange(dplyr::desc(.data[[focus_y]])) %>% dplyr::select(dplyr::all_of(show_cols)) %>% head(5))
    cat("\n--- BOTTOM 5 (", focus_y, ") ---\n", sep = "")
    print(df %>% dplyr::arrange(.data[[focus_y]]) %>% dplyr::select(dplyr::all_of(show_cols)) %>% head(5))
  }

  # Ábra 1: Hiányzó értékek (csak ha van NA vagy max 12 változóra)
  p_na <- ggplot(na_tbl, aes(x = reorder(valtozo, na_pct), y = na_pct)) +
    geom_col(fill = ifelse(na_tbl$na_pct > 0, SW_COLORS["terracotta"], SW_COLORS["teal"]), width = 0.65) +
    geom_text(aes(label = paste0(na_pct, "%")), hjust = -0.15, size = 3.8, color = SW_COLORS["ink"]) +
    coord_flip() +
    ylim(0, max(15, max(na_tbl$na_pct) * 1.18)) +
    theme_statwars(base_size = 13) +
    labs(
      title = "Hiányzó értékek aránya változónként",
      subtitle = sprintf("Összes megfigyelés: %d sor", nrow(df)),
      x = NULL, y = "Hiányzó adatok aránya (%)"
    )
  save_plot(p_na, "eda_na_terkep.png", layout = "half", dir = save_dir)

  # Ábra 2: Korrelációs hőtérkép (ggplot2-vel, extra csomag nélkül)
  if (length(num_cols) >= 2) {
    cor_cols <- head(num_cols, 12) # olvashatóság miatt max 12
    cmat <- stats::cor(df[, cor_cols, drop = FALSE], use = "pairwise.complete.obs")
    cor_df <- as.data.frame(as.table(cmat), stringsAsFactors = FALSE)
    names(cor_df) <- c("Var1", "Var2", "r")
    cor_df$Var1 <- factor(cor_df$Var1, levels = cor_cols)
    cor_df$Var2 <- factor(cor_df$Var2, levels = rev(cor_cols))

    p_cor <- ggplot(cor_df, aes(x = Var1, y = Var2, fill = r)) +
      geom_tile(color = SW_COLORS["bg"], linewidth = 0.6) +
      geom_text(aes(label = sprintf("%.2f", r)),
                color = ifelse(abs(cor_df$r) > 0.55, "white", SW_COLORS["ink"]),
                size = 3.5, fontface = "bold") +
      scale_fill_gradient2(low = SW_COLORS["terracotta"], mid = "#F2ECE1", high = SW_COLORS["navy"],
                           midpoint = 0, limits = c(-1, 1), name = "Pearson r") +
      theme_statwars(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 35, hjust = 1),
        panel.grid.major.y = element_blank()
      ) +
      labs(
        title = "Változók közötti lineáris együttmozgás (Korrelációs mátrix)",
        subtitle = "Pairwise complete observations | Sötétebb árnyalat = erősebb kapcsolat",
        x = NULL, y = NULL
      )
    save_plot(p_cor, "eda_korrelacio.png", layout = "square", dir = save_dir)
  }

  # Ábra 3: Numerikus eloszlások (max 9 változó facet gridben)
  plot_cols <- head(num_cols, 9)
  long_num <- df %>%
    dplyr::select(dplyr::all_of(plot_cols)) %>%
    tidyr::pivot_longer(cols = dplyr::everything(), names_to = "valtozo", values_to = "ertek") %>%
    dplyr::filter(is.finite(ertek))

  p_dist <- ggplot(long_num, aes(x = ertek)) +
    geom_histogram(bins = 15, fill = SW_COLORS["navy"], color = SW_COLORS["bg"], alpha = 0.88) +
    facet_wrap(~valtozo, scales = "free") +
    theme_statwars(base_size = 12) +
    labs(
      title = "Főbb numerikus változók eloszlásai",
      subtitle = "Ferdeség és esetleges kiugró értékek gyors vizuális ellenőrzése",
      x = NULL, y = "Gyakoriság (db)"
    )
  save_plot(p_dist, "eda_eloszlasok.png", layout = "full", dir = save_dir)

  invisible(list(na_table = na_tbl, num_stats = num_stats))
}

# === 2. FUTTATÁS ==============================================================
if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  df <- data.frame(
    megye = c("Budapest", "Gy\u0151r-Moson-Sopron", "Fej\u00e9r", "Kom\u00e1rom-Esztergom", "Vas",
              "Pest", "Veszpr\u00e9m", "Csongr\u00e1d-Csan\u00e1d", "Hajd\u00fa-Bihar", "Heves",
              "B\u00e1cs-Kiskun", "Tolna", "Zala", "Baranya", "J\u00e1sz-Nagykun-Szolnok",
              "Somogy", "B\u00e9k\u00e9s", "Borsod-Aba\u00faj-Zempl\u00e9n", "N\u00f3gr\u00e1d", "Szabolcs-Szatm\u00e1r-Bereg"),
    ber_ezer = c(740, 610, 585, 575, 550, 560, 520, 505, 495, 490, 480, 485, 475, 470, 460, 455, 435, 445, 425, 415),
    diploma_pct = c(42, 24, 22, 21, 21, 29, 21, 25, 24, 20, 19, 19, 20, 23, 18, 18, 17, 18, 16, 17),
    munkanelkuli_pct = c(2.1, 2.3, 2.8, 2.9, 2.5, 2.7, 3.2, 3.8, 5.1, 4.9, 4.4, 4.6, 3.6, 5.4, 6.2, 6.5, 6.1, 8.2, 8.5, 9.4),
    beruhazas_mrd = c(2100, 480, 390, 410, 260, 890, 230, 310, 420, 210, 350, 150, 190, 240, 220, 175, 160, 380, NA, 290)
  )
}

eda_out <- run_instant_eda(df, id_col = ID_COL, focus_y = FOCUS_Y, save_dir = SAVE_DIR)
