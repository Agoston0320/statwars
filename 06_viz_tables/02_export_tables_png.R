# ==============================================================================
# 06_viz_tables/02_export_tables_png.R
# KSH STAT WARS UNI 2026 - Táblázatok exportálása Excelbe ÉS Canva-kész PNG-be
# ==============================================================================
# Mikor használd? Ha tiszta, design-konform összefoglaló vagy regressziós
#   táblázatot akarsz a Canvába átemelni anélkül, hogy kézzel gépelnéd be!
#   Használja a gt/modelsummary-t ha elérhető, és tartalmaz egy 100%-ban
#   függőségmentes ggplot2 táblázat-renderelőt is Canva krém háttérrel!
# Mit ad ki? output/osszegzo_tablazat.xlsx, abrak/tablazat_osszegzo.png,
#   abrak/tablazat_regresszio.png
# Csomagigény: writexl, ggplot2, dplyr, broom (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("writexl", "ggplot2", "dplyr", "broom"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK ===========================================================
RUN_DEMO <- TRUE
SAVE_DIR <- "abrak"
OUT_DIR  <- "output"
# ==============================================================================

# Függőségmentes Canva-stílusú táblázat PNG-be (ggplot2 renderer)
render_table_png <- function(tbl_df, filename, title = "", subtitle = "",
                             dir = "abrak", width = 10, height = NULL) {
  n_rows <- nrow(tbl_df)
  n_cols <- ncol(tbl_df)
  if (is.null(height)) height <- max(2.8, 1.4 + n_rows * 0.42)

  # Szöveges cellák formázása
  disp <- tbl_df
  for (j in seq_len(n_cols)) {
    if (is.numeric(disp[[j]])) disp[[j]] <- fmt_hu(disp[[j]], digits = 2)
    disp[[j]] <- as.character(disp[[j]])
  }

  col_names <- names(disp)
  grid_rows <- vector("list", n_rows + 1L)
  # Fejléc sor (y = n_rows + 1)
  grid_rows[[1]] <- data.frame(
    x = seq_len(n_cols), y = n_rows + 1L, label = col_names,
    is_header = TRUE, row_even = FALSE, stringsAsFactors = FALSE
  )
  for (r in seq_len(n_rows)) {
    grid_rows[[r + 1L]] <- data.frame(
      x = seq_len(n_cols), y = n_rows + 1L - r, label = as.character(disp[r, ]),
      is_header = FALSE, row_even = (r %% 2 == 0), stringsAsFactors = FALSE
    )
  }
  plot_df <- dplyr::bind_rows(grid_rows)

  p <- ggplot(plot_df, aes(x = x, y = y)) +
    geom_tile(
      aes(fill = ifelse(is_header, "hdr", ifelse(row_even, "even", "odd"))),
      color = SW_COLORS["grid"], linewidth = 0.6, width = 0.98, height = 0.92
    ) +
    geom_text(
      aes(label = label,
          color = ifelse(is_header, "white", unname(SW_COLORS["ink"])),
          fontface = ifelse(is_header | x == 1, "bold", "plain")),
      size = 3.8
    ) +
    scale_fill_manual(
      values = c("hdr" = unname(SW_COLORS["ink"]), "even" = "#F3EDE2", "odd" = unname(SW_COLORS["bg"])),
      guide = "none"
    ) +
    scale_color_identity() +
    scale_x_continuous(expand = c(0.02, 0.02)) +
    scale_y_continuous(expand = c(0.04, 0.04)) +
    theme_void(base_size = 13) +
    theme(
      plot.background = element_rect(fill = unname(SW_COLORS["bg"]), color = NA),
      plot.title      = element_text(face = "bold", color = unname(SW_COLORS["ink"]), size = 15, margin = margin(b = 4)),
      plot.subtitle   = element_text(color = unname(SW_COLORS["bronze"]), size = 11, margin = margin(b = 8)),
      plot.margin     = margin(12, 14, 12, 14)
    ) +
    labs(title = title, subtitle = subtitle)

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  out_path <- file.path(dir, filename)
  ggplot2::ggsave(out_path, plot = p, width = width, height = height, dpi = 300, bg = unname(SW_COLORS["bg"]))
  cat(sprintf("-> Táblázat PNG mentve: %s (%.1f x %.1f in)\n", out_path, width, height))
  invisible(out_path)
}

# Több modell összefoglaló tábla összeállítása
build_reg_comparison_table <- function(models_named_list) {
  rows <- lapply(names(models_named_list), function(m_name) {
    mod <- models_named_list[[m_name]]
    td <- broom::tidy(mod) %>%
      dplyr::mutate(
        stars = dplyr::case_when(
          p.value < 0.01 ~ "***",
          p.value < 0.05 ~ "**",
          p.value < 0.10 ~ "*",
          TRUE ~ ""
        ),
        cell = sprintf("%.3f%s (%.3f)", estimate, stars, std.error)
      ) %>%
      dplyr::select(term, cell)
    names(td)[2] <- m_name
    td
  })

  out <- Reduce(function(a, b) dplyr::full_join(a, b, by = "term"), rows)
  out[is.na(out)] <- "-"

  # R2 és N sorok hozzáadása
  n_row <- c("N (megfigyel\u00e9s)", sapply(models_named_list, function(m) as.character(stats::nobs(m))))
  r2_row <- c("R\u00b2 / Adj. R\u00b2", sapply(models_named_list, function(m) {
    s <- tryCatch(summary(m), error = function(e) NULL)
    if (!is.null(s) && !is.null(s$r.squared)) sprintf("%.3f / %.3f", s$r.squared, s$adj.r.squared) else "-"
  }))
  names(n_row) <- names(out)
  names(r2_row) <- names(out)
  out <- dplyr::bind_rows(out, as.data.frame(t(n_row), stringsAsFactors = FALSE), as.data.frame(t(r2_row), stringsAsFactors = FALSE))
  names(out)[1] <- "V\u00e1ltoz\u00f3"
  out
}

# === 2. DEMO FUTTATÁS =========================================================
if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  d <- data.frame(
    diploma = runif(100, 10, 40),
    vallalkozas = runif(100, 30, 90),
    tavolsag = runif(100, 10, 250)
  )
  d$y <- 20 + 1.2 * d$diploma + 0.3 * d$vallalkozas - 0.05 * d$tavolsag + rnorm(100, 0, 5)

  summary_tbl <- data.frame(
    Klaszter = c("K1: Agglomer\u00e1ci\u00f3 \u00e9s centrumok", "K2: Ipari Nyugat", "K3: K\u00f6zepes vid\u00e9k", "K4: Lemarad\u00f3 perif\u00e9ria"),
    Elemszam = c(24, 42, 68, 40),
    Index_atlag = c(74.8, 56.2, 41.5, 23.4),
    Diploma_pct = c(32.1, 21.4, 16.8, 11.9),
    stringsAsFactors = FALSE
  )

  m1 <- stats::lm(y ~ diploma, data = d)
  m2 <- stats::lm(y ~ diploma + vallalkozas, data = d)
  m3 <- stats::lm(y ~ diploma + vallalkozas + tavolsag, data = d)
  reg_tbl <- build_reg_comparison_table(list("1. Alap" = m1, "2. B\u0151v\u00edtett" = m2, "3. Teljes" = m3))

  if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)
  writexl::write_xlsx(list("Klaszter_Profil" = summary_tbl, "Regresszio" = reg_tbl),
                      file.path(OUT_DIR, "osszegzo_tablazat.xlsx"))
  cat("-> Excel mentve:", file.path(OUT_DIR, "osszegzo_tablazat.xlsx"), "\n")

  render_table_png(summary_tbl, "tablazat_osszegzo.png",
                   title = "T\u00e9rs\u00e9gi klaszterek f\u0151bb jellemz\u0151i",
                   subtitle = "K-means klaszterez\u00e9s \u00e1tlagai (N = 174)",
                   dir = SAVE_DIR, width = 9.5)

  render_table_png(reg_tbl, "tablazat_regresszio.png",
                   title = "Regresszi\u00f3s modellek \u00f6sszehasonl\u00edt\u00e1sa",
                   subtitle = "Egy\u00fctthat\u00f3 (standard hiba) | *** p<0,01; ** p<0,05; * p<0,10",
                   dir = SAVE_DIR, width = 10.5)
}
