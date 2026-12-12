# ==============================================================================
# 00_setup/00_theme_helpers.R
# KSH STAT WARS UNI 2026 - Canva-arculat, ábramentés és magyar térképes segédek
# ==============================================================================
# Mikor használd? Minden elemző és vizualizációs szkript elején:
#   source("00_setup/00_theme_helpers.R")
# Mit tartalmaz?
#   - SW_COLORS & SW_PALETTE (a 2. fordulós Canva arculathoz illesztve)
#   - theme_statwars(), theme_statwars_map()
#   - scale_color_sw(), scale_fill_sw(), scale_fill_sw_div()
#   - save_plot() preset méretekkel (wide, half, full, square, map)
#   - fmt_hu(), fmt_pct() magyar számformázók
#   - clean_hun_name(), safe_join_geo() egységes magyar névtisztítás és geo-join
# ==============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(scales)
})

# 1. Canva arculati színpaletta (2. fordulós Optimizers dizájn + kontrasztos ábrák)
SW_COLORS <- c(
  bg         = "#FAF7F0", # Krém háttér (megegyezik a Canva sablonnal)
  ink        = "#331B0D", # Sötét eszpresszó szöveg és fő vonalak
  bronze     = "#8C7753", # Meleg bronz másodlagos kiemelés / alcím
  taupe      = "#A5958B", # Szürkésbarna képaláírás / segédvonal
  grid       = "#E5DDD0", # Finom krém-szürke rácsvonal
  navy       = "#1F4E79", # Fő adatszín (mély kék)
  terracotta = "#B23A2B", # Második adatszín / negatív véglet (terrakotta)
  teal       = "#2E6F63", # Harmadik adatszín (mély pávazöld)
  amber      = "#C97B2B", # Negyedik adatszín (borostyán)
  plum       = "#5B4B8A", # Ötödik adatszín (szilva)
  neutral    = "#D9D0C3"  # Semleges háttér / nem szignifikáns elemek
)

SW_PALETTE <- unname(SW_COLORS[c("navy", "terracotta", "teal", "amber", "plum", "bronze", "ink", "taupe")])

scale_color_sw <- function(...) {
  ggplot2::scale_color_manual(values = rep(SW_PALETTE, length.out = 16), ...)
}

scale_fill_sw <- function(...) {
  ggplot2::scale_fill_manual(values = rep(SW_PALETTE, length.out = 16), ...)
}

scale_fill_sw_div <- function(midpoint = 0, low = SW_COLORS["terracotta"],
                              mid = SW_COLORS["bg"], high = SW_COLORS["navy"], ...) {
  ggplot2::scale_fill_gradient2(low = low, mid = mid, high = high, midpoint = midpoint, ...)
}

# 2. Canva-kompatibilis ggplot2 témák
theme_statwars <- function(base_size = 14, bg = SW_COLORS["bg"]) {
  bg_col <- unname(bg)
  ink_col <- unname(SW_COLORS["ink"])
  bronze_col <- unname(SW_COLORS["bronze"])
  taupe_col <- unname(SW_COLORS["taupe"])
  grid_col <- unname(SW_COLORS["grid"])

  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background   = ggplot2::element_rect(fill = bg_col, color = NA),
      panel.background  = ggplot2::element_rect(fill = bg_col, color = NA),
      legend.background = ggplot2::element_rect(fill = bg_col, color = NA),
      legend.key        = ggplot2::element_rect(fill = bg_col, color = NA),
      strip.background  = ggplot2::element_rect(fill = "#EFE9DD", color = NA),
      strip.text        = ggplot2::element_text(face = "bold", color = ink_col, size = ggplot2::rel(0.95)),
      text              = ggplot2::element_text(color = ink_col),
      plot.title        = ggplot2::element_text(face = "bold", color = ink_col, size = ggplot2::rel(1.22),
                                                margin = ggplot2::margin(b = 5)),
      plot.subtitle     = ggplot2::element_text(color = bronze_col, size = ggplot2::rel(0.92),
                                                margin = ggplot2::margin(b = 12)),
      plot.caption      = ggplot2::element_text(color = taupe_col, size = ggplot2::rel(0.76),
                                                hjust = 0, margin = ggplot2::margin(t = 10)),
      axis.title        = ggplot2::element_text(color = ink_col, face = "bold", size = ggplot2::rel(0.92)),
      axis.text         = ggplot2::element_text(color = ink_col, size = ggplot2::rel(0.86)),
      axis.line.x       = ggplot2::element_line(color = taupe_col, linewidth = 0.5),
      panel.grid.major.y = ggplot2::element_line(color = grid_col, linewidth = 0.5),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor   = ggplot2::element_blank(),
      legend.position    = "bottom",
      legend.title       = ggplot2::element_text(face = "bold", color = ink_col, size = ggplot2::rel(0.88)),
      legend.text        = ggplot2::element_text(color = ink_col, size = ggplot2::rel(0.85)),
      plot.margin        = ggplot2::margin(14, 16, 12, 14)
    )
}

theme_statwars_map <- function(base_size = 13, bg = SW_COLORS["bg"]) {
  bg_col <- unname(bg)
  ink_col <- unname(SW_COLORS["ink"])
  bronze_col <- unname(SW_COLORS["bronze"])
  taupe_col <- unname(SW_COLORS["taupe"])

  ggplot2::theme_void(base_size = base_size) +
    ggplot2::theme(
      plot.background   = ggplot2::element_rect(fill = bg_col, color = NA),
      panel.background  = ggplot2::element_rect(fill = bg_col, color = NA),
      legend.background = ggplot2::element_rect(fill = bg_col, color = NA),
      plot.title        = ggplot2::element_text(face = "bold", color = ink_col, size = ggplot2::rel(1.25),
                                                hjust = 0.5, margin = ggplot2::margin(b = 5)),
      plot.subtitle     = ggplot2::element_text(color = bronze_col, size = ggplot2::rel(0.92),
                                                hjust = 0.5, margin = ggplot2::margin(b = 10)),
      plot.caption      = ggplot2::element_text(color = taupe_col, size = ggplot2::rel(0.76),
                                                hjust = 0.5, margin = ggplot2::margin(t = 10)),
      legend.position   = "bottom",
      legend.title      = ggplot2::element_text(face = "bold", color = ink_col, size = ggplot2::rel(0.88)),
      legend.text       = ggplot2::element_text(color = ink_col, size = ggplot2::rel(0.84)),
      plot.margin       = ggplot2::margin(12, 14, 12, 14)
    )
}

# 3. Ábramentés a Canva keretek képarányára optimalizálva
save_plot <- function(p, filename, layout = c("wide", "half", "full", "square", "map"),
                      dir = "abrak", dpi = 300) {
  layout <- match.arg(layout)
  dims <- switch(layout,
    wide   = c(w = 9.0,  h = 5.5),
    half   = c(w = 6.5,  h = 5.5),
    full   = c(w = 11.5, h = 6.2),
    square = c(w = 6.5,  h = 6.5),
    map    = c(w = 10.0, h = 6.5)
  )

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  if (!grepl("\\.png$", filename, ignore.case = TRUE)) {
    filename <- paste0(filename, ".png")
  }
  out_path <- file.path(dir, filename)

  ggplot2::ggsave(
    filename = out_path,
    plot = p,
    width = dims["w"],
    height = dims["h"],
    dpi = dpi,
    bg = unname(SW_COLORS["bg"])
  )
  cat(sprintf("-> Ábra mentve: %s (%.1f x %.1f in, %d dpi)\n", out_path, dims["w"], dims["h"], dpi))
  invisible(out_path)
}

# 4. Magyar számformázók
fmt_hu <- function(x, digits = 1) {
  formatC(x, format = "f", digits = digits, big.mark = " ", decimal.mark = ",")
}

fmt_pct <- function(x, digits = 1, is_proportion = TRUE) {
  val <- if (isTRUE(is_proportion)) x * 100 else x
  paste0(formatC(val, format = "f", digits = digits, big.mark = " ", decimal.mark = ","), "%")
}

# 5. Magyar közigazgatási névtisztító (locale-független Unicode escape-ekkel)
clean_hun_name <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s <- gsub("\u00e1", "a", s) # á
  s <- gsub("\u00e9", "e", s) # é
  s <- gsub("\u00ed", "i", s) # í
  s <- gsub("[\u00f3\u00f6\u0151]", "o", s) # ó, ö, ő
  s <- gsub("[\u00fa\u00fc\u0171]", "u", s) # ú, ü, ű
  # Tipikus hibás kódolási vagy közigazgatási toldalékok levágása
  s <- gsub("\\bvarmegye\\b|\\bmegye\\b|\\bjaras\\b|\\bkerulet\\b|\\bfovaros\\b", "", s)
  s <- gsub("[^a-z0-9]", "", s)

  # Ismert névegyeztetési eltérések normalizálása
  s <- ifelse(s == "csongrad", "csongradcsanad", s)
  s <- ifelse(s == "godolloregionalunit", "godolloi", s)
  s <- ifelse(s == "nyiregyhazi", "nyiregyhazai", s)
  s
}

# 6. Biztonságos térképi összekapcsolás hibadiagnosztikával
safe_join_geo <- function(geo_sf, df, df_key_col, geo_key_col = "clean_name") {
  if (!requireNamespace("dplyr", quietly = TRUE)) stop("A safe_join_geo() használatához a dplyr szükséges.")
  df_tmp <- df
  df_tmp$.join_key <- clean_hun_name(df_tmp[[df_key_col]])

  geo_tmp <- geo_sf
  if (!geo_key_col %in% names(geo_tmp)) {
    stop("A geo_sf objektumban hiányzik a kulcsoszlop: ", geo_key_col)
  }
  geo_tmp$.join_key <- clean_hun_name(geo_tmp[[geo_key_col]])

  # Duplikált kulcs figyelmeztetés a táblában
  dup_keys <- df_tmp$.join_key[duplicated(df_tmp$.join_key)]
  if (length(dup_keys) > 0) {
    warning("Duplikált kulcsok az adathalmazban: ", paste(unique(dup_keys), collapse = ", "))
  }

  joined <- dplyr::left_join(geo_tmp, df_tmp, by = ".join_key")
  matched_n <- sum(geo_tmp$.join_key %in% df_tmp$.join_key)
  total_geo <- nrow(geo_tmp)

  cat(sprintf("=== GEO-JOIN DIAGNOSZTIKA ===\nIllesztett térképi egységek: %d / %d (%.1f%%)\n",
              matched_n, total_geo, 100 * matched_n / total_geo))

  unmatched_geo <- setdiff(geo_tmp$.join_key, df_tmp$.join_key)
  unmatched_df  <- setdiff(df_tmp$.join_key, geo_tmp$.join_key)
  if (length(unmatched_geo) > 0) {
    cat("  Nincs adat ehhez a térképi egységhez (", length(unmatched_geo), "): ",
        paste(head(unmatched_geo, 15), collapse = ", "), "\n", sep = "")
  }
  if (length(unmatched_df) > 0) {
    cat("  Nem illesztett adatsorok (", length(unmatched_df), "): ",
        paste(head(unmatched_df, 15), collapse = ", "), "\n", sep = "")
  }

  joined$.join_key <- NULL
  joined
}

# Füstteszt közvetlen futtatáskor
if (sys.nframe() == 0) {
  cat("SW_COLORS betöltve. Teszt formázás:", fmt_hu(12345.67, 2), "|", fmt_pct(0.456, 1), "\n")
  cat("clean_hun_name teszt:", clean_hun_name("Csongrád megye"), "==", clean_hun_name("Csongrád-Csanád vármegye"), "\n")
}
