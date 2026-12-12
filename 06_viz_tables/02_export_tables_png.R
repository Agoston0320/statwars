# ==============================================================================
# 06_viz_tables/02_export_tables_png.R - Táblázat Excelbe és Canva-színű PNG-be
# ==============================================================================
library(writexl); library(dplyr); library(tidyr); library(ggplot2); library(broom)
source("00_setup/00_theme_helpers.R")

# Kompakt Canva-krém hátterű táblázat-mentő (ggplot2)
save_table_png <- function(tbl, filename, title = "", width = 9.5, dir = "abrak") {
  disp <- mutate(tbl, across(where(is.numeric), ~ formatC(.x, format = "f", digits = 2, big.mark = " ", decimal.mark = ",")),
                 across(everything(), as.character))
  hdr  <- setNames(as.data.frame(t(names(disp)), stringsAsFactors = FALSE), names(disp))
  long <- bind_rows(hdr, disp) |>
    mutate(row_id = rev(row_number()), is_hdr = row_id == max(row_id)) |>
    pivot_longer(-c(row_id, is_hdr), names_to = "col", values_to = "txt") |>
    mutate(col_id = match(col, names(disp)))

  p <- ggplot(long, aes(col_id, row_id)) +
    geom_tile(aes(fill = ifelse(is_hdr, "h", ifelse(row_id %% 2 == 0, "e", "o"))),
              color = SW_COLORS["grid"], linewidth = 0.6, width = 0.98, height = 0.92) +
    geom_text(aes(label = txt, color = ifelse(is_hdr, "white", unname(SW_COLORS["ink"])),
                  fontface = ifelse(is_hdr | col_id == 1, "bold", "plain")), size = 3.8) +
    scale_fill_manual(values = c(h = unname(SW_COLORS["ink"]), e = "#F3EDE2", o = unname(SW_COLORS["bg"])), guide = "none") +
    scale_color_identity() + theme_void(13) +
    theme(plot.background = element_rect(fill = SW_COLORS["bg"], color = NA),
          plot.title = element_text(face = "bold", color = SW_COLORS["ink"], margin = margin(b = 8)),
          plot.margin = margin(10, 12, 10, 12)) +
    labs(title = title)

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  ggsave(file.path(dir, filename), p, width = width, height = max(2.6, 1.2 + nrow(tbl) * 0.42), dpi = 300, bg = SW_COLORS["bg"])
}

# --- Demo adat (döntőben cseréld a saját tábládra!) ---
set.seed(2026)
d <- data.frame(diploma = runif(100, 10, 40), vallalkozas = runif(100, 30, 90)) |>
  mutate(y = 20 + 1.2 * diploma + 0.3 * vallalkozas + rnorm(100, 0, 5))

reg_tbl <- tidy(lm(y ~ diploma + vallalkozas, data = d)) |>
  transmute(`Változó` = term, `Becslés` = estimate, `Std. hiba` = std.error, `p-érték` = p.value)

dir.create("output", showWarnings = FALSE)
write_xlsx(list("Regresszio" = reg_tbl), "output/osszegzo_tablazat.xlsx")
save_table_png(reg_tbl, "tablazat_regresszio.png", title = "OLS Regressziós eredmények")
