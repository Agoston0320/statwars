# ==============================================================================
# 00_setup/00_theme_helpers.R - Canva arculat, ábramentés és magyar geo-segédek
# ==============================================================================
library(tidyverse)

SW_COLORS <- c(
  bg = "#FAF7F0", ink = "#331B0D", bronze = "#8C7753", taupe = "#A5958B", grid = "#E5DDD0",
  navy = "#1F4E79", terracotta = "#B23A2B", teal = "#2E6F63", amber = "#C97B2B",
  plum = "#5B4B8A", neutral = "#D9D0C3"
)
SW_PALETTE <- unname(SW_COLORS[c("navy", "terracotta", "teal", "amber", "plum", "bronze", "ink", "taupe")])

scale_color_sw <- function(...) scale_color_manual(values = rep(SW_PALETTE, length.out = 16), ...)
scale_fill_sw  <- function(...) scale_fill_manual(values = rep(SW_PALETTE, length.out = 16), ...)
scale_fill_sw_div <- function(midpoint = 0, ...) {
  scale_fill_gradient2(low = SW_COLORS["terracotta"], mid = SW_COLORS["bg"],
                       high = SW_COLORS["navy"], midpoint = midpoint, ...)
}

theme_statwars <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background    = element_rect(fill = SW_COLORS["bg"], color = NA),
      panel.background   = element_rect(fill = SW_COLORS["bg"], color = NA),
      legend.background  = element_rect(fill = SW_COLORS["bg"], color = NA),
      strip.background   = element_rect(fill = "#EFE9DD", color = NA),
      strip.text         = element_text(face = "bold", color = SW_COLORS["ink"]),
      text               = element_text(color = SW_COLORS["ink"]),
      plot.title         = element_text(face = "bold", size = rel(1.2)),
      plot.subtitle      = element_text(color = SW_COLORS["bronze"], size = rel(0.92), margin = margin(b = 10)),
      plot.caption       = element_text(color = SW_COLORS["taupe"], size = rel(0.78), hjust = 0),
      axis.line.x        = element_line(color = SW_COLORS["taupe"], linewidth = 0.5),
      panel.grid.major.y = element_line(color = SW_COLORS["grid"], linewidth = 0.5),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      legend.position    = "bottom"
    )
}

theme_statwars_map <- function(base_size = 13) {
  theme_void(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = SW_COLORS["bg"], color = NA),
      legend.background = element_rect(fill = SW_COLORS["bg"], color = NA),
      plot.title        = element_text(face = "bold", color = SW_COLORS["ink"], size = rel(1.22), hjust = 0.5),
      plot.subtitle     = element_text(color = SW_COLORS["bronze"], size = rel(0.92), hjust = 0.5, margin = margin(b = 8)),
      legend.position   = "bottom",
      plot.margin       = margin(10, 12, 10, 12)
    )
}

save_plot <- function(p, filename, layout = c("wide", "half", "full", "square", "map"), dir = "abrak") {
  layout <- match.arg(layout)
  dims <- list(wide = c(9, 5.5), half = c(6.5, 5.5), full = c(11.5, 6.2), square = c(6.5, 6.5), map = c(10, 6.5))[[layout]]
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  out <- file.path(dir, filename)
  ggsave(out, plot = p, width = dims[1], height = dims[2], dpi = 300, bg = SW_COLORS["bg"])
  cat("Ábra mentve:", out, "\n")
}

clean_hun_name <- function(x) {
  s <- x |>
    as.character() |>
    str_squish() |>
    str_to_lower() |>
    chartr("áéíóöőúüű", "aeiooouuu", x = _) |>
    str_remove_all("\\b(varmegye|megye|jaras|kerulet|fovaros)\\b") |>
    str_remove_all("[^a-z0-9]")
  case_match(s, "csongrad" ~ "csongradcsanad", "godolloregionalunit" ~ "godolloi",
             "nyiregyhazi" ~ "nyiregyhazai", .default = s)
}

join_geo <- function(geo_sf, df, col) {
  df_k <- mutate(df, .k = clean_hun_name(.data[[col]]))
  out  <- geo_sf |> mutate(.k = clean_hun_name(clean_name)) |> left_join(df_k, by = ".k")
  cat(sprintf("Illesztve: %d / %d egység\n", sum(out$.k %in% df_k$.k), nrow(geo_sf)))
  select(out, -.k)
}
