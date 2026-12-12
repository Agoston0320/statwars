# ==============================================================================
# 00_setup/00_theme_helpers.R - Canva színek, téma, mentés & magyar névtisztítás
# ==============================================================================
library(tidyverse)

SW_COLORS <- c(
  bg = "#FAF7F0", ink = "#331B0D", bronze = "#8C7753", taupe = "#A5958B",
  grid = "#E5DDD0", navy = "#1F4E79", terracotta = "#B23A2B", teal = "#2E6F63",
  amber = "#C97B2B", plum = "#5B4B8A", neutral = "#D9D0C3"
)
SW_PALETTE <- unname(SW_COLORS[c("navy", "terracotta", "teal", "amber", "plum", "bronze")])

theme_statwars <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background = element_rect(fill = SW_COLORS[["bg"]], color = NA),
      panel.background = element_rect(fill = SW_COLORS[["bg"]], color = NA),
      text = element_text(color = SW_COLORS[["ink"]]),
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(color = SW_COLORS[["bronze"]]),
      panel.grid.major.y = element_line(color = SW_COLORS[["grid"]]),
      panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

save_plot <- function(p, fajlnev, w = 9, h = 5.5, dir = "abrak") {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  ggsave(file.path(dir, fajlnev), p, width = w, height = h, dpi = 300, bg = SW_COLORS[["bg"]])
}

clean_hun_name <- function(x) {
  x |> as.character() |> str_squish() |> str_to_lower() |>
    chartr("áéíóöőúüű", "aeiooouuu", x = _) |>
    str_remove_all("\\b(varmegye|megye|jaras|kerulet|fovaros)\\b") |>
    str_remove_all("[^a-z0-9]") |>
    str_replace_all(c("^csongrad$" = "csongradcsanad", "^godolloregionalunit$" = "godolloi", "^nyiregyhazi$" = "nyiregyhazai"))
}
