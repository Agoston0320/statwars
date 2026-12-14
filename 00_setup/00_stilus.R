# Közös ábra- és táblázatstílus (KSH Stat Wars arculat)

library(tidyverse)
library(scales)
library(gt)
dir.create("output", showWarnings = FALSE)

clean_hun_name <- function(x) {
  x %>% as.character() %>% str_squish() %>% str_to_lower() %>%
    chartr("áéíóöőúüű", "aeiooouuu", x = .) %>%
    str_remove_all("\\b(varmegye|megye|jaras|kerulet|fovaros)\\b") %>%
    str_remove_all("[^a-z0-9]") %>%
    str_replace_all(c("^csongrad$" = "csongradcsanad", "^godolloregionalunit$" = "godolloi", "^nyiregyhazi$" = "nyiregyhazai"))
}

szin_hatter     <- "#FAF7F2"
szin_szoveg     <- "#4A3728"
szin_racs       <- "#E6DED4"
szin_fo         <- "#8B1E24"
szin_masodik    <- "#BE4B48"
szin_taupe      <- "#A39284"
szin_vilagos    <- "#F4EFE8"
paletta_verseny <- c("#8B1E24", "#BE4B48", "#4A3728", "#A39284", "#D49B7E", "#6E473B")

# Magyar számformátum (szóköz ezreselválasztó, vessző tizedesjel)
formaz_hu <- function(x, tizedes = 2) {
  formatC(round(x, tizedes), format = "f", digits = tizedes, big.mark = " ", decimal.mark = ",")
}

# Egységes ggplot2 téma
theme_verseny <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background    = element_rect(fill = szin_hatter, color = NA),
      panel.background   = element_rect(fill = szin_hatter, color = NA),
      panel.grid.major.y = element_line(color = szin_racs, linewidth = 0.5),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      axis.line.x        = element_line(color = "#C8BDB0", linewidth = 0.6),
      text               = element_text(color = szin_szoveg),
      axis.text          = element_text(color = szin_szoveg, face = "bold"),
      axis.title         = element_text(color = szin_szoveg, face = "bold"),
      plot.title         = element_text(color = szin_szoveg, face = "bold", size = base_size + 3),
      plot.subtitle      = element_text(color = "#6E5A4B", size = base_size - 1, margin = margin(b = 10)),
      legend.position    = "bottom",
      legend.background  = element_rect(fill = szin_hatter, color = NA),
      legend.key         = element_rect(fill = szin_hatter, color = NA),
      strip.text         = element_text(color = szin_szoveg, face = "bold")
    )
}

theme_set(theme_verseny())

# Opcionális gt táblázatstílus (ha egy táblázatot külön formázni akarsz)
stilus_gt <- function(tabla_df, cim = NULL, alcim = NULL) {
  g <- gt(tabla_df)
  if (!is.null(cim)) g <- g %>% tab_header(title = cim, subtitle = alcim)
  g %>%
    fmt_number(columns = where(is.numeric), decimals = 2, sep_mark = " ", dec_mark = ",") %>%
    tab_options(
      table.background.color          = szin_hatter,
      column_labels.background.color  = szin_taupe,
      row.striping.include_table_body = TRUE,
      row.striping.background_color   = szin_vilagos,
      table.font.color                = szin_szoveg,
      table.border.top.color          = "#DDD5CB",
      table.border.bottom.color       = "#DDD5CB"
    ) %>%
    tab_style(
      style = cell_text(color = "#FFFFFF", weight = "bold"),
      locations = cells_column_labels()
    )
}
