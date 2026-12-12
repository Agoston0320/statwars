# ==============================================================================
# 02_abrak/01_abrak_ggplot.R - Mind a 8 alapvető ábra ggplot2-ben
# ==============================================================================
library(tidyverse); library(ggrepel); library(sf)
source("00_setup/00_theme_helpers.R")

# 1. Box-plot
ggplot(df, aes(fct_reorder(csoport, y, .fun = median, .na_rm = TRUE), y, fill = csoport)) +
  geom_boxplot(alpha = 0.8, show.legend = FALSE) + geom_jitter(width = 0.15, alpha = 0.5) +
  coord_flip() + theme_statwars()

# 2. Vonaldiagram (idősor — ADAT: long forma, numerikus ev vagy Date datum; arrange(datum)!)
ggplot(df, aes(datum, y, color = csoport)) + geom_line(linewidth = 1.2) + geom_point() + theme_statwars()

# 3. Hisztogram (+ sűrűség + medián)
ggplot(df, aes(y)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, fill = SW_COLORS[["navy"]], color = "white") +
  geom_density(color = SW_COLORS[["terracotta"]], linewidth = 1.2) +
  geom_vline(xintercept = median(df$y, na.rm = TRUE), linetype = "dashed") + theme_statwars()

# 4. Pontdiagram (+ regressziós egyenes + címkék)
ggplot(df, aes(x1, y, color = csoport)) +
  geom_point(size = 3) + geom_smooth(method = "lm", se = FALSE) +
  geom_text_repel(aes(label = nev)) + theme_statwars()

# 5. Vízesés diagram (Waterfall — ADAT: elem, ertek, tipus = "osszeg"/"tetel", helyes sorrendben!)
wf <- df |> mutate(
  fut   = cumsum(if_else(tipus == "osszeg" & row_number() > 1, 0, ertek)),
  end   = if_else(tipus == "osszeg", ertek, fut),
  start = if_else(tipus == "osszeg", 0, end - ertek), id = row_number()
)
ggplot(wf, aes(fill = tipus)) +
  geom_rect(aes(xmin = id - 0.35, xmax = id + 0.35, ymin = pmin(start, end), ymax = pmax(start, end))) +
  scale_x_continuous(breaks = wf$id, labels = wf$elem) + theme_statwars()

# 6. Forest plot (pl. broom::tidy(m, conf.int = TRUE) alapján)
broom::tidy(m, conf.int = TRUE) |> filter(term != "(Intercept)") |>
  ggplot(aes(estimate, fct_reorder(term, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), orientation = "y", width = 0.2) +
  geom_point(size = 3, color = SW_COLORS[["navy"]]) + theme_statwars()

# 7. Small multiple
ggplot(df, aes(ev, y)) + geom_line(color = SW_COLORS[["navy"]], linewidth = 1.1) +
  facet_wrap(~regio, scales = "free_y") + theme_statwars()

# 8. Területi térkép (ADAT: 1 sor = 1 megye/járás; panelnál előtte filter(ev == 2024)!)
geo <- readRDS("00_setup/geo_rds/hun_megyek.rds") |> mutate(k = clean_hun_name(clean_name))
map_df <- df |> mutate(k = clean_hun_name(megye)) |> right_join(geo, by = "k") |> st_as_sf()
ggplot(map_df) + geom_sf(aes(fill = y), color = "white") +
  scale_fill_gradient(low = "#E6ECF2", high = SW_COLORS[["navy"]]) + theme_void()

# --- Gyors mentés a Canvába ---
p <- last_plot() + labs(title = "Cím", subtitle = "Alcím", x = "X", y = "Y")
save_plot(p, "abra1.png", w = 9, h = 5.5)
