# ==============================================================================
# 02_abrak/01_abrak_ggplot.R - Mind a 8 alapvető ábratípus Canva-arculattal
# ==============================================================================
library(dplyr); library(ggplot2); library(ggrepel); library(sf)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- data.frame(
  egyseg = c("Budapest", "Győr", "Fejér", "Pest", "Vas", "Veszprém", "Csongrád", "Hajdú", "Békés", "Borsod", "Nógrád"),
  regio  = c("Közép", "Nyugat", "Dunántúl", "Közép", "Nyugat", "Dunántúl", "Alföld", "Alföld", "Alföld", "Észak", "Észak"),
  x = c(42, 24, 22, 29, 21, 21, 25, 24, 17, 18, 16),
  y = c(92, 74, 67, 79, 63, 60, 61, 59, 37, 42, 29)
)

# 1. Box-plot (+ egyedi pontok)
p1 <- ggplot(df, aes(reorder(regio, y, median), y, fill = regio)) +
  geom_boxplot(alpha = 0.75, show.legend = FALSE) + geom_jitter(width = 0.12, size = 2.2) +
  coord_flip() + scale_fill_sw() + theme_statwars(12) + labs(title = "1. Box-plot régiónként", x = NULL, y = "Érték")
save_plot(p1, "01_boxplot.png", "half")

# 2. Vonaldiagram (eseménysávval)
ts_d <- expand.grid(ev = 2018:2024, csop = c("Kezelt", "Kontroll")) |>
  mutate(val = 100 + (ev - 2018) * ifelse(csop == "Kezelt", 4.5, 2.5) - ifelse(ev == 2020, 4, 0))
p2 <- ggplot(ts_d, aes(ev, val, color = csop)) +
  annotate("rect", xmin = 2019.8, xmax = 2020.5, ymin = -Inf, ymax = Inf, fill = SW_COLORS["amber"], alpha = 0.18) +
  geom_line(linewidth = 1.3) + geom_point(size = 2.5) + scale_color_sw(name = NULL) +
  theme_statwars(12) + labs(title = "2. Vonaldiagram", x = "Év", y = "Index")
save_plot(p2, "02_vonaldiagram.png", "wide")

# 3. Hisztogram (+ sűrűség + medián)
p3 <- ggplot(df, aes(y)) +
  geom_histogram(aes(y = after_stat(density)), bins = 7, fill = SW_COLORS["navy"], color = SW_COLORS["bg"]) +
  geom_density(color = SW_COLORS["terracotta"], linewidth = 1.1) +
  geom_vline(xintercept = median(df$y), linetype = "dashed") +
  theme_statwars(12) + labs(title = "3. Hisztogram", x = "Érték", y = "Sűrűség")
save_plot(p3, "03_hisztogram.png", "half")

# 4. Pontdiagram (+ regressziós egyenes + címkék)
p4 <- ggplot(df, aes(x, y, color = regio)) +
  geom_smooth(method = "lm", se = FALSE, color = SW_COLORS["ink"], linetype = "dashed") +
  geom_point(size = 3.5) + geom_text_repel(aes(label = egyseg), size = 3.3, fontface = "bold") +
  scale_color_sw(name = "Régió") + theme_statwars(12) + labs(title = "4. Pontdiagram", x = "Diploma (%)", y = "Pont")
save_plot(p4, "04_pontdiagram.png", "half")

# 5. Vízesés diagram (Waterfall)
wf <- data.frame(
  elem = factor(c("2020 bázis", "Bérhatás", "Energia", "Adóhatás", "2024 vég"),
                levels = c("2020 bázis", "Bérhatás", "Energia", "Adóhatás", "2024 vég")),
  val  = c(100, 22, -14, 8, 116), tipus = c("osszeg", "poz", "neg", "poz", "osszeg")
) |> mutate(end = ifelse(tipus == "osszeg", val, cumsum(val)),
            start = ifelse(tipus == "osszeg", 0, end - val), id = row_number())
p5 <- ggplot(wf, aes(x = elem, fill = tipus)) +
  geom_rect(aes(xmin = id - 0.35, xmax = id + 0.35, ymin = pmin(start, end), ymax = pmax(start, end))) +
  geom_text(aes(x = id, y = pmax(start, end) + 3, label = ifelse(tipus == "osszeg", val, sprintf("%+d", val))), fontface = "bold") +
  scale_fill_manual(values = c(osszeg = unname(SW_COLORS["ink"]), poz = unname(SW_COLORS["navy"]), neg = unname(SW_COLORS["terracotta"])), guide = "none") +
  theme_statwars(12) + labs(title = "5. Vízesés diagram (Waterfall)", x = NULL, y = "Érték")
save_plot(p5, "05_vizeses.png", "wide")

# 6. Forest plot (95% konfidencia-intervallumok)
fp <- data.frame(valtozo = c("Diploma %", "Vállalkozás", "Távolság"), est = c(1.15, 0.22, -0.45), se = c(0.18, 0.08, 0.14))
p6 <- ggplot(fp, aes(est, reorder(valtozo, est))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_errorbar(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), orientation = "y", width = 0.2, color = SW_COLORS["navy"], linewidth = 1) +
  geom_point(size = 3.5, color = SW_COLORS["terracotta"]) + theme_statwars(12) +
  labs(title = "6. Forest plot (95% CI)", x = "Becsült hatás", y = NULL)
save_plot(p6, "06_forest_plot.png", "half")

# 7. Small multiple (szürke háttérgörbékkel)
sm <- expand.grid(ev = 2019:2024, reg = c("Budapest", "Nyugat", "Észak", "Alföld")) |>
  mutate(v = 100 + (ev - 2019) * rep(c(5, 4, 2, 3), each = 6) + rnorm(n(), 0, 1))
p7 <- ggplot() +
  geom_line(data = rename(sm, r2 = reg), aes(ev, v, group = r2), color = SW_COLORS["neutral"]) +
  geom_line(data = sm, aes(ev, v), color = SW_COLORS["navy"], linewidth = 1.3) +
  facet_wrap(~reg) + theme_statwars(12) + labs(title = "7. Small multiple", x = NULL, y = "Index")
save_plot(p7, "07_small_multiple.png", "wide")

# 8. Területi térkép (előre gyártott hun_megyek.rds-ből)
geo <- readRDS("00_setup/geo_rds/hun_megyek.rds") |> mutate(demo = seq(30, 80, length.out = 20))
p8 <- ggplot(geo) + geom_sf(aes(fill = demo), color = SW_COLORS["bg"], linewidth = 0.35) +
  scale_fill_gradient(low = "#E6ECF2", high = SW_COLORS["navy"], name = "Érték") +
  theme_statwars_map() + labs(title = "8. Területi térkép (Vármegyék)")
save_plot(p8, "08_terkep.png", "map")
