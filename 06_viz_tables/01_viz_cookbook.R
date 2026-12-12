# ==============================================================================
# 06_viz_tables/01_viz_cookbook.R - 9 azonnal használható ggplot2 ábrarecept
# ==============================================================================
library(dplyr); library(tidyr); library(ggplot2); library(ggrepel)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- data.frame(
  egyseg = c("Budapest", "Győr", "Fejér", "Pest", "Komárom", "Vas", "Veszprém",
             "Csongrád", "Hajdú", "Baranya", "Békés", "Borsod", "Szabolcs", "Nógrád"),
  regio  = c("Közép", "Nyugat", "Dunántúl", "Közép", "Dunántúl", "Nyugat", "Dunántúl",
             "Alföld", "Alföld", "Dunántúl", "Alföld", "Észak", "Alföld", "Észak"),
  v19 = c(85, 68, 62, 66, 61, 58, 55, 52, 50, 48, 39, 36, 33, 31),
  v24 = c(92, 74, 67, 79, 65, 63, 60, 61, 59, 49, 37, 42, 38, 29),
  nov = c(8.2, 8.8, 8.1, 19.7, 6.6, 8.6, 9.1, 17.3, 18.0, 2.1, -5.1, 16.7, 15.2, -6.5)
)

# 1. Lollipop rangsor (Top 5 vs. Bottom 5)
tb <- bind_rows(slice_max(df, v24, n = 5) |> mutate(c = "Top 5"),
                slice_min(df, v24, n = 5) |> mutate(c = "Bottom 5"))
p1 <- ggplot(tb, aes(reorder(egyseg, v24), v24, color = c)) +
  geom_segment(aes(xend = egyseg, y = 0, yend = v24), linewidth = 1.2) + geom_point(size = 4) +
  geom_text(aes(label = round(v24, 1)), hjust = -0.35, color = SW_COLORS["ink"], fontface = "bold") +
  coord_flip() + ylim(0, max(tb$v24) * 1.15) +
  scale_color_manual(values = c("Top 5" = unname(SW_COLORS["navy"]), "Bottom 5" = unname(SW_COLORS["terracotta"])), name = NULL) +
  theme_statwars(12) + labs(title = "1. Lollipop: Top 5 vs. Bottom 5", x = NULL, y = "Pont (2024)")
save_plot(p1, "viz_01_lollipop.png", "half")

# 2. Dumbbell (2019 -> 2024 elmozdulás)
p2 <- ggplot(df, aes(y = reorder(egyseg, v24))) +
  geom_segment(aes(x = v19, xend = v24, yend = egyseg), color = SW_COLORS["taupe"], linewidth = 1.3) +
  geom_point(aes(x = v19, color = "2019"), size = 3.5) + geom_point(aes(x = v24, color = "2024"), size = 3.5) +
  scale_color_manual(values = c("2019" = unname(SW_COLORS["amber"]), "2024" = unname(SW_COLORS["navy"])), name = "Év") +
  theme_statwars(12) + labs(title = "2. Dumbbell: Előtte-utána", x = "Érték", y = NULL)
save_plot(p2, "viz_02_dumbbell.png", "half")

# 3. Csoportos Boxplot + Jitter
p3 <- ggplot(df, aes(reorder(regio, v24, median), v24, fill = regio)) +
  geom_boxplot(alpha = 0.75, show.legend = FALSE, outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 2.5, color = SW_COLORS["ink"], show.legend = FALSE) +
  coord_flip() + scale_fill_sw() + theme_statwars(12) +
  labs(title = "3. Boxplot + egyedi pontok régiónként", x = NULL, y = "Pont (2024)")
save_plot(p3, "viz_03_boxplot.png", "half")

# 4. Hisztogram + sűrűség + mediánvonal
med <- median(df$v24)
p4 <- ggplot(df, aes(v24)) +
  geom_histogram(aes(y = after_stat(density)), bins = 8, fill = SW_COLORS["navy"], color = SW_COLORS["bg"], alpha = 0.85) +
  geom_density(color = SW_COLORS["terracotta"], linewidth = 1.2) +
  geom_vline(xintercept = med, linetype = "dashed", color = SW_COLORS["ink"], linewidth = 1) +
  annotate("text", x = med + 1.5, y = 0.025, label = paste("Medián:", round(med, 1)), hjust = 0, fontface = "bold") +
  theme_statwars(12) + labs(title = "4. Eloszlás sűrűséggörbével", x = "Pont (2024)", y = "Sűrűség")
save_plot(p4, "viz_04_hisztogram.png", "half")

# 5. 100%-os halmozott oszlop (összetétel összehasonlítás)
comp_df <- data.frame(
  regio = rep(c("Közép", "Nyugat", "Észak"), each = 3),
  szektor = rep(c("Szolgáltatás", "Ipar", "Mezőgazdaság"), 3),
  arany = c(72, 24, 4, 54, 41, 5, 48, 39, 13)
)
p5 <- ggplot(comp_df, aes(regio, arany, fill = szektor)) +
  geom_col(position = "fill", width = 0.55) +
  geom_text(aes(label = paste0(arany, "%")), position = position_fill(vjust = 0.5), color = "white", fontface = "bold") +
  scale_y_continuous(labels = scales::percent) + scale_fill_sw(name = NULL) + theme_statwars(12) +
  labs(title = "5. 100%-os összetétel-diagram", x = NULL, y = "Arány")
save_plot(p5, "viz_05_halmozott_100.png", "half")

# 6. 4-kvadránsos szórásdiagram + ggrepel címkék
p6 <- ggplot(df, aes(v19, nov, color = regio)) +
  geom_vline(xintercept = median(df$v19), linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_hline(yintercept = median(df$nov), linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_point(size = 3.5) + geom_text_repel(aes(label = egyseg), size = 3.3, fontface = "bold") +
  scale_color_sw(name = "Régió") + theme_statwars(12) +
  labs(title = "6. Kvadráns mátrix: Szint vs. Növekedés", x = "2019 szint", y = "Növekedés (%)")
save_plot(p6, "viz_06_kvadrans.png", "wide")

# 7. Eseménysávos idősor kiemelt görbével
ts_d <- expand.grid(ev = 2016:2025, csop = c("Kiemelt térség", "Országos átlag")) |>
  mutate(ertek = 100 + (ev - 2016) * ifelse(csop == "Kiemelt térség", 4.2, 2.5) - ifelse(ev %in% 2020:2021, 5, 0))
p7 <- ggplot(ts_d, aes(ev, ertek, color = csop, linewidth = csop == "Kiemelt térség")) +
  annotate("rect", xmin = 2020, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = SW_COLORS["amber"], alpha = 0.16) +
  geom_line() + scale_linewidth_manual(values = c("TRUE" = 1.6, "FALSE" = 0.9), guide = "none") +
  scale_color_sw(name = NULL) + theme_statwars(12) +
  labs(title = "7. Eseménysávos idősor", x = NULL, y = "Index (2016 = 100)")
save_plot(p7, "viz_07_esemenysav_idosor.png", "wide")

# 8. Divergens változás-oszlopdiagram
p8 <- ggplot(df, aes(reorder(egyseg, nov), nov, fill = nov > 0)) +
  geom_col(show.legend = FALSE, width = 0.65) + geom_hline(yintercept = 0) + coord_flip() +
  scale_fill_manual(values = c("TRUE" = unname(SW_COLORS["navy"]), "FALSE" = unname(SW_COLORS["terracotta"]))) +
  theme_statwars(12) + labs(title = "8. Divergens változás: Nyertesek és vesztesek", x = NULL, y = "Változás (%)")
save_plot(p8, "viz_08_divergens_bar.png", "half")

# 9. Small Multiples szürke háttérgörbékkel
sm <- expand.grid(ev = 2018:2024, reg = c("Budapest", "Nyugat", "Észak", "Alföld")) |>
  mutate(y = 100 + (ev - 2018) * rep(c(5.2, 4.1, 2.0, 2.8), each = 7) + rnorm(n(), 0, 1.4))
p9 <- ggplot() +
  geom_line(data = rename(sm, r_bg = reg), aes(ev, y, group = r_bg), color = SW_COLORS["neutral"], linewidth = 0.8) +
  geom_line(data = sm, aes(ev, y), color = SW_COLORS["navy"], linewidth = 1.3) +
  facet_wrap(~reg) + theme_statwars(12) + labs(title = "9. Small Multiples kontextus", x = NULL, y = "Index")
save_plot(p9, "viz_09_small_multiples.png", "wide")
