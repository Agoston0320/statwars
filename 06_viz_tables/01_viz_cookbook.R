# ==============================================================================
# 06_viz_tables/01_viz_cookbook.R
# KSH STAT WARS UNI 2026 - 7 azonnal beilleszthető prezentációs ábra-recept
# ==============================================================================
# Mikor használd? A döntő 30-45. percében (főleg a 2. gép / Vizualizációs felelős!):
#   Másold ki belőle azt a receptet, ami a legjobban eladja a sztorit a dián:
#   1) Lollipop (Top N / Bottom N rangsor - tisztább mint az oszlop!)
#   2) Dumbbell (Előtte-utána / 2019 vs. 2024 változás)
#   3) Slopegraph (Rangsorváltás két időpont között)
#   4) 4-kvadránsos szórásdiagram + ggrepel címkék (Kihívók / Sztárok / Lemaradók)
#   5) Eseménysávos idősor kiemelt főszereplővel
#   6) Divergens változás-diagram (nyertesek vs. vesztesek)
#   7) Small Multiples (összes régió szürke háttérrel + egyenként kiemelve)
# Csomagigény: dplyr, ggplot2, ggrepel (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "ggplot2", "ggrepel"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK ===========================================================
RUN_DEMO <- TRUE
SAVE_DIR <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  regiok <- c("Budapest", "Gy\u0151r-Moson-Sopron", "Fej\u00e9r", "Pest", "Kom\u00e1rom-Esztergom",
              "Vas", "Veszpr\u00e9m", "Csongr\u00e1d-Csan\u00e1d", "Hajd\u00fa-Bihar", "Baranya",
              "B\u00e9k\u00e9s", "Borsod-Aba\u00faj-Zempl\u00e9n", "Szabolcs-Szatm\u00e1r-Bereg", "N\u00f3gr\u00e1d")
  df_demo <- data.frame(
    egyseg = regiok,
    regio  = c("K\u00f6z\u00e9p", "Nyugat", "Dun\u00e1nt\u00fal", "K\u00f6z\u00e9p", "Dun\u00e1nt\u00fal",
               "Nyugat", "Dun\u00e1nt\u00fal", "Alf\u00f6ld", "Alf\u00f6ld", "Dun\u00e1nt\u00fal",
               "Alf\u00f6ld", "\u00c9szak", "Alf\u00f6ld", "\u00c9szak"),
    szint_2019 = c(85, 68, 62, 66, 61, 58, 55, 52, 50, 48, 39, 36, 33, 31),
    szint_2024 = c(92, 74, 67, 79, 65, 63, 60, 61, 59, 49, 37, 42, 38, 29),
    novekedes  = c(8.2, 8.8, 8.1, 19.7, 6.6, 8.6, 9.1, 17.3, 18.0, 2.1, -5.1, 16.7, 15.2, -6.5),
    stringsAsFactors = FALSE
  )
}

# --- 1. LOLLIPOP (TOP ÉS BOTTOM RANGSOR) --------------------------------------
top_bot <- dplyr::bind_rows(
  df_demo %>% dplyr::arrange(dplyr::desc(szint_2024)) %>% head(5) %>% dplyr::mutate(csop = "Top 5"),
  df_demo %>% dplyr::arrange(szint_2024) %>% head(5) %>% dplyr::mutate(csop = "Bottom 5")
)
p1 <- ggplot(top_bot, aes(x = reorder(egyseg, szint_2024), y = szint_2024, color = csop)) +
  geom_segment(aes(xend = egyseg, y = 0, yend = szint_2024), linewidth = 1.2) +
  geom_point(size = 4.2) +
  geom_text(aes(label = fmt_hu(szint_2024, 1)), hjust = -0.35, fontface = "bold", size = 3.8, color = SW_COLORS["ink"]) +
  coord_flip() +
  ylim(0, max(top_bot$szint_2024) * 1.15) +
  scale_color_manual(values = c("Top 5" = unname(SW_COLORS["navy"]), "Bottom 5" = unname(SW_COLORS["terracotta"])), name = NULL) +
  theme_statwars(base_size = 12) +
  labs(title = "1. Lollipop rangsor: Top 5 vs. Bottom 5 t\u00e9rs\u00e9g", x = NULL, y = "Pontsz\u00e1m (2024)")
save_plot(p1, "viz_01_lollipop.png", layout = "half", dir = SAVE_DIR)

# --- 2. DUMBBELL (ELŐTTE - UTÁNA ÖSSZEHASONLÍTÁS) ------------------------------
p2 <- ggplot(df_demo, aes(y = reorder(egyseg, szint_2024))) +
  geom_segment(aes(x = szint_2019, xend = szint_2024, yend = egyseg),
               color = SW_COLORS["taupe"], linewidth = 1.4) +
  geom_point(aes(x = szint_2019, color = "2019"), size = 3.6) +
  geom_point(aes(x = szint_2024, color = "2024"), size = 3.6) +
  scale_color_manual(values = c("2019" = unname(SW_COLORS["amber"]), "2024" = unname(SW_COLORS["navy"])), name = "\u00c9v") +
  theme_statwars(base_size = 12) +
  labs(title = "2. Dumbbell: Elmozdul\u00e1s 2019 \u00e9s 2024 k\u00f6z\u00f6tt", x = "Fejletts\u00e9gi pontsz\u00e1m", y = NULL)
save_plot(p2, "viz_02_dumbbell.png", layout = "half", dir = SAVE_DIR)

# --- 3. SLOPEGRAPH (KÉT IDŐPONT KÖZÖTTI PÁLYA) --------------------------------
slope_df <- df_demo %>%
  head(8) %>%
  tidyr::pivot_longer(cols = c(szint_2019, szint_2024), names_to = "ev", values_to = "ertek") %>%
  dplyr::mutate(ev = ifelse(ev == "szint_2019", "2019", "2024"))

p3 <- ggplot(slope_df, aes(x = ev, y = ertek, group = egyseg, color = egyseg)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  ggrepel::geom_text_repel(
    data = dplyr::filter(slope_df, ev == "2024"),
    aes(label = paste0(egyseg, " (", round(ertek), ")")),
    nudge_x = 0.15, hjust = 0, size = 3.4, fontface = "bold", direction = "y"
  ) +
  scale_color_sw(guide = "none") +
  theme_statwars(base_size = 12) +
  labs(title = "3. Slopegraph: Relat\u00edv poz\u00edci\u00f3-v\u00e1ltoz\u00e1s", x = NULL, y = "\u00c9rt\u00e9k")
save_plot(p3, "viz_03_slopegraph.png", layout = "half", dir = SAVE_DIR)

# --- 4. NÉGY-KVADRÁNSOS SZÓRÁSDIAGRAM (SZINT VS. NÖVEKEDÉS) -------------------
mx <- stats::median(df_demo$szint_2019)
my <- stats::median(df_demo$novekedes)
p4 <- ggplot(df_demo, aes(x = szint_2019, y = novekedes, color = regio)) +
  geom_vline(xintercept = mx, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_hline(yintercept = my, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_point(size = 3.8, alpha = 0.9) +
  ggrepel::geom_text_repel(aes(label = egyseg), size = 3.3, fontface = "bold", max.overlaps = 15) +
  annotate("text", x = min(df_demo$szint_2019), y = max(df_demo$novekedes), label = "FELZ\u00c1RK\u00d3Z\u00d3K",
           hjust = 0, vjust = 1, fontface = "bold", color = SW_COLORS["teal"], size = 3.8) +
  annotate("text", x = max(df_demo$szint_2019), y = max(df_demo$novekedes), label = "H\u00daZ\u00d3 T\u00c9RS\u00c9GEK",
           hjust = 1, vjust = 1, fontface = "bold", color = SW_COLORS["navy"], size = 3.8) +
  annotate("text", x = min(df_demo$szint_2019), y = min(df_demo$novekedes), label = "LESZAKAD\u00d3K",
           hjust = 0, vjust = 0, fontface = "bold", color = SW_COLORS["terracotta"], size = 3.8) +
  scale_color_sw(name = "R\u00e9gi\u00f3") +
  theme_statwars(base_size = 12) +
  labs(title = "4. Kvadr\u00e1ns m\u00e1trix: Kiindul\u00f3 szint vs. dinamika", x = "2019-es szint", y = "N\u00f6veked\u00e9s (%)")
save_plot(p4, "viz_04_kvadrans.png", layout = "wide", dir = SAVE_DIR)

# --- 5. ESEMÉNYSÁVOS IDŐSOR KIEMELT FŐSZEREPLŐVEL -----------------------------
ts_demo <- expand.grid(ev = 2016:2025, csop = c("Kiemelt t\u00e9rs\u00e9g", "Orsz\u00e1gos \u00e1tlag", "EU-27 \u00e1tlag")) %>%
  dplyr::mutate(ertek = 100 + (ev - 2016) * ifelse(csop == "Kiemelt t\u00e9rs\u00e9g", 4.2, 2.5) +
                  ifelse(ev %in% 2020:2021, -5, 0) + rnorm(dplyr::n(), 0, 1.2))
p5 <- ggplot(ts_demo, aes(x = ev, y = ertek, color = csop, linewidth = csop == "Kiemelt t\u00e9rs\u00e9g")) +
  annotate("rect", xmin = 2020, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = SW_COLORS["amber"], alpha = 0.16) +
  annotate("text", x = 2020.75, y = max(ts_demo$ertek), label = "COVID sokk", vjust = 1.2, fontface = "bold", color = SW_COLORS["bronze"]) +
  geom_line() +
  scale_linewidth_manual(values = c("TRUE" = 1.6, "FALSE" = 0.9), guide = "none") +
  scale_color_sw(name = NULL) +
  theme_statwars(base_size = 12) +
  labs(title = "5. Esem\u00e9nys\u00e1vos id\u0151sor (F\u0151szerepl\u0151 kiemel\u00e9se)", x = NULL, y = "Index (2016 = 100)")
save_plot(p5, "viz_05_esemenysav_idosor.png", layout = "wide", dir = SAVE_DIR)

# --- 6. DIVERGENS VÁLTOZÁS OSZLOPDIAGRAM --------------------------------------
p6 <- ggplot(df_demo, aes(x = reorder(egyseg, novekedes), y = novekedes, fill = novekedes > 0)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_hline(yintercept = 0, color = SW_COLORS["ink"], linewidth = 0.6) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = unname(SW_COLORS["navy"]), "FALSE" = unname(SW_COLORS["terracotta"]))) +
  theme_statwars(base_size = 12) +
  labs(title = "6. Divergens v\u00e1ltoz\u00e1s: Nyertesek \u00e9s vesztesek", x = NULL, y = "V\u00e1ltoz\u00e1s (%)")
save_plot(p6, "viz_06_divergens_bar.png", layout = "half", dir = SAVE_DIR)

# --- 7. SMALL MULTIPLES SZÜRKE HÁTTÉRGÖRBÉKKEL --------------------------------
sm_df <- expand.grid(ev = 2018:2024, regio_f = c("Budapest", "Nyugat", "\u00c9szak", "Alf\u00f6ld")) %>%
  dplyr::mutate(ertek = 100 + (ev - 2018) * rep(c(5.2, 4.1, 2.0, 2.8), each = 7) + rnorm(dplyr::n(), 0, 1.5))
sm_bg <- sm_df %>% dplyr::rename(regio_bg = regio_f)

p7 <- ggplot() +
  geom_line(data = sm_bg, aes(x = ev, y = ertek, group = regio_bg), color = SW_COLORS["neutral"], linewidth = 0.8) +
  geom_line(data = sm_df, aes(x = ev, y = ertek), color = SW_COLORS["navy"], linewidth = 1.4) +
  facet_wrap(~regio_f) +
  theme_statwars(base_size = 12) +
  labs(title = "7. Small Multiples: R\u00e9gi\u00f3k a t\u00f6bbi r\u00e9gi\u00f3 kontextus\u00e1ban", x = NULL, y = "Index")
save_plot(p7, "viz_07_small_multiples.png", layout = "wide", dir = SAVE_DIR)
