# ==============================================================================
# 01_eda_clean/02_instant_eda.R - Villám feltáró elemzés & ábrák (EDA)
# ==============================================================================
library(dplyr)
library(tidyr)
library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- data.frame(
  megye = c("Budapest", "Győr-Moson-Sopron", "Fejér", "Komárom-Esztergom", "Vas",
            "Pest", "Veszprém", "Csongrád-Csanád", "Hajdú-Bihar", "Heves",
            "Bács-Kiskun", "Tolna", "Zala", "Baranya", "Jász-Nagykun-Szolnok",
            "Somogy", "Békés", "Borsod-Abaúj-Zemplén", "Nógrád", "Szabolcs-Szatmár-Bereg"),
  ber = c(740, 610, 585, 575, 550, 560, 520, 505, 495, 490, 480, 485, 475, 470, 460, 455, 435, 445, 425, 415),
  diploma = c(42, 24, 22, 21, 21, 29, 21, 25, 24, 20, 19, 19, 20, 23, 18, 18, 17, 18, 16, 17),
  munkanelkuli = c(2.1, 2.3, 2.8, 2.9, 2.5, 2.7, 3.2, 3.8, 5.1, 4.9, 4.4, 4.6, 3.6, 5.4, 6.2, 6.5, 6.1, 8.2, 8.5, 9.4),
  beruhazas = c(2100, 480, 390, 410, 260, 890, 230, 310, 420, 210, 350, 150, 190, 240, 220, 175, 160, 380, NA, 290)
)

# 1. Gyors ellenőrzés: méret, NA-k, alapstatisztikák, Top/Bottom 5
glimpse(df)
cat("\nHiányzó értékek oszloponként:\n"); print(colSums(is.na(df)))
print(summary(df))
cat("\nTop 5 (ber):\n"); print(slice_max(df, ber, n = 5))
cat("\nBottom 5 (ber):\n"); print(slice_min(df, ber, n = 5))

# 2. Korrelációs hőtérkép
num_cols <- names(df)[sapply(df, is.numeric)]
cor_df <- as.data.frame(as.table(cor(df[, num_cols], use = "pairwise.complete.obs")))
names(cor_df) <- c("Var1", "Var2", "r")

p_cor <- ggplot(cor_df, aes(Var1, Var2, fill = r)) +
  geom_tile(color = SW_COLORS["bg"], linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", r)),
            color = ifelse(abs(cor_df$r) > 0.55, "white", SW_COLORS["ink"]), fontface = "bold") +
  scale_fill_sw_div(midpoint = 0, limits = c(-1, 1), name = "Pearson r") +
  theme_statwars(12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid.major.y = element_blank()) +
  labs(title = "Korrelációs hőtérkép", x = NULL, y = NULL)
save_plot(p_cor, "eda_korrelacio.png", layout = "square")

# 3. Eloszlások egyszerre (hisztogram rács)
p_dist <- df |>
  pivot_longer(all_of(num_cols), names_to = "valtozo", values_to = "ertek") |>
  ggplot(aes(ertek)) +
  geom_histogram(bins = 12, fill = SW_COLORS["navy"], color = SW_COLORS["bg"]) +
  facet_wrap(~valtozo, scales = "free") +
  theme_statwars(12) +
  labs(title = "Változók eloszlásai", x = NULL, y = "Gyakoriság")
save_plot(p_dist, "eda_eloszlasok.png", layout = "full")
