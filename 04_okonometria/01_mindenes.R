# ==============================================================================
# 04_okonometria/01_mindenes.R - PCA, Oaxaca-Blinder, szplájn, LOWESS, bin-átlag, MC, winsorizálás
# ==============================================================================
library(tidyverse)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 160
df <- tibble(
  csoport = rep(c("Nyugat", "Kelet"), each = n / 2),
  x = runif(n, 5, 45), x2 = rnorm(n, 50, 10), x3 = rnorm(n, 20, 4)
) |> mutate(
  y = if_else(csoport == "Nyugat", 30, 22) + 1.8 * x - 1.1 * pmax(0, x - 25) + 0.3 * x2 + rnorm(n, 0, 5)
)

# 1. Winsorizálás & Z-score standardizálás + PCA látens változók
q <- quantile(df$y, c(0.01, 0.99))
df <- df |> mutate(y_win = pmin(pmax(y, q[1]), q[2]))
pca <- df |> select(x, x2, x3) |> scale() |> prcomp()
df <- df |> mutate(latens_pc1 = pca$x[, 1])
cat("PCA variancia (%):", round(100 * pca$sdev^2 / sum(pca$sdev^2), 1), "\n")

# 2. Kategorizált bin-átlagok (case_when)
df <- df |> mutate(x_bin = case_when(x < 15 ~ "1. Alacsony", x < 30 ~ "2. Közepes", TRUE ~ "3. Magas"))
print(df |> summarise(n = n(), y_atlag = round(mean(y), 1), .by = x_bin))

# 3. Szakaszonként lineáris szplájn (x = 25) & LOWESS
df <- df |> mutate(
  fit_spl = fitted(lm(y ~ x + I(pmax(0, x - 25)), data = df)),
  fit_low = fitted(loess(y ~ x, data = df, span = 0.65))
)
p_nl <- ggplot(df, aes(x, y)) +
  geom_point(alpha = 0.45, color = SW_COLORS["taupe"]) +
  geom_line(aes(y = fit_spl, color = "Szakaszonként lineáris (x=25)"), linewidth = 1.2) +
  geom_line(aes(y = fit_low, color = "LOWESS"), linewidth = 1.2) +
  scale_color_manual(values = c("Szakaszonként lineáris (x=25)" = unname(SW_COLORS["navy"]),
                                "LOWESS" = unname(SW_COLORS["terracotta"])), name = NULL) +
  theme_statwars(13) + labs(title = "Szakaszonként lineáris szplájn vs. LOWESS", x = "x", y = "y")
save_plot(p_nl, "okono_szplajn_lowess.png", "half")

# 4. Oaxaca-Blinder dekompozíció (Nyugat vs. Kelet)
dA <- filter(df, csoport == "Nyugat"); dB <- filter(df, csoport == "Kelet")
bA <- coef(lm(y ~ x + x2, dA)); bB <- coef(lm(y ~ x + x2, dB))
xA <- c(1, colMeans(select(dA, x, x2))); xB <- c(1, colMeans(select(dB, x, x2)))
cat(sprintf("Oaxaca rés=%.2f | Adottság=%.2f | Strukturális=%.2f\n",
            mean(dA$y) - mean(dB$y), sum((xA - xB) * bA), sum(xB * (bA - bB))))

# 5. Monte Carlo szimuláció (purrr::map_dbl)
mc_atl <- map_dbl(1:1000, ~ mean(sample(df$y, size = 30, replace = TRUE)))
cat("Monte Carlo (1000 kör) 95% CI:", round(quantile(mc_atl, c(0.025, 0.975)), 2), "\n")
