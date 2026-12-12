# ==============================================================================
# 04_panel_causal_inequality/02_inequality_convergence.R - Gini, Theil, HHI & Konvergencia
# ==============================================================================
library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo panel adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
evek <- 2015:2024
regiok <- rep(c("Közép", "Nyugat", "Észak", "Alföld"), each = 15)
base <- c(rep(420, 15), rep(340, 15), rep(230, 15), rep(250, 15)) + rnorm(60, 0, 35)
df <- bind_rows(lapply(1:60, function(i) {
  g <- 0.055 - 0.025 * (log(base[i]) - mean(log(base))) + rnorm(1, 0, 0.006)
  data.frame(jaras = paste0("J_", i), regio = regiok[i], ev = evek, jovedelem = base[i] * exp(g * (evek - 2015)))
}))

# 1. Gini, HHI és Theil-felbontás az utolsó évre
d24 <- filter(df, ev == max(ev)) |> arrange(jovedelem)
y <- d24$jovedelem; n <- length(y)
gini <- (2 * sum(seq_len(n) * y) / (n * sum(y))) - (n + 1) / n
hhi_10000 <- sum((y / sum(y))^2) * 10000

theil_T <- sum((y / sum(y)) * log(y / mean(y)))
g_sum <- d24 |> group_by(regio) |> summarise(Ng = n(), Yg = sum(jovedelem), mug = mean(jovedelem),
                                             Tw = sum((jovedelem / Yg) * log(jovedelem / mug)))
theil_between <- sum((g_sum$Yg / sum(y)) * log((g_sum$Yg / sum(y)) / (g_sum$Ng / n)))
theil_within  <- sum((g_sum$Yg / sum(y)) * g_sum$Tw)

cat(sprintf("Gini = %.3f | HHI = %.1f | Theil Between = %.1f%%, Within = %.1f%%\n",
            gini, hhi_10000, 100 * theil_between / theil_T, 100 * theil_within / theil_T))

# Lorenz-görbe
lor <- data.frame(pop = c(0, (1:n) / n), share = c(0, cumsum(y) / sum(y)))
p_lor <- ggplot(lor, aes(pop * 100, share * 100)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_ribbon(aes(ymin = share * 100, ymax = pop * 100), fill = SW_COLORS["navy"], alpha = 0.16) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.3) + theme_statwars(13) +
  labs(title = sprintf("Lorenz-görbe (Gini = %.3f)", gini), x = "Egységek (%)", y = "Részesedés (%)")
save_plot(p_lor, "lorenz_gini.png", "square")

# 2. Béta- és Szigma-konvergencia (2015 -> 2024)
conv <- inner_join(filter(df, ev == min(ev)), filter(df, ev == max(ev)), by = c("jaras", "regio"), suffix = c("_0", "_1")) |>
  mutate(cagr = (log(jovedelem_1) - log(jovedelem_0)) / (max(df$ev) - min(df$ev)) * 100)
m_beta <- lm(cagr ~ log(jovedelem_0), data = conv)
cat("Béta-konvergencia lejtő:", round(coef(m_beta)[2], 3), "| p =", round(summary(m_beta)$coefficients[2, 4], 5), "\n")
print(df |> group_by(ev) |> summarise(sigma_sd_log = round(sd(log(jovedelem)), 3)) |> slice(c(1, n())))

p_beta <- ggplot(conv, aes(jovedelem_0, cagr, color = regio)) +
  geom_point(size = 3) + geom_smooth(method = "lm", color = SW_COLORS["ink"], se = TRUE) +
  scale_x_log10() + scale_color_sw(name = "Régió") + theme_statwars(13) +
  labs(title = "Béta-konvergencia (negatív lejtő = felzárkózás)", x = "Kezdeti szint (log)", y = "Éves növekedés (%/év)")
save_plot(p_beta, "konvergencia_beta_szigma.png", "wide")
