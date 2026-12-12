# ==============================================================================
# 03_alapstatisztika/01_leiro_koncentracio_index.R - Leíró, alak, koncentráció & indexszámítás
# ==============================================================================
library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
df <- data.frame(
  regio = rep(c("Közép", "Nyugat", "Észak", "Alföld"), each = 10),
  jovedelem = c(rnorm(10, 520, 70), rnorm(10, 420, 45), rnorm(10, 290, 40), rnorm(10, 320, 50)),
  nepesseg  = runif(40, 20, 120)
) |> mutate(jovedelem = pmax(150, jovedelem))

x <- sort(df$jovedelem); n <- length(x)

# 1. Viszonyszámok (megoszlási, koordinációs, intenzitási, dinamikus lánc/bázis)
megoszlasi_pct <- 100 * df$jovedelem / sum(df$jovedelem)
koordinacios   <- mean(df$jovedelem[df$regio == "Közép"]) / mean(df$jovedelem[df$regio == "Észak"])
intenzitasi    <- sum(df$jovedelem * df$nepesseg) / sum(df$nepesseg)
sor <- c(100, 108, 121, 126) # dinamikus lánc és bázis:
cat("Lánc (%):", round(100 * sor[-1] / head(sor, -1), 1), "| Bázis (%):", round(100 * sor / sor[1], 1), "\n")

# 2. Középértékek, kvantilisek, szóródás, momentumok (ferdeség, csúcsosság)
szamtani <- mean(x); mertani <- exp(mean(log(x))); harmonikus <- length(x) / sum(1 / x)
kvantilisek <- quantile(x, probs = c(0.1, 0.25, 0.5, 0.75, 0.9))
cv_pct <- 100 * sd(x) / mean(x)
ferdeseg <- mean(((x - mean(x)) / sd(x))^3)
csucsossag_excess <- mean(((x - mean(x)) / sd(x))^4) - 3
cat(sprintf("Átlag=%.1f | Mértani=%.1f | Harmonikus=%.1f | CV=%.1f%% | Ferdeség=%.2f | Csúcsosság=%.2f\n",
            szamtani, mertani, harmonikus, cv_pct, ferdeseg, csucsossag_excess))

# 3. Koncentráció: Gini, Lorenz, HHI, S80/S20, Palma-ráta, Theil-index (Between + Within)
gini <- (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
hhi  <- sum((x / sum(x))^2) * 10000
s80_s20 <- sum(x[x >= quantile(x, 0.8)]) / sum(x[x <= quantile(x, 0.2)])
palma   <- sum(x[x >= quantile(x, 0.9)]) / sum(x[x <= quantile(x, 0.4)])

theil_T <- sum((x / sum(x)) * log(x / mean(x)))
g_sum <- df |> group_by(regio) |> summarise(Ng = n(), Yg = sum(jovedelem), mug = mean(jovedelem),
                                            Tw = sum((jovedelem / Yg) * log(jovedelem / mug)))
theil_between <- sum((g_sum$Yg / sum(x)) * log((g_sum$Yg / sum(x)) / (g_sum$Ng / n)))
theil_within  <- sum((g_sum$Yg / sum(x)) * g_sum$Tw)
cat(sprintf("Gini=%.3f | HHI=%.1f | S80/S20=%.2f | Palma=%.2f | Theil Between=%.1f%% Within=%.1f%%\n",
            gini, hhi, s80_s20, palma, 100 * theil_between / theil_T, 100 * theil_within / theil_T))

lor <- data.frame(pop = c(0, (1:n) / n), resz = c(0, cumsum(x) / sum(x)))
p_lor <- ggplot(lor, aes(pop * 100, resz * 100)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.3) + theme_statwars(13) +
  labs(title = sprintf("Lorenz-görbe (Gini = %.3f)", gini), x = "Egységek (%)", y = "Részesedés (%)")
save_plot(p_lor, "stat_lorenz.png", "square")

# 4. Közvetlen standardizálás (összetétel-hatás kiszűrése standard népességsúllyal)
suly_std <- c(0.4, 0.6); rata_A <- c(0.12, 0.30); rata_B <- c(0.15, 0.25)
cat("Közvetlen standardizált arány A vs B:", sum(suly_std * rata_A), "vs", sum(suly_std * rata_B), "\n")

# 5. Időbeli ár- és volumenindexek: Laspeyres, Paasche, Fisher (2 termékre)
p0 <- c(100, 200); q0 <- c(50, 30); p1 <- c(125, 220); q1 <- c(45, 38)
I_Laspeyres <- sum(p1 * q0) / sum(p0 * q0)
I_Paasche   <- sum(p1 * q1) / sum(p0 * q1)
I_Fisher    <- sqrt(I_Laspeyres * I_Paasche)
cat(sprintf("Árindex: Laspeyres=%.3f | Paasche=%.3f | Fisher=%.3f\n", I_Laspeyres, I_Paasche, I_Fisher))
