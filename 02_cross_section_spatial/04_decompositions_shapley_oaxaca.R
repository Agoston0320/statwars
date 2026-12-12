# ==============================================================================
# 02_cross_section_spatial/04_decompositions_shapley_oaxaca.R - Shapley R2 & Oaxaca-Blinder
# ==============================================================================
library(dplyr); library(tidyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 240
grp <- rep(c("Nyugat", "Kelet"), each = n / 2)
df <- data.frame(
  csoport     = grp,
  diploma     = ifelse(grp == "Nyugat", rnorm(n/2, 26, 5), rnorm(n/2, 18, 4.5)),
  vallalkozas = ifelse(grp == "Nyugat", rnorm(n/2, 72, 14), rnorm(n/2, 54, 13)),
  tapasztalat = rnorm(n, 14, 4)
) |> mutate(ber = ifelse(csoport == "Nyugat", 220 + 9.5*diploma + 1.8*vallalkozas + 4.5*tapasztalat,
                         190 + 7.2*diploma + 1.4*vallalkozas + 4.2*tapasztalat) + rnorm(n, 0, 28))

# 1. Shapley-Owen R2 felbontás (tetszőleges X-ekre)
r2_of <- function(y, xs, d) {
  if (length(xs) == 0) return(0)
  summary(lm(reformulate(xs, response = y), data = d))$r.squared
}

calc_shapley <- function(d, y, x_vars) {
  p <- length(x_vars)
  vals <- sapply(x_vars, function(v) {
    others <- setdiff(x_vars, v)
    sum(sapply(0:(p - 1), function(k) {
      w <- factorial(k) * factorial(p - k - 1) / factorial(p)
      subs <- if (k == 0) list(character(0)) else combn(others, k, simplify = FALSE)
      sum(sapply(subs, function(s) w * (r2_of(y, c(s, v), d) - r2_of(y, s, d))))
    }))
  })
  data.frame(valtozo = names(vals), r2_resz = vals, arany_pct = 100 * vals / sum(vals))
}

shap <- calc_shapley(df, "ber", c("diploma", "vallalkozas", "tapasztalat"))
print(shap)

p_shap <- ggplot(shap, aes(reorder(valtozo, arany_pct), arany_pct)) +
  geom_col(fill = SW_COLORS["navy"], width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", arany_pct)), hjust = -0.15, fontface = "bold") +
  coord_flip() + ylim(0, max(shap$arany_pct) * 1.18) + theme_statwars(13) +
  labs(title = "Shapley-Owen R² felbontás", x = NULL, y = "Magyarázóerő aránya (%)")
save_plot(p_shap, "shapley_owen_r2.png", "half")

# 2. Oaxaca-Blinder két csoport különbségének felbontása
x_vars <- c("diploma", "vallalkozas", "tapasztalat")
dA <- filter(df, csoport == "Nyugat"); dB <- filter(df, csoport == "Kelet")
bA <- coef(lm(reformulate(x_vars, "ber"), dA))
bB <- coef(lm(reformulate(x_vars, "ber"), dB))
xA <- c(1, colMeans(dA[, x_vars])); xB <- c(1, colMeans(dB[, x_vars]))

oax <- data.frame(
  valtozo = names(bA),
  adottsag_hatas     = (xA - xB) * bA,    # Explained
  strukturalis_hatas = xB * (bA - bB)     # Unexplained
)
cat(sprintf("\nTeljes rés: %.1f | Adottság: %.1f | Strukturális: %.1f\n",
            mean(dA$ber) - mean(dB$ber), sum(oax$adottsag_hatas), sum(oax$strukturalis_hatas)))

p_oax <- oax |>
  filter(valtozo != "(Intercept)") |>
  pivot_longer(c(adottsag_hatas, strukturalis_hatas), names_to = "tipus", values_to = "ertek") |>
  ggplot(aes(reorder(valtozo, abs(ertek)), ertek, fill = tipus)) +
  geom_col(position = "dodge", width = 0.6) + coord_flip() +
  scale_fill_manual(values = c(adottsag_hatas = unname(SW_COLORS["navy"]),
                               strukturalis_hatas = unname(SW_COLORS["terracotta"])),
                    labels = c("Adottság (Explained)", "Strukturális (Unexplained)"), name = NULL) +
  theme_statwars(13) + labs(title = "Oaxaca-Blinder: Nyugat vs. Kelet különbség", x = NULL, y = "Hozzájárulás")
save_plot(p_oax, "oaxaca_blinder_felbontas.png", "half")
