# ==============================================================================
# PEARSON ÉS SPEARMAN KORRELÁCIÓ + KORRELÁCIÓS MÁTRIXOK ÉS HŐTÉRKÉP
# (Paraméteres sablon — tiszta alap R, külső csomag nélkül)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# --- A) KÉT VÁLTOZÓ RÉSZLETES ÖSSZEHASONLÍTÁSÁHOZ ---
valtozo_x <- "valtozonev1"
valtozo_y <- "valtozonev2"

# --- B) KORRELÁCIÓS MÁTRIXOKHOZ (2 vagy több numerikus változó) ---
korrelacios_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")


# ==============================================================================
# 2. A) KÉT VÁLTOZÓ RÉSZLETES PEARSON ÉS SPEARMAN VIZSGÁLATA
# ==============================================================================
teljes_par <- complete.cases(adatok[, c(valtozo_x, valtozo_y)])
x <- as.numeric(adatok[[valtozo_x]][teljes_par])
y <- as.numeric(adatok[[valtozo_y]][teljes_par])

pearson_teszt  <- cor.test(x, y, method = "pearson")
spearman_teszt <- cor.test(x, y, method = "spearman", exact = FALSE)

r_val   <- as.numeric(pearson_teszt$estimate)
rho_val <- as.numeric(spearman_teszt$estimate)

paros_tabla <- data.frame(
  Modszer = c("Pearson (lineáris, r)", "Spearman (rangkorreláció, rho)"),
  Egyutthato = round(c(r_val, rho_val), 4),
  R2_szazalek = c(paste0(round(r_val^2 * 100, 1), "%"), "—"),
  CI_95 = c(
    sprintf("[%.3f; %.3f]", pearson_teszt$conf.int[1], pearson_teszt$conf.int[2]),
    "—"
  ),
  p_ertek = round(c(pearson_teszt$p.value, spearman_teszt$p.value), 4)
)

cat("\n====================================================================\n")
cat("  A) PÁROS KORRELÁCIÓ:", valtozo_x, "és", valtozo_y, "(n =", length(x), ")\n")
cat("====================================================================\n")
print(paros_tabla, row.names = FALSE)

if (abs(r_val - rho_val) > 0.15) {
  cat("\nFIGYELEM! A Pearson és a Spearman több mint 0,15-del eltér egymástól!\n")
  cat("Ez kiugró értékekre (outlierekre) vagy görbe vonalú (nemlineáris) kapcsolatra utal.\n")
  cat("Nézd meg a szórásdiagramot, és érdemes inkább a Spearmant figyelembe venni.\n")
}

# Szórásdiagram: piros = egyenes (Pearson), kék = simított görbe (nemlinearitás ellenőrzése)
plot(
  x, y,
  pch = 19, col = rgb(0.2, 0.4, 0.6, 0.55),
  xlab = valtozo_x, ylab = valtozo_y,
  main = sprintf("Szórásdiagram (r = %.2f | rho = %.2f)", r_val, rho_val)
)
abline(lm(y ~ x), col = "darkred", lwd = 2)
lines(lowess(x, y), col = "steelblue", lwd = 2, lty = 2)
legend(
  "topleft",
  legend = c("Lineáris egyenes", "Simított görbe (LOWESS)"),
  col = c("darkred", "steelblue"),
  lty = c(1, 2), lwd = 2, bty = "n"
)


# ==============================================================================
# 3. B) KORRELÁCIÓS MÁTRIXOK ÉS P-ÉRTÉKEK (PEARSON ÉS SPEARMAN)
# ==============================================================================
# Segédfüggvény: kiszámolja a korrelációs mátrixot, a p-érték mátrixot és a csillagos táblát
korrelacios_matrix_keszito <- function(df, metodus = "pearson") {
  k <- ncol(df)
  nevek <- colnames(df)
  
  r_mat <- matrix(NA, nrow = k, ncol = k, dimnames = list(nevek, nevek))
  p_mat <- matrix(NA, nrow = k, ncol = k, dimnames = list(nevek, nevek))
  csillag_mat <- matrix("", nrow = k, ncol = k, dimnames = list(nevek, nevek))
  
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      if (i == j) {
        r_mat[i, j] <- 1
        p_mat[i, j] <- 0
        csillag_mat[i, j] <- "1.000"
      } else {
        teszt <- suppressWarnings(
          cor.test(df[[i]], df[[j]], method = metodus, exact = FALSE)
        )
        r_mat[i, j] <- as.numeric(teszt$estimate)
        p_mat[i, j] <- teszt$p.value
        
        jel <- ifelse(teszt$p.value < 0.001, "***",
                      ifelse(teszt$p.value < 0.01,  "**",
                             ifelse(teszt$p.value < 0.05,  "*", "")))
        csillag_mat[i, j] <- paste0(sprintf("%.3f", r_mat[i, j]), jel)
      }
    }
  }
  list(r = round(r_mat, 3), p = round(p_mat, 4), csillagos = as.data.frame(csillag_mat))
}

# Numerikus mátrix kinyerése:
matrix_adat <- as.data.frame(lapply(adatok[, korrelacios_valtozok, drop = FALSE], as.numeric))

pearson_mat  <- korrelacios_matrix_keszito(matrix_adat, metodus = "pearson")
spearman_mat <- korrelacios_matrix_keszito(matrix_adat, metodus = "spearman")

cat("\n====================================================================\n")
cat("  B1) PEARSON KORRELÁCIÓS MÁTRIX (* p<0.05 | ** p<0.01 | *** p<0.001)\n")
cat("====================================================================\n")
print(pearson_mat$csillagos)

cat("\n--- PEARSON P-ÉRTÉKEK MÁTRIXA ---\n")
print(pearson_mat$p)

cat("\n====================================================================\n")
cat("  B2) SPEARMAN KORRELÁCIÓS MÁTRIX (* p<0.05 | ** p<0.01 | *** p<0.001)\n")
cat("====================================================================\n")
print(spearman_mat$csillagos)

cat("\n--- SPEARMAN P-ÉRTÉKEK MÁTRIXA ---\n")
print(spearman_mat$p)


# ==============================================================================
# 4. HŐTÉRKÉP (HEATMAP) MINDKÉT KORRELÁCIÓS MÁTRIXHOZ EGYMÁS MELLETT
# ==============================================================================
hoterkep_rajzolo <- function(r_mat, cim) {
  k <- ncol(r_mat)
  szinskala <- colorRampPalette(c("#B2182B", "white", "#2166AC"))(100)
  
  # Mátrix elforgatása, hogy az 1. sor felül legyen:
  mat_plot <- t(r_mat[k:1, , drop = FALSE])
  
  image(
    1:k, 1:k, mat_plot,
    col = szinskala, zlim = c(-1, 1),
    axes = FALSE, xlab = "", ylab = "", main = cim
  )
  axis(1, at = 1:k, labels = colnames(r_mat), las = 2, tick = FALSE, cex.axis = 0.85)
  axis(2, at = 1:k, labels = rev(rownames(r_mat)), las = 2, tick = FALSE, cex.axis = 0.85)
  box()
  
  # Számértékek kiírása a cellák közepére:
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      ertek <- r_mat[i, j]
      szoveg_szin <- ifelse(abs(ertek) > 0.60, "white", "black")
      text(j, k - i + 1, labels = sprintf("%.2f", ertek), col = szoveg_szin, cex = 0.85, font = 2)
    }
  }
}

par(mfrow = c(1, 2), mar = c(6, 6, 3, 1))
hoterkep_rajzolo(pearson_mat$r,  "Pearson korreláció (r)")
hoterkep_rajzolo(spearman_mat$r, "Spearman korreláció (rho)")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1) # rajzterület visszaállítása