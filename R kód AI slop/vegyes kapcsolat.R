# ==============================================================================
# VEGYES KAPCSOLAT: H2 (VARIANCIAHÁNYADOS), H (SZÓRÁSARÁNY) ÉS ANOVA F-PRÓBA
# (Paraméteres sablon — tiszta alap R, külső csomag és post-hoc tesztek nélkül)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A csoportosító (minőségi / kategória) változó neve (pl. régió, végzettség):
csoport_valtozo <- "csoport_valtozonev"

# A vizsgált numerikus (mennyiségi) változó neve (pl. jövedelem, pontszám):
numerikus_valtozo <- "numerikus_valtozonev"

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE
# ==============================================================================
teljes <- complete.cases(adatok[, c(csoport_valtozo, numerikus_valtozo)])
g <- as.factor(adatok[[csoport_valtozo]][teljes])
y <- as.numeric(adatok[[numerikus_valtozo]][teljes])
n <- length(y)

if (nlevels(g) < 2) {
  stop("HIBA: A csoportosító változónak legalább 2 nem üres kategóriával kell rendelkeznie!")
}

# ==============================================================================
# 3. CSOPORTSTATISZTIKÁK, H2, H ÉS ANOVA F-PRÓBA
# ==============================================================================
csoport_tabla <- data.frame(
  Csoport = levels(g),
  Letszam = as.numeric(tapply(y, g, length)),
  Atlag   = round(as.numeric(tapply(y, g, mean)), 2),
  Median  = round(as.numeric(tapply(y, g, median)), 2),
  Szoras  = round(as.numeric(tapply(y, g, sd)), 2)
)

# Varianciafelbontás (SSB = külső / csoportok közötti, SSW = belső / csoporton belüli):
anova_modell <- aov(y ~ g)
anova_tabla  <- summary(anova_modell)[[1]]

SSB <- anova_tabla$`Sum Sq`[1]
SSW <- anova_tabla$`Sum Sq`[2]
SST <- SSB + SSW

# H2 (varianciahányados / éta-négyzet) és H (szórásarány / éta):
H2 <- SSB / SST
H  <- sqrt(H2)

# ANOVA F-próba:
F_ertek <- anova_tabla$`F value`[1]
p_anova <- anova_tabla$`Pr(>F)`[1]

# Kapcsolat erősségének szöveges minősítése H alapján:
erosseg <- if (H < 0.30) {
  "gyenge"
} else if (H < 0.70) {
  "közepes"
} else {
  "erős"
}

# ==============================================================================
# 4. EREDMÉNYEK KIÍRÁSA
# ==============================================================================
cat("\n====================================================================\n")
cat("  VEGYES KAPCSOLAT:", csoport_valtozo, "->", numerikus_valtozo, "(n =", n, ")\n")
cat("====================================================================\n\n")

cat("1. CSOPORTONKÉNTI MUTATÓK (Főátlag =", round(mean(y), 2), "):\n")
print(csoport_tabla, row.names = FALSE)

cat("\n2. KAPCSOLATERŐSSÉG (H2 ÉS H):\n")
cat(sprintf("   H2 (varianciahányados / éta-négyzet) = %.4f (%.1f%%)\n", H2, H2 * 100))
cat(sprintf("   H  (szórásarány / éta)               = %.4f (%s kapcsolat)\n", H, erosseg))

cat("\n3. ANOVA F-PRÓBA:\n")
cat(sprintf("   F = %.3f | df = %d, %d | p-érték = %.4f\n",
            F_ertek, anova_tabla$Df[1], anova_tabla$Df[2], p_anova))

cat("\n--------------------------------------------------------------------\n")
cat("GYORS ÉRTELMEZÉS:\n")
cat(sprintf(
  "- A %s önmagában a %s teljes szóródásának %.1f%%-át magyarázza (H2 = %.3f).\n",
  csoport_valtozo, numerikus_valtozo, H2 * 100, H2
))
cat(sprintf(
  "- A szórásarány (H = %.3f) alapján a vegyes kapcsolat %s erősségű.\n",
  H, erosseg