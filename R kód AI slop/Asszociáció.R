# ==============================================================================
# ASSZOCIÁCIÓVIZSGÁLAT: KHI-NÉGYZET ÉS CRAMÉR-FÉLE V (PARAMÉTERES SABLON — ALAP R)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A két vizsgált kategoriális (minőségi) változó neve:
valtozo_1 <- "valtozonev1"   # sorok (pl. nem, régió)
valtozo_2 <- "valtozonev2"   # oszlopok (pl. végzettség, márka)

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS KERESZTTÁBLA
# ==============================================================================
teljes <- complete.cases(adatok[, c(valtozo_1, valtozo_2)])
x <- as.factor(adatok[[valtozo_1]][teljes])
y <- as.factor(adatok[[valtozo_2]][teljes])

tabla <- table(x, y)
names(dimnames(tabla)) <- c(valtozo_1, valtozo_2)

if (min(dim(tabla)) < 2) {
  stop("HIBA: Mindkét változónak legalább 2 nem üres kategóriával kell rendelkeznie!")
}

# ==============================================================================
# 3. KHI-NÉGYZET PRÓBA ÉS CRAMÉR-FÉLE V SZÁMÍTÁSA
# ==============================================================================
# correct = FALSE -> Yates-korrekció nélkül (így egyezik meg az SPSS-szel és a képlettel)
chi <- suppressWarnings(chisq.test(tabla, correct = FALSE))

n <- sum(tabla)
df_min <- min(nrow(tabla), ncol(tabla)) - 1
cramer_v <- sqrt(as.numeric(chi$statistic) / (n * df_min))

# Cochran-szabály ellenőrzése:
cochran_serul <- (mean(chi$expected < 5) > 0.20) || any(chi$expected < 1)

# Cohen (1988) táblaméretre korrigált erősségi küszöbei:
kuszob_gyenge  <- 0.10 / sqrt(df_min)
kuszob_kozepes <- 0.30 / sqrt(df_min)
kuszob_eros    <- 0.50 / sqrt(df_min)

erosseg <- if (cramer_v < kuszob_gyenge) {
  "elhanyagolható / nagyon gyenge"
} else if (cramer_v < kuszob_kozepes) {
  "gyenge"
} else if (cramer_v < kuszob_eros) {
  "közepes"
} else {
  "erős"
}

# ==============================================================================
# 4. EREDMÉNYEK KIÍRÁSA
# ==============================================================================
cat("\n====================================================================\n")
cat("  ASSZOCIÁCIÓVIZSGÁLAT:", valtozo_1, "x", valtozo_2, "(n =", n, ")\n")
cat("====================================================================\n\n")

cat("1. KERESZTTÁBLA (darabszámok):\n")
print(addmargins(tabla))

cat("\n2. SOR-SZÁZALÉKOK (soronként 100%):\n")
print(round(prop.table(tabla, margin = 1) * 100, 1))

cat("\n3. STATISZTIKAI EREDMÉNYEK:\n")
cat(sprintf("   Khi-négyzet (chi2) = %.3f | df = %d | p-érték = %.4f\n",
            chi$statistic, chi$parameter, chi$p.value))
cat(sprintf("   Cramér-féle V      = %.3f  (%s kapcsolat; df* = %d)\n",
            cramer_v, erosseg, df_min))

if (cochran_serul) {
  set.seed(123)
  fisher_p <- tryCatch(
    fisher.test(tabla)$p.value,
    error = function(e) fisher.test(tabla, simulate.p.value = TRUE, B = 10000)$p.value
  )
  cat(sprintf("   FIGYELEM! Cochran-szabály sérült -> Fisher-egzakt p-érték = %.4f\n", fisher_p))
  dontesi_p <- fisher_p
} else {
  dontesi_p <- chi$p.value
}

cat("\n--------------------------------------------------------------------\n")
cat("GYORS ÉRTELMEZÉS:\n")
if (dontesi_p < 0.05) {
  cat(sprintf(
    "- A %s és a %s között SZIGNIFIKÁNS, %s asszociációs kapcsolat áll fenn (p = %.4f; Cramér V = %.3f).\n",
    valtozo_1, valtozo_2, erosseg, dontesi_p, cramer_v
  ))
} else {
  cat(sprintf(
    "- A %s és a %s között NINCS statisztikailag szignifikáns asszociációs kapcsolat (p = %.4f; Cramér V = %.3f).\n",
    valtozo_1, valtozo_2, dontesi_p, cramer_v
  ))
}
cat("--------------------------------------------------------------------\n")