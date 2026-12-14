# ==============================================================================
# KLASZTEREK PROFILOZÁSA A TÖBBI (KÜLSŐ) VÁLTOZÓRA
# ==============================================================================

# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# Melyik klaszterváltozó alapján profilozzunk? ("Klaszter_HC" vagy "Klaszter_Kmeans")
klaszter_oszlop <- "Klaszter_Kmeans"

# A többi NUMERIKUS változó, amire kíváncsi vagy (pl. jövedelem, életkor):
tobbi_numerikus <- c("tobbi_num_valtozo1", "tobbi_num_valtozo2", "tobbi_num_valtozo3")

# A többi KATEGORIÁLIS (szöveges/faktor) változó (pl. nem, régió, végzettség):
# Ha nincs kategoriális változód, hagyd így: c()
tobbi_kategorialis <- c("tobbi_kat_valtozo1", "tobbi_kat_valtozo2")

# ==============================================================================
# 2. TÖBBI NUMERIKUS VÁLTOZÓ: KLASZTERÁTLAGOK + ANOVA
# ==============================================================================
if (length(tobbi_numerikus) > 0) {
  
  cat("\n--- TÖBBI NUMERIKUS VÁLTOZÓ KLASZTERÁTLAGAI ---\n")
  tobbi_atlag <- aggregate(
    adatok[, tobbi_numerikus, drop = FALSE],
    by = list(Klaszter = adatok[[klaszter_oszlop]]),
    FUN = function(x) mean(x, na.rm = TRUE)
  )
  print(round(tobbi_atlag, 2))
  
  cat("\n--- ANOVA A TÖBBI NUMERIKUS VÁLTOZÓRA (SZIGNIFIKÁNSAN ELTÉRNEK-E?) ---\n")
  tobbi_anova <- do.call(rbind, lapply(tobbi_numerikus, function(v) {
    modell <- summary(aov(adatok[[v]] ~ factor(adatok[[klaszter_oszlop]])))[[1]]
    data.frame(
      Valtozo = v,
      F_ertek = round(modell$`F value`[1], 3),
      p_ertek = round(modell$`Pr(>F)`[1], 4)
    )
  }))
  tobbi_anova <- tobbi_anova[order(-tobbi_anova$F_ertek), ]
  rownames(tobbi_anova) <- NULL
  print(tobbi_anova)
}

# ==============================================================================
# 3. TÖBBI KATEGORIÁLIS VÁLTOZÓ: KERESZTTÁBLA (SOR-SZÁZALÉK) + KHI-NÉGYZET
# ==============================================================================
if (length(tobbi_kategorialis) > 0) {
  
  for (k in tobbi_kategorialis) {
    cat("\n==================================================\n")
    cat("KATEGORIÁLIS VÁLTOZÓ:", k, "\n")
    cat("==================================================\n")
    
    tabla <- table(Klaszter = adatok[[klaszter_oszlop]], Kategoria = adatok[[k]])
    
    cat("\nDarabszámok:\n")
    print(tabla)
    
    cat("\nKlaszteren belüli megoszlás (sor-százalék, soronként 100%):\n")
    print(round(prop.table(tabla, margin = 1) * 100, 1))
    
    chi_teszt <- suppressWarnings(chisq.test(tabla))
    cat("\nKhi-négyzet próba: chi2 =", round(chi_teszt$statistic, 3),
        "| p-érték =", round(chi_teszt$p.value, 4), "\n")
  }
}