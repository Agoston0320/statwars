# ==============================================================================
# HIERARCHIKUS KLASZTERELEMZÉS (PARAMÉTERES SABLON)
# ==============================================================================
library(cluster) # beépített R csomag a sziluett-számításhoz

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A klaszterezésbe bevont numerikus változók nevei:
klaszter_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")

# Hány klasztert szeretnél kialakítani? (A dendrogram és az összevonási tábla után pontosítsd!)
klaszterek_szama <- 3

# Összekapcsolási módszer: "ward.D2" (ajánlott), "complete", "average", "single"
osszekapcsolas <- "ward.D2"

# Távolságmérték: "euclidean" (alap), "manhattan"
tavolsag_tipus <- "euclidean"

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS STANDARDIZÁLÁSA (Z-ÉRTÉK)
# ==============================================================================
teljes_sorok <- complete.cases(adatok[, klaszter_valtozok])
klaszter_adat_eredeti <- adatok[teljes_sorok, klaszter_valtozok]
klaszter_adat_std <- scale(klaszter_adat_eredeti) # átlag = 0, szórás = 1

# ==============================================================================
# 3. HIERARCHIKUS KLASZTEREZÉS FUTTATÁSA
# ==============================================================================
tavolsag_matrix <- dist(klaszter_adat_std, method = tavolsag_tipus)
hc <- hclust(tavolsag_matrix, method = osszekapcsolas)

# ==============================================================================
# 4. ÖSSZEVONÁSI TÁBLÁZAT (AGGLOMERATION SCHEDULE)
# ==============================================================================
# A negatív számok eredeti megfigyeléseket, a pozitívak korábbi lépések klasztereit jelölik.
# Az "Ugras" oszlopnál keresd az utolsó sorokban a hirtelen nagy növekedést!
osszevonasi_tabla <- data.frame(
  Lepes = seq_along(hc$height),
  Klaszter_1 = hc$merge[, 1],
  Klaszter_2 = hc$merge[, 2],
  Tavolsag_egyutthato = round(hc$height, 3),
  Ugras = round(c(NA, diff(hc$height)), 3)
)

# Az utolsó 15 összevonási lépés kiírása (itt dől el a klaszterszám):
print(tail(osszevonasi_tabla, 15))

# ==============================================================================
# 5. DENDROGRAM ÉS A VÁLASZTOTT KLASZTEREK BEKERETEZÉSE
# ==============================================================================
plot(
  hc,
  labels = FALSE, # ha kevés (pl. <30) megfigyelésed van, állítsd TRUE-ra
  hang = -1,
  main = paste("Dendrogram (", osszekapcsolas, "módszer )"),
  xlab = "Megfigyelések",
  ylab = "Távolság"
)
# Piros keretek rajzolása a választott klaszterszámhoz:
rect.hclust(hc, k = klaszterek_szama, border = "red")

# ==============================================================================
# 6. KLASZTEREK KIALAKÍTÁSA, MÉRETEK ÉS SZILUETT-ÉRTÉK
# ==============================================================================
hc_klaszter <- cutree(hc, k = klaszterek_szama)

# Klaszterek mérete (darabszám és százalék):
meret_tabla <- data.frame(
  Klaszter = names(table(hc_klaszter)),
  Darabszam = as.numeric(table(hc_klaszter)),
  Arany_szazalek = round(as.numeric(prop.table(table(hc_klaszter))) * 100, 1)
)
print(meret_tabla)

# Sziluett-együttható a választott klaszterszámra:
sil_hc <- silhouette(hc_klaszter, tavolsag_matrix)
cat("\nÁtlagos sziluett-érték (Hierarchikus, k =", klaszterek_szama, "):",
    round(mean(sil_hc[, 3]), 3), "\n\n")
plot(sil_hc, col = 1:klaszterek_szama, border = NA, main = "Sziluett-ábra (Hierarchikus)")

# ==============================================================================
# 7. KLASZTERÁTLAGOK (EREDETI ÉS STANDARDIZÁLT SKÁLÁN IS)
# ==============================================================================
cat("--- KLASZTERÁTLAGOK (EREDETI MÉRTÉKEGYSÉGBEN) ---\n")
atlagok_eredeti <- aggregate(klaszter_adat_eredeti, by = list(Klaszter = hc_klaszter), FUN = mean)
print(round(atlagok_eredeti, 2))

cat("\n--- KLASZTERÁTLAGOK (STANDARDIZÁLT Z-ÉRTÉKEK, 0 = ÁTLAG) ---\n")
atlagok_std <- aggregate(as.data.frame(klaszter_adat_std), by = list(Klaszter = hc_klaszter), FUN = mean)
print(round(atlagok_std, 2))

# ==============================================================================
# 8. ANOVA TÁBLÁZAT A KLASZTEREZŐ VÁLTOZÓKRA (F-ÉRTÉK ÉS P-ÉRTÉK)
# ==============================================================================
anova_eredmeny <- do.call(rbind, lapply(klaszter_valtozok, function(v) {
  modell <- summary(aov(klaszter_adat_eredeti[[v]] ~ factor(hc_klaszter)))[[1]]
  data.frame(
    Valtozo = v,
    F_ertek = round(modell$`F value`[1], 3),
    p_ertek = round(modell$`Pr(>F)`[1], 4)
  )
}))
# Csökkenő F-érték szerint rendezve (elöl a legjobban szétválasztó változó):
anova_eredmeny <- anova_eredmeny[order(-anova_eredmeny$F_ertek), ]
rownames(anova_eredmeny) <- NULL
cat("\n--- ANOVA TÁBLÁZAT (F-ÉRTÉK SZERINT RENDEZVE) ---\n")
print(anova_eredmeny)

# ==============================================================================
# 9. KLASZTERTAGSÁG HOZZÁADÁSA AZ EREDETI ADATHALMAZHOZ
# ==============================================================================
adatok$Klaszter_HC <- NA
adatok$Klaszter_HC[teljes_sorok] <- hc_klaszter
head(adatok[, c(klaszter_valtozok, "Klaszter_HC")])