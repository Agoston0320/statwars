# ==============================================================================
# K-KÖZÉP (K-MEANS) KLASZTERELEMZÉS (PARAMÉTERES SABLON)
# ==============================================================================
library(cluster) # beépített R csomag a sziluett-számításhoz

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A klaszterezésbe bevont numerikus változók nevei:
klaszter_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")

# Meddig tesztelje a könyökmódszer és a sziluett a klaszterszámot?
max_k <- 8

# A végleges K-means klaszterszáma (a 3. lépés ábrái alapján pontosítsd!):
klaszterek_szama <- 3

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS STANDARDIZÁLÁSA (Z-ÉRTÉK)
# ==============================================================================
teljes_sorok <- complete.cases(adatok[, klaszter_valtozok])
klaszter_adat_eredeti <- adatok[teljes_sorok, klaszter_valtozok]
klaszter_adat_std <- scale(klaszter_adat_eredeti) # átlag = 0, szórás = 1
tavolsag_matrix <- dist(klaszter_adat_std, method = "euclidean")

# ==============================================================================
# 3. KLASZTERSZÁM KIVÁLASZTÁSA: KÖNYÖKMÓDSZER (ELBOW) ÉS SZILUETT-GÖRBE
# ==============================================================================
set.seed(123) # reprodukálhatóság miatt

wss_ertekek <- numeric(max_k)
sil_atlagok <- rep(NA, max_k)

for (k in 1:max_k) {
  km_teszt <- kmeans(klaszter_adat_std, centers = k, nstart = 25)
  wss_ertekek[k] <- km_teszt$tot.withinss
  if (k >= 2) {
    sil_teszt <- silhouette(km_teszt$cluster, tavolsag_matrix)
    sil_atlagok[k] <- mean(sil_teszt[, 3])
  }
}

# A) Könyökmódszer (WSS) ábra:
plot(
  1:max_k, wss_ertekek,
  type = "b", pch = 19, col = "steelblue", lwd = 2,
  xlab = "Klaszterek száma (k)",
  ylab = "Klaszteren belüli négyzetösszeg (WSS)",
  main = "Könyökmódszer (Elbow Plot)"
)

# B) Átlagos sziluett-értékek ábrája (a legmagasabb pont az optimális):
plot(
  2:max_k, sil_atlagok[2:max_k],
  type = "b", pch = 19, col = "darkgreen", lwd = 2,
  xlab = "Klaszterek száma (k)",
  ylab = "Átlagos sziluett-érték",
  main = "Átlagos sziluett-érték a klaszterszám függvényében"
)

# Összefoglaló táblázat a két mutatóról:
k_valasztas_tabla <- data.frame(
  k = 1:max_k,
  WSS = round(wss_ertekek, 2),
  Atlagos_Sziluett = round(sil_atlagok, 3)
)
print(k_valasztas_tabla)

# ==============================================================================
# 4. VÉGLEGES K-MEANS FUTTATÁSA ÉS SZILUETT-ÁBRA
# ==============================================================================
set.seed(123)
km_vegleges <- kmeans(klaszter_adat_std, centers = klaszterek_szama, nstart = 25)
km_klaszter <- km_vegleges$cluster

# Sziluett-érték és ábra a végleges megoldásra:
sil_km <- silhouette(km_klaszter, tavolsag_matrix)
cat("\nÁtlagos sziluett-érték (K-means, k =", klaszterek_szama, "):",
    round(mean(sil_km[, 3]), 3), "\n\n")
plot(sil_km, col = 1:klaszterek_szama, border = NA, main = "Sziluett-ábra (K-means)")

# ==============================================================================
# 5. KLASZTEREK MÉRETE
# ==============================================================================
meret_tabla <- data.frame(
  Klaszter = 1:klaszterek_szama,
  Darabszam = km_vegleges$size,
  Arany_szazalek = round((km_vegleges$size / sum(km_vegleges$size)) * 100, 1)
)
print(meret_tabla)

# ==============================================================================
# 6. KLASZTERÁTLAGOK (STANDARDIZÁLT KÖZÉPPONTOK ÉS EREDETI MÉRTÉKEGYSÉG)
# ==============================================================================
cat("\n--- KLASZTERKÖZÉPPONTOK (STANDARDIZÁLT Z-ÉRTÉKEK, 0 = ÁTLAG) ---\n")
print(round(km_vegleges$centers, 2))

cat("\n--- KLASZTERÁTLAGOK (EREDETI MÉRTÉKEGYSÉGBEN) ---\n")
atlagok_eredeti <- aggregate(klaszter_adat_eredeti, by = list(Klaszter = km_klaszter), FUN = mean)
print(round(atlagok_eredeti, 2))

# ==============================================================================
# 7. ANOVA TÁBLÁZAT A KLASZTEREZŐ VÁLTOZÓKRA (F-ÉRTÉK ÉS P-ÉRTÉK)
# ==============================================================================
anova_eredmeny <- do.call(rbind, lapply(klaszter_valtozok, function(v) {
  modell <- summary(aov(klaszter_adat_eredeti[[v]] ~ factor(km_klaszter)))[[1]]
  data.frame(
    Valtozo = v,
    F_ertek = round(modell$`F value`[1], 3),
    p_ertek = round(modell$`Pr(>F)`[1], 4)
  )
}))
anova_eredmeny <- anova_eredmeny[order(-anova_eredmeny$F_ertek), ]
rownames(anova_eredmeny) <- NULL
cat("\n--- ANOVA TÁBLÁZAT (F-ÉRTÉK SZERINT RENDEZVE) ---\n")
print(anova_eredmeny)

# ==============================================================================
# 8. KLASZTERTAGSÁG HOZZÁADÁSA AZ EREDETI ADATHALMAZHOZ
# ==============================================================================
adatok$Klaszter_Kmeans <- NA
adatok$Klaszter_Kmeans[teljes_sorok] <- km_klaszter
head(adatok[, c(klaszter_valtozok, "Klaszter_Kmeans")])