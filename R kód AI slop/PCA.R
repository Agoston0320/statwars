# ==============================================================================
# 0. CSOMAGOK TELEPÍTÉSE ÉS BETÖLTÉSE
# ==============================================================================
# Ha még nincs telepítve, vedd ki a kettőskeresztet az alábbi sor elől:
# install.packages(c("psych", "GPArotation"))

library(psych)

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
# Az adathalmazod neve (amely már be van töltve R-be):
adatok <- adathalmaz_neve

# A PCA-ba bevonni kívánt változók nevei:
pca_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4", "valtozonev5")

# Hány főkomponenst szeretnél megtartani? (A 3-4. lépés után érdemes pontosítani!)
komponensek_szama <- 2

# Forgatás típusa: "varimax" (független), "oblimin" (korreláló), vagy "none" (nincs)
forgatasi_mod <- "varimax"

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE (HIÁNYZÓ ADATOK BIZTONSÁGOS KEZELÉSE)
# ==============================================================================
# Megjegyezzük, mely sorokban nincs hiányzó adat, hogy a végén pontosan
# a megfelelő sorokhoz tudjuk visszacsatolni a komponens pontszámokat:
teljes_sorok <- complete.cases(adatok[, pca_valtozok])
pca_adat <- adatok[teljes_sorok, pca_valtozok]

# ==============================================================================
# 3. ALKALMASSÁGI TESZTEK: KMO-ÉRTÉK ÉS BARTLETT-TESZT
# ==============================================================================
kmo_eredmeny <- KMO(pca_adat)
print(kmo_eredmeny) # Overall MSA = teljes KMO; MSA for each item = változónkénti KMO

bartlett_eredmeny <- cortest.bartlett(cor(pca_adat), n = nrow(pca_adat))
print(bartlett_eredmeny) # p.value < 0.05 esetén mehet a PCA

# ==============================================================================
# 4. SAJÁTÉRTÉKEK (LAMBDÁK) ÉS MEGMAGYARÁZOTT VARIANCIA (ÖSSZES KOMPONENSRE)
# ==============================================================================
teljes_pca <- principal(pca_adat, nfactors = length(pca_valtozok), rotate = "none")

lambdak <- teljes_pca$values
variancia_szazalek <- (lambdak / sum(lambdak)) * 100
kumulalt_szazalek <- cumsum(variancia_szazalek)

sajatertek_tabla <- data.frame(
  Komponens = paste0("PC", seq_along(lambdak)),
  Sajatertek_lambda = round(lambdak, 3),
  Megmagyarazott_var_szazalek = round(variancia_szazalek, 2),
  Kumulalt_var_szazalek = round(kumulalt_szazalek, 2)
)
print(sajatertek_tabla)

# ==============================================================================
# 5. SCREE PLOT (KÖNYÖKPONT ÉS KAISER-KRITÉRIUM ÁBRÁJA)
# ==============================================================================
plot(
  x = seq_along(lambdak),
  y = lambdak,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  xlab = "Főkomponens sorszáma",
  ylab = "Sajátérték (lambda)",
  main = "Scree Plot (Könyökpont vizsgálat)",
  xaxt = "n"
)
axis(1, at = seq_along(lambdak), labels = paste0("PC", seq_along(lambdak)))
abline(h = 1, col = "red", lty = 2, lwd = 1.5) # Kaiser-kritérium (lambda = 1)
legend("topright", legend = "Kaiser-kritérium (lambda = 1)", col = "red", lty = 2, bty = "n")

# ==============================================================================
# 6. VÉGLEGES PCA: FAKTORTÖLTÉSEK, KOMMUNALITÁS, MEGMAGYARÁZOTT VARIANCIA
# ==============================================================================
vegleges_pca <- principal(
  pca_adat,
  nfactors = komponensek_szama,
  rotate = forgatasi_mod,
  scores = TRUE
)

# A) Faktortöltések (0,3 alatti értékek elrejtve, erősség szerint rendezve a könnyebb olvasáshoz):
print(vegleges_pca$loadings, cutoff = 0.3, sort = TRUE)

# B) Kommunalitások (h2 — mennyi maradt meg az egyes eredeti változókból):
kommunalitas_tabla <- data.frame(
  Valtozo = names(vegleges_pca$communality),
  Kommunalitas_h2 = round(vegleges_pca$communality, 3)
)
rownames(kommunalitas_tabla) <- NULL
print(kommunalitas_tabla)

# C) Megmagyarázott variancia a végleges (forgatott) komponensekre:
# (SS loadings = komponens sajátértéke; Proportion Var = egyedi %; Cumulative Var = kumulált %)
print(round(vegleges_pca$Vaccounted, 3))

# ==============================================================================
# 7. KOMPONENS PONTSZÁMOK HOZZÁADÁSA AZ EREDETI ADATHALMAZHOZ
# ==============================================================================
# Létrehozzuk az új oszlopokat (PC1, PC2, ...) és visszatesszük a pontos sorokba:
uj_oszlopnevek <- paste0("PC", 1:komponensek_szama)
adatok[, uj_oszlopnevek] <- NA
adatok[teljes_sorok, uj_oszlopnevek] <- vegleges_pca$scores

# Ellenőrzés: az első néhány sor megtekintése az új PC oszlopokkal
head(adatok[, c(pca_valtozok, uj_oszlopnevek)])