# ==============================================================================
# HOMOGENITÁSVIZSGÁLAT: KATEGORIÁLIS (KHI-NÉGYZET) ÉS SZÓRÁSOK HOMOGENITÁSA
# (Paraméteres sablon — tiszta alap R, külső csomag nélkül)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A csoportokat elkülönítő változó neve (pl. régió, nem, kezelési csoport):
csoport_valtozo <- "csoport_valtozonev"

# --- A) KATEGORIÁLIS HOMOGENITÁSVIZSGÁLATHOZ ---
# A kategória-változó neve, amelynek a megoszlását hasonlítjuk össze a csoportokban:
kat_valtozo <- "kategorialis_valtozonev"

# --- B) SZÓRÁSOK HOMOGENITÁSÁHOZ (ANOVA / t-próba előfeltétele) ---
# A numerikus (folytonos) változó neve, amelynek a szórásait vizsgáljuk:
folyt_valtozo <- "folytonos_valtozonev"


# ==============================================================================
# 2. A) KATEGORIÁLIS HOMOGENITÁSVIZSGÁLAT (KERESZTTÁBLA + KHI-NÉGYZET)
# ==============================================================================
kat_teljes <- complete.cases(adatok[, c(csoport_valtozo, kat_valtozo)])
csop_a <- as.factor(adatok[[csoport_valtozo]][kat_teljes])
kat_a  <- as.factor(adatok[[kat_valtozo]][kat_teljes])

# Kereszttábla (sorok = csoportok, oszlopok = vizsgált kategóriák):
kereszttabla <- table(Csoport = csop_a, Kategoria = kat_a)
sor_szazalek <- round(prop.table(kereszttabla, margin = 1) * 100, 1)

# Khi-négyzet próba, várt gyakoriságok és korrigált standardizált reziduálisok:
chi_eredmeny <- suppressWarnings(chisq.test(kereszttabla, correct = FALSE))
vart <- round(chi_eredmeny$expected, 2)
std_rez <- round(chi_eredmeny$stdres, 2) # abszolút érték > 1.96 -> szignifikáns cellaeltérés!

# Cochran-szabály ellenőrzése és Fisher-egzakt próba (tartalék, ha sérül a feltétel):
cochran_serul <- (mean(chi_eredmeny$expected < 5) > 0.20) || any(chi_eredmeny$expected < 1)
set.seed(123)
fisher_eredmeny <- tryCatch(
  fisher.test(kereszttabla),
  error = function(e) fisher.test(kereszttabla, simulate.p.value = TRUE, B = 10000)
)

# Hatásméret: Cramér-féle V:
n_osszes <- sum(kereszttabla)
min_dim  <- min(nrow(kereszttabla), ncol(kereszttabla)) - 1
cramer_v <- sqrt(as.numeric(chi_eredmeny$statistic) / (n_osszes * min_dim))

cat("\n====================================================================\n")
cat("  A) KATEGORIÁLIS HOMOGENITÁSVIZSGÁLAT:", csoport_valtozo, "x", kat_valtozo, "\n")
cat("====================================================================\n\n")

cat("1. MEGFIGYELT GYAKORISÁGOK (db):\n")
print(addmargins(kereszttabla))

cat("\n2. CSOPORTON BELÜLI MEGOSZLÁS (sor-százalék, soronként 100%):\n")
print(sor_szazalek)

cat("\n3. VÁRT (ELMÉLETI) GYAKORISÁGOK:\n")
print(vart)

cat("\n4. KORRIGÁLT STANDARDIZÁLT REZIDUÁLISOK (|érték| > 1.96 szignifikáns eltérés):\n")
print(std_rez)

cat(sprintf("\nKhi-négyzet (chi2) = %.3f | df = %d | p-érték = %.4f\n",
            chi_eredmeny$statistic, chi_eredmeny$parameter, chi_eredmeny$p.value))
cat(sprintf("Fisher-egzakt próba p-érték = %.4f\n", fisher_eredmeny$p.value))
cat(sprintf("Hatásméret (Cramér-féle V) = %.3f\n", cramer_v))

if (cochran_serul) {
  cat("FIGYELEM! A Cochran-szabály sérült (túl alacsony várt gyakoriságok) -> a Fisher-próbát nézd!\n")
  dontesi_p <- fisher_eredmeny$p.value
} else {
  cat("Feltétel rendben: A Cochran-szabály teljesül (a khi-négyzet próba megbízható).\n")
  dontesi_p <- chi_eredmeny$p.value
}

cat("\nGYORS ÉRTELMEZÉS:\n")
if (dontesi_p < 0.05) {
  cat("- A p-érték 0,05 alatti -> ELUTASÍTJUK a H0-t.\n")
  cat("- A csoportok eloszlása NEM homogén (szignifikánsan eltér egymástól).\n")
  cat("- A 4. táblázatban a +1,96 feletti és -1,96 alatti cellák okozzák a különbséget.\n")
} else {
  cat("- A p-érték 0,05 feletti -> NEM utasítjuk el a H0-t.\n")
  cat("- A csoportok eloszlása HOMOGÉN (nincs szignifikáns különbség).\n")
}

# Ábra: 100%-os halmozott oszlopdiagram a csoportok megoszlásának összevetésére:
szinek <- hcl.colors(ncol(kereszttabla), palette = "Set 2")
par(mar = c(5, 4, 4, 8), xpd = TRUE)
barplot(
  t(sor_szazalek),
  beside = FALSE,
  col = szinek,
  border = "white",
  ylab = "Megoszlás (%)",
  xlab = csoport_valtozo,
  main = paste("Csoportok megoszlása:", kat_valtozo)
)
legend(
  "topright",
  inset = c(-0.28, 0),
  legend = colnames(kereszttabla),
  fill = szinek,
  border = NA,
  bty = "n",
  title = kat_valtozo
)
par(mar = c(5, 4, 4, 2) + 0.1, xpd = FALSE) # margó visszaállítása


# ==============================================================================
# 3. B) SZÓRÁSOK HOMOGENITÁSA (VARIANCIA-HOMOGENITÁS)
# ==============================================================================
folyt_teljes <- complete.cases(adatok[, c(csoport_valtozo, folyt_valtozo)])
csop_b <- as.factor(adatok[[csoport_valtozo]][folyt_teljes])
x_b    <- as.numeric(adatok[[folyt_valtozo]][folyt_teljes])

# Csoportonkénti létszám, átlag, szórás és variancia:
csop_szintek <- levels(csop_b)
szoras_tabla <- data.frame(
  Csoport = csop_szintek,
  Letszam = as.numeric(tapply(x_b, csop_b, length)),
  Atlag   = round(as.numeric(tapply(x_b, csop_b, mean)), 2),
  Szoras_SD = round(as.numeric(tapply(x_b, csop_b, sd)), 2),
  Variancia = round(as.numeric(tapply(x_b, csop_b, var)), 2)
)

# 1. Brown–Forsythe (mediánalapú Levene-teszt — ez a car::leveneTest alapértelmezettje):
z_median <- abs(x_b - ave(x_b, csop_b, FUN = median))
levene_bf <- summary(aov(z_median ~ csop_b))[[1]]
levene_bf_F <- levene_bf$`F value`[1]
levene_bf_p <- levene_bf$`Pr(>F)`[1]

# 2. Klasszikus Levene-teszt (átlagalapú — SPSS alapértelmezettje):
z_mean <- abs(x_b - ave(x_b, csop_b, FUN = mean))
levene_mean <- summary(aov(z_mean ~ csop_b))[[1]]
levene_mean_F <- levene_mean$`F value`[1]
levene_mean_p <- levene_mean$`Pr(>F)`[1]

# 3. Bartlett-teszt (érzékeny a normalitásra) és Fligner–Killeen (nemparaméteres):
bartlett_res <- bartlett.test(x_b ~ csop_b)
fligner_res  <- fligner.test(x_b ~ csop_b)

cat("\n====================================================================\n")
cat("  B) SZÓRÁSOK HOMOGENITÁSA:", folyt_valtozo, "csoportosítva:", csoport_valtozo, "\n")
cat("====================================================================\n\n")
print(szoras_tabla, row.names = FALSE)

cat("\nVARIANCIA-HOMOGENITÁSI TESZTEK (H0: a csoportok szórásai megegyeznek):\n")
cat(sprintf("  - Levene-teszt (medián / Brown–Forsythe): F = %.3f | p = %.4f\n", levene_bf_F, levene_bf_p))
cat(sprintf("  - Levene-teszt (átlag / SPSS-módszer):    F = %.3f | p = %.4f\n", levene_mean_F, levene_mean_p))
cat(sprintf("  - Bartlett-teszt (normális eloszláshoz):  K2 = %.3f | p = %.4f\n", bartlett_res$statistic, bartlett_res$p.value))
cat(sprintf("  - Fligner–Killeen (robusztus):            chi2 = %.3f | p = %.4f\n", fligner_res$statistic, fligner_res$p.value))

cat("\nGYORS ÉRTELMEZÉS:\n")
if (levene_bf_p < 0.05) {
  cat("- A Levene-teszt p-értéke 0,05 alatti -> a szórások NEM homogének (heteroszkedaszticitás).\n")
  cat("- Javaslat: sima ANOVA helyett Welch-ANOVA (oneway.test), t-próba helyett Welch t-próba!\n")
} else {
  cat("- A Levene-teszt p-értéke 0,05 feletti -> a szórások HOMOGÉNEK.\n")
  cat("- Javaslat: a szórások egyenlősége teljesül, mehet a klasszikus ANOVA / kétmintás t-próba.\n")
}

# Ábra: Boxplot a szóródások vizuális összehasonlításához:
boxplot(
  x_b ~ csop_b,
  col = "lightblue",
  border = "steelblue4",
  xlab = csoport_valtozo,
  ylab = folyt_valtozo,
  main = paste("Szóródás csoportonként:", folyt_valtozo)
)