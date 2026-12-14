# ==============================================================================
# ILLESZKEDÉSVIZSGÁLAT: KATEGORIÁLIS (KHI-NÉGYZET) ÉS FOLYTONOS (NORMALITÁS)
# (Paraméteres sablon — tiszta alap R, külső csomag nélkül)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# --- A) KATEGORIÁLIS ILLESZKEDÉSVIZSGÁLATHOZ (Khi-négyzet) ---
kat_valtozo <- "kategorialis_valtozonev"

# Elméleti arányok a kategóriákhoz:
# - Ha EGYENLETES eloszlást tesztelsz (minden kategória egyenlő), hagyd NULL-on!
# - Ha SAJÁT elméleti arányokat adsz meg (pl. országos megoszlás), írd be
#   a kategóriák ábécésorrendjében (lehet tizedestört vagy százalék is):
elmeleti_aranyok <- NULL
# Példa saját arányokra: elmeleti_aranyok <- c(0.20, 0.50, 0.30)

# --- B) FOLYTONOS ILLESZKEDÉSVIZSGÁLATHOZ (Normalitás) ---
folyt_valtozo <- "folytonos_valtozonev"


# ==============================================================================
# 2. A) KATEGORIÁLIS ILLESZKEDÉSVIZSGÁLAT (KHI-NÉGYZET PRÓBA)
# ==============================================================================
kat_adat <- adatok[[kat_valtozo]][!is.na(adatok[[kat_valtozo]])]
megfigyelt <- table(kat_adat)
k <- length(megfigyelt)

# Elméleti arányok beállítása (egyenletes vagy megadott):
if (is.null(elmeleti_aranyok)) {
  p_elmeleti <- rep(1 / k, k)
  teszt_tipus <- "Egyenletes eloszlás (minden kategória azonos arányú)"
} else {
  if (length(elmeleti_aranyok) != k) {
    stop("HIBA: Az elmeleti_aranyok hossza nem egyezik a kategóriák számával (", k, ")!")
  }
  p_elmeleti <- elmeleti_aranyok / sum(elmeleti_aranyok) # biztosan 1-re összegződjön
  teszt_tipus <- "Megadott elméleti eloszlás"
}

# Khi-négyzet illeszkedésvizsgálat futtatása:
chi_eredmeny <- suppressWarnings(chisq.test(megfigyelt, p = p_elmeleti))
vart <- chi_eredmeny$expected
std_rez <- chi_eredmeny$stdres # > |1.96| esetén az adott kategória szignifikánsan eltér!

# Cochran-szabály ellenőrzése (várt gyakoriságok >= 5 legalább 80%-ban, és mindenhol >= 1):
cochran_serul <- (mean(vart < 5) > 0.20) || any(vart < 1)
set.seed(123)
chi_mc <- chisq.test(megfigyelt, p = p_elmeleti, simulate.p.value = TRUE, B = 10000)

# Áttekinthető összehasonlító táblázat:
illeszkedes_tabla <- data.frame(
  Kategoria = names(megfigyelt),
  Megfigyelt_db = as.numeric(megfigyelt),
  Vart_db = round(as.numeric(vart), 2),
  Megfigyelt_pct = round(as.numeric(prop.table(megfigyelt)) * 100, 1),
  Vart_pct = round(p_elmeleti * 100, 1),
  Std_rezidualis = round(as.numeric(std_rez), 2),
  Szign_elteres = ifelse(abs(as.numeric(std_rez)) > 1.96, "IGEN (*)", "nem")
)

cat("\n====================================================================\n")
cat("  A) KHI-NÉGYZET ILLESZKEDÉSVIZSGÁLAT:", kat_valtozo, "\n")
cat("  Vizsgált elméleti eloszlás:", teszt_tipus, "\n")
cat("====================================================================\n\n")
print(illeszkedes_tabla, row.names = FALSE)

cat(sprintf("\nKhi-négyzet (chi2) = %.3f | df = %d | p-érték = %.4f\n",
            chi_eredmeny$statistic, chi_eredmeny$parameter, chi_eredmeny$p.value))

if (cochran_serul) {
  cat("FIGYELEM! A Cochran-szabály sérült (túl alacsony várt gyakoriságok).\n")
  cat(sprintf("Helyette a Monte Carlo p-értéket nézd: p = %.4f\n", chi_mc$p.value))
  dontesi_p <- chi_mc$p.value
} else {
  cat("Feltételrendben: A Cochran-szabály teljesül (a khi-négyzet próba megbízható).\n")
  dontesi_p <- chi_eredmeny$p.value
}

# Gyors szöveges értékelés:
cat("\nGYORS ÉRTELMEZÉS:\n")
if (dontesi_p < 0.05) {
  cat("- A p-érték 0,05 alatti -> ELUTASÍTJUK a H0-t.\n")
  cat("- A minta eloszlása SZIGNIFIKÁNSAN ELTÉR az elméleti eloszlástól (nem illeszkedik).\n")
  cat("- Nézd meg a táblázatban az 'IGEN (*)' sorokat: ezek a kategóriák okozzák az eltérést!\n")
} else {
  cat("- A p-érték 0,05 feletti -> NEM utasítjuk el a H0-t.\n")
  cat("- A minta eloszlása JÓL ILLESZKEDIK az elméleti eloszláshoz.\n")
}

# Ábra: Megfigyelt vs. Várt gyakoriságok egymás mellett:
barplot(
  rbind(Megfigyelt = as.numeric(megfigyelt), Vart = as.numeric(vart)),
  beside = TRUE,
  names.arg = names(megfigyelt),
  col = c("steelblue", "grey75"),
  border = NA,
  ylab = "Gyakoriság (db)",
  main = paste("Illeszkedésvizsgálat:", kat_valtozo),
  legend.text = c("Megfigyelt", "Várt (elméleti)"),
  args.legend = list(x = "topright", bty = "n")
)


# ==============================================================================
# 3. B) FOLYTONOS ILLESZKEDÉSVIZSGÁLAT (NORMALITÁSVIZSGÁLAT)
# ==============================================================================
x <- as.numeric(adatok[[folyt_valtozo]])
x <- x[!is.na(x)]
n <- length(x)

cat("\n====================================================================\n")
cat("  B) FOLYTONOS NORMALITÁSVIZSGÁLAT:", folyt_valtozo, "(n =", n, ")\n")
cat("====================================================================\n\n")

# 1. Shapiro–Wilk próba (a legpontosabb, 3 <= n <= 5000 között működik):
if (n >= 3 && n <= 5000) {
  sw <- shapiro.test(x)
  cat(sprintf("Shapiro–Wilk próba:    W = %.4f | p-érték = %.4f\n", sw$statistic, sw$p.value))
  norm_p <- sw$p.value
} else {
  cat("Shapiro–Wilk próba:    n > 5000 miatt nem futtatható (nézd a Q-Q plotot és a K-S próbát).\n")
  norm_p <- NA
}

# 2. Kolmogorov–Smirnov próba (normális eloszlásra; ismétlődő értékeknél figyelmeztethet):
# (Megjegyzés: becsült átlaggal/szórással pontosabb a nortest::lillie.test(x) Lilliefors-próba.)
ks <- suppressWarnings(ks.test(x, "pnorm", mean = mean(x), sd = sd(x)))
cat(sprintf("Kolmogorov–Smirnov:    D = %.4f | p-érték = %.4f\n", ks$statistic, ks$p.value))

if (is.na(norm_p)) norm_p <- ks$p.value

cat("\nGYORS ÉRTELMEZÉS:\n")
if (norm_p < 0.05) {
  cat("- A p-érték 0,05 alatti -> a változó SZIGNIFIKÁNSAN ELTÉR a normális eloszlástól.\n")
  cat("- Tipp: Nagy mintánál (n > 100) a teszt túl szigorú; mindig nézd meg a Q-Q plotot is!\n")
} else {
  cat("- A p-érték 0,05 feletti -> a változó NORMÁLIS ELOSZLÁSÚNAK tekinthető.\n")
}

# Ábrák egymás mellett: Hisztogram elméleti haranggörbével + Q-Q plot
par(mfrow = c(1, 2))

# 1. Hisztogram + normális sűrűségfüggvény:
hist(
  x, probability = TRUE, col = "lightblue", border = "white",
  main = paste("Hisztogram:", folyt_valtozo),
  xlab = folyt_valtozo, ylab = "Sűrűség"
)
curve(
  dnorm(x, mean = mean(x), sd = sd(x)),
  col = "darkred", lwd = 2, add = TRUE
)

# 2. Q-Q plot (ha a pontok a piros egyenesre simulnak, normális az eloszlás):
qqnorm(x, pch = 19, col = rgb(0.2, 0.4, 0.6, 0.6), main = paste("Q–Q plot:", folyt_valtozo))
qqline(x, col = "darkred", lwd = 2)

par(mfrow = c(1, 1)) # rajzterület visszaállítása