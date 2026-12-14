# ==============================================================================
# KITAGAWA-FÉLE STANDARDIZÁLÁS: KÜLÖNBSÉGINDEX ÉS HÁNYADOSINDEX
# (1 vagy több standardizáló változóra is működik, külső csomag nélkül)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A vizsgált numerikus célváltozó (Y, pl. bér, pontszám, vagy 0/1 arány):
celvaltozo <- "celvaltozo_neve"

# A két csoportot elválasztó változó neve (pl. nem, év, régió):
csoportvaltozo <- "csoportvaltozo_neve"

# Pontosan melyik két értéket hasonlítsuk össze?
# A különbség: csoport_1 - csoport_0 | A hányados: csoport_1 / csoport_0
csoport_1 <- "targycsoport_erteke"   # pl. "2025" vagy "Férfi" vagy 1
csoport_0 <- "baziscsoport_erteke"   # pl. "2020" vagy "Nő"    vagy 0

# A standardizáló (kategória) változó(k) neve(i) — lehet 1 vagy több is!
standardizalo_valtozok <- c("valtozonev1", "valtozonev2")
# Ha csak egyre standardizálsz: c("valtozonev1")

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS KOMBINÁLT CELLÁK KIALAKÍTÁSA
# ==============================================================================
osszes_valtozo <- c(celvaltozo, csoportvaltozo, standardizalo_valtozok)
k_adat <- adatok[adatok[[csoportvaltozo]] %in% c(csoport_1, csoport_0), osszes_valtozo]
k_adat <- k_adat[complete.cases(k_adat), ]

# Kombinált alcsoport (cella) létrehozása 1 vagy több standardizáló változóból:
if (length(standardizalo_valtozok) == 1) {
  k_adat$Cella <- as.character(k_adat[[standardizalo_valtozok]])
} else {
  k_adat$Cella <- apply(k_adat[, standardizalo_valtozok, drop = FALSE], 1, paste, collapse = " | ")
}

# Adatok szétválasztása a két csoportra:
g1 <- k_adat[k_adat[[csoportvaltozo]] == csoport_1, ]
g0 <- k_adat[k_adat[[csoportvaltozo]] == csoport_0, ]

# Cellánkénti létszámok és részátlagok számítása:
stat_1 <- data.frame(
  Cella = names(tapply(g1[[celvaltozo]], g1$Cella, mean)),
  n1    = as.numeric(tapply(g1[[celvaltozo]], g1$Cella, length)),
  y1    = as.numeric(tapply(g1[[celvaltozo]], g1$Cella, mean))
)
stat_0 <- data.frame(
  Cella = names(tapply(g0[[celvaltozo]], g0$Cella, mean)),
  n0    = as.numeric(tapply(g0[[celvaltozo]], g0$Cella, length)),
  y0    = as.numeric(tapply(g0[[celvaltozo]], g0$Cella, mean))
)

cella_tabla <- merge(stat_1, stat_0, by = "Cella", all = TRUE)

# Üres cellák ellenőrzése (több változónál gyakori buktató!):
ures_cellak <- cella_tabla$Cella[is.na(cella_tabla$n1) | is.na(cella_tabla$n0)]
if (length(ures_cellak) > 0) {
  warning(
    "FIGYELEM! Az alábbi alcsoport(ok) hiányoznak az egyik csoportból, ezért ki lettek szűrve ",
    "(érdemes összevonni a ritka kategóriákat): ",
    paste(ures_cellak, collapse = ", ")
  )
  cella_tabla <- cella_tabla[!is.na(cella_tabla$n1) & !is.na(cella_tabla$n0), ]
}

# Összetételi arányok (p1, p0) és Kitagawa-féle átlagsúlyok (p_atlag, y_atlag):
cella_tabla$p1 <- cella_tabla$n1 / sum(cella_tabla$n1)
cella_tabla$p0 <- cella_tabla$n0 / sum(cella_tabla$n0)
cella_tabla$p_atlag <- (cella_tabla$p1 + cella_tabla$p0) / 2
cella_tabla$y_atlag <- (cella_tabla$y1 + cella_tabla$y0) / 2

# ==============================================================================
# 3. SZÁMÍTÁSOK: KÜLÖNBSÉGINDEX ÉS HÁNYADOSINDEX
# ==============================================================================
# Nyers főátlagok:
Y1 <- sum(cella_tabla$p1 * cella_tabla$y1)
Y0 <- sum(cella_tabla$p0 * cella_tabla$y0)

# Kitagawa-standardizált főátlagok (a két csoport közös átlagos összetételével):
Y1_kitagawa_std <- sum(cella_tabla$p_atlag * cella_tabla$y1)
Y0_kitagawa_std <- sum(cella_tabla$p_atlag * cella_tabla$y0)

# A) KÜLÖNBSÉGINDEX (ADDITÍV KITAGAWA-FELBONTÁS):
cella_tabla$Reszatlag_hozzajarulas  <- (cella_tabla$y1 - cella_tabla$y0) * cella_tabla$p_atlag
cella_tabla$Osszetetel_hozzajarulas <- (cella_tabla$p1 - cella_tabla$p0) * cella_tabla$y_atlag

teljes_kulonbseg <- Y1 - Y0
reszatlag_hatas  <- sum(cella_tabla$Reszatlag_hozzajarulas)
osszetetel_hatas <- sum(cella_tabla$Osszetetel_hozzajarulas)

# B) HÁNYADOSINDEX (SZIMMETRIKUS / FISHER-TÍPUSÚ MULTIPLIKATÍV FELBONTÁS):
# Teljesen bázisfüggetlen, és pontosan teljesül rá: Főátlagindex = Részátlagindex * Összetételindex
Y1_std0 <- sum(cella_tabla$p0 * cella_tabla$y1) # 1-es ráták a 0-s összetétellel
Y0_std1 <- sum(cella_tabla$p1 * cella_tabla$y0) # 0-s ráták az 1-es összetétellel

foatlag_index    <- Y1 / Y0
reszatlag_index  <- sqrt((Y1_std0 / Y0) * (Y1 / Y0_std1))
osszetetel_index <- sqrt((Y1 / Y1_std0) * (Y0_std1 / Y0))

# ==============================================================================
# 4. JÓL KIOLVASHATÓ EREDMÉNYEK KIÍRÁSA
# ==============================================================================
cat("\n====================================================================\n")
cat("  KITAGAWA-FÉLE STANDARDIZÁLÁS ÉS FELBONTÁS EREDMÉNYEI\n")
cat("  Összehasonlítás:", csoport_1, "(tárgy) vs.", csoport_0, "(bázis)\n")
cat("  Standardizáló változó(k):", paste(standardizalo_valtozok, collapse = ", "), "\n")
cat("====================================================================\n\n")

# 1. táblázat: Nyers és standardizált főátlagok
atlag_tabla <- data.frame(
  Csoport = c(paste0(csoport_1, " (tárgy)"), paste0(csoport_0, " (bázis)")),
  Letszam = c(sum(cella_tabla$n1), sum(cella_tabla$n0)),
  Nyers_foatlag = round(c(Y1, Y0), 3),
  Kitagawa_standardizalt_atlag = round(c(Y1_kitagawa_std, Y0_kitagawa_std), 3)
)
cat("1. NYERS ÉS STANDARDIZÁLT FŐÁTLAGOK:\n")
print(atlag_tabla, row.names = FALSE)

# 2. táblázat: Különbségindex (Additív felbontás)
kulonbseg_tabla <- data.frame(
  Komponens = c(
    "Teljes különbség (Tárgy - Bázis)",
    "  -> Részátlag-hatás (valódi szintkülönbség)",
    "  -> Összetétel-hatás (struktúraeltérés)"
  ),
  Ertek = round(c(teljes_kulonbseg, reszatlag_hatas, osszetetel_hatas), 3),
  Megoszlas_szazalek = round(c(
    100,
    (reszatlag_hatas / teljes_kulonbseg) * 100,
    (osszetetel_hatas / teljes_kulonbseg) * 100
  ), 1)
)
cat("\n2. KÜLÖNBSÉGINDEX (ADDITÍV FELBONTÁS: Részátlag + Összetétel = Teljes):\n")
print(kulonbseg_tabla, row.names = FALSE)

# 3. táblázat: Hányadosindex (Multiplikatív felbontás)
hanyados_tabla <- data.frame(
  Index = c(
    "Főátlagindex (Tárgy / Bázis)",
    "  -> Részátlagindex (standardizált index)",
    "  -> Összetételindex (kompozícióindex)"
  ),
  Aranyszam = round(c(foatlag_index, reszatlag_index, osszetetel_index), 4),
  Szazalek = paste0(round(c(foatlag_index, reszatlag_index, osszetetel_index) * 100, 1), "%"),
  Elteres_100_tol = sprintf("%+.1f%%", (c(foatlag_index, reszatlag_index, osszetetel_index) - 1) * 100)
)
cat("\n3. HÁNYADOSINDEX (MULTIPLIKATÍV FELBONTÁS: Részátlag * Összetétel = Főátlag):\n")
print(hanyados_tabla, row.names = FALSE)

# 4. táblázat: Részletes (alcsoportonkénti) hozzájárulások
reszletes_tabla <- data.frame(
  Alcsoport = cella_tabla$Cella,
  Arany_1_pct = round(cella_tabla$p1 * 100, 1),
  Arany_0_pct = round(cella_tabla$p0 * 100, 1),
  Atlag_1 = round(cella_tabla$y1, 2),
  Atlag_0 = round(cella_tabla$y0, 2),
  Reszatlag_hatas = round(cella_tabla$Reszatlag_hozzajarulas, 3),
  Osszetetel_hatas = round(cella_tabla$Osszetetel_hozzajarulas, 3)
)
cat("\n4. ALCSOPORTONKÉNTI (CELLÁNKÉNTI) BONTÁS:\n")
print(reszletes_tabla, row.names = FALSE)

# 5. Kész szöveges összefoglaló a gyors kiolvasáshoz
cat("\n--------------------------------------------------------------------\n")
cat("GYORS SZÖVEGES ÉRTELMEZÉS:\n")
cat(sprintf(
  "- A nyers főátlag %.3f egységgel (%+.1f%%) tér el a %s csoportban a %s csoporthoz képest.\n",
  teljes_kulonbseg, (foatlag_index - 1) * 100, csoport_1, csoport_0
))
cat(sprintf(
  "- Ebből a VALÓDI SZINTKÜLÖNBSÉG (részátlag-hatás): %+.3f egység (%+.1f%%), ami a teljes különbség %.1f%%-a.\n",
  reszatlag_hatas, (reszatlag_index - 1) * 100, (reszatlag_hatas / teljes_kulonbseg) * 100
))
cat(sprintf(
  "- Az ÖSSZETÉTEL-HATÁS (eltérő megoszlás miatt): %+.3f egység (%+.1f%%), ami a teljes különbség %.1f%%-a.\n",
  osszetetel_hatas, (osszetetel_index - 1) * 100, (osszetetel_hatas / teljes_kulonbseg) * 100
))
cat("--------------------------------------------------------------------\n")