# ==============================================================================
# ÖSSZETETT INDEXEK: ÉRTÉK-, ÁR- ÉS VOLUMENINDEXEK (LASPEYRES, PAASCHE, FISHER)
# (Időbeli és kétoldalú területi összehasonlításra is működik, alap R-ben)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A termékeket / árucikkeket megnevező oszlop:
termek_oszlop <- "termek_valtozo"

# Bázisidőszak (vagy bázisország / B terület) árai és mennyiségei (0-s index):
p0_oszlop <- "bazis_ar_valtozo"
q0_oszlop <- "bazis_mennyiseg_valtozo"

# Tárgyidőszak (vagy tárgyország / A terület) árai és mennyiségei (1-es index):
p1_oszlop <- "targy_ar_valtozo"
q1_oszlop <- "targy_mennyiseg_valtozo"

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS ALAPÖSSZEGEK (FORGALMAK)
# ==============================================================================
szukseges <- c(termek_oszlop, p0_oszlop, q0_oszlop, p1_oszlop, q1_oszlop)
idx_adat <- adatok[complete.cases(adatok[, szukseges]), szukseges]

p0 <- as.numeric(idx_adat[[p0_oszlop]])
q0 <- as.numeric(idx_adat[[q0_oszlop]])
p1 <- as.numeric(idx_adat[[p1_oszlop]])
q1 <- as.numeric(idx_adat[[q1_oszlop]])

# A négy kulcsfontosságú összeg:
V0  <- sum(p0 * q0) # Bázisidőszaki tényleges forgalom (sum p0*q0)
V1  <- sum(p1 * q1) # Tárgyidőszaki tényleges forgalom (sum p1*q1)
V10 <- sum(p1 * q0) # Fiktív forgalom: tárgyár × bázis mennyiség (sum p1*q0)
V01 <- sum(p0 * q1) # Fiktív forgalom: bázisár × tárgy mennyiség (sum p0*q1)

# ==============================================================================
# 3. EGYEDI (TERMÉKENKÉNTI) INDEXEK
# ==============================================================================
egyedi_tabla <- data.frame(
  Termek = idx_adat[[termek_oszlop]],
  Ertek_0 = round(p0 * q0, 2),
  Ertek_1 = round(p1 * q1, 2),
  Egyedi_arindex_pct = round((p1 / p0) * 100, 1),
  Egyedi_volumenindex_pct = round((q1 / q0) * 100, 1),
  Egyedi_ertekindex_pct = round(((p1 * q1) / (p0 * q0)) * 100, 1)
)

# ==============================================================================
# 4. ÖSSZETETT INDEXEK SZÁMÍTÁSA
# ==============================================================================
# Értékindex (teljes forgalomváltozás):
Iv <- V1 / V0

# Árindexek (Ip):
Ip_Laspeyres <- V10 / V0                        # bázis mennyiségekkel súlyozva
Ip_Paasche   <- V1  / V01                       # tárgy mennyiségekkel súlyozva
Ip_Fisher    <- sqrt(Ip_Laspeyres * Ip_Paasche) # a kettő mértani átlaga

# Volumenindexek (Iq):
Iq_Laspeyres <- V01 / V0                        # bázis árakkal súlyozva
Iq_Paasche   <- V1  / V10                       # tárgy árakkal súlyozva
Iq_Fisher    <- sqrt(Iq_Laspeyres * Iq_Paasche) # a kettő mértani átlaga

# ==============================================================================
# 5. ABSZOLÚT FORGALOMVÁLTOZÁS FELBONTÁSA (ÁRHATÁS + VOLUMENHATÁS)
# ==============================================================================
delta_V <- V1 - V0

# 1. bontás (Laspeyres-ár + Paasche-volumen párja):
arhatas_q0   <- V10 - V0  # bázis mennyiség mellett az árváltozás hatása
volhatas_p1  <- V1 - V10  # tárgy árak mellett a mennyiségváltozás hatása

# 2. bontás (Paasche-ár + Laspeyres-volumen párja):
arhatas_q1   <- V1 - V01  # tárgy mennyiség mellett az árváltozás hatása
volhatas_p0  <- V01 - V0  # bázis árak mellett a mennyiségváltozás hatása

# ==============================================================================
# 6. JÓL KIOLVASHATÓ EREDMÉNYEK KIÍRÁSA
# ==============================================================================
cat("\n====================================================================\n")
cat("  ÖSSZETETT INDEXEK EREDMÉNYEI (LASPEYRES, PAASCHE, FISHER)\n")
cat("====================================================================\n\n")

cat("1. EGYEDI (TERMÉKENKÉNTI) INDEXEK:\n")
print(egyedi_tabla, row.names = FALSE)

# Összefoglaló táblázat a fő indexekről:
index_nevek <- c(
  "Értékindex (Iv)",
  "Árindex — Laspeyres (Ip_0, bázis súly)",
  "Árindex — Paasche   (Ip_1, tárgy súly)",
  "Árindex — Fisher    (Ip_F, mértani átlag)",
  "Volumenindex — Laspeyres (Iq_0, bázis súly)",
  "Volumenindex — Paasche   (Iq_1, tárgy súly)",
  "Volumenindex — Fisher    (Iq_F, mértani átlag)"
)
index_ertekek <- c(Iv, Ip_Laspeyres, Ip_Paasche, Ip_Fisher,
                   Iq_Laspeyres, Iq_Paasche, Iq_Fisher)

osszefoglalo_tabla <- data.frame(
  Index = index_nevek,
  Aranyszam = round(index_ertekek, 4),
  Szazalek = paste0(round(index_ertekek * 100, 2), "%"),
  Valtozas = sprintf("%+.2f%%", (index_ertekek - 1) * 100)
)

cat("\n2. ÖSSZETETT ÉRTÉK-, ÁR- ÉS VOLUMENINDEXEK:\n")
print(osszefoglalo_tabla, row.names = FALSE)

# Összefüggés-ellenőrzés (Értékindex = Árindex * Volumenindex):
cat("\n3. ÖSSZEFÜGGÉSEK ELLENŐRZÉSE (Iv = Ip * Iq):\n")
cat(sprintf("   - Ip(Laspeyres) * Iq(Paasche) = %.4f  (Iv = %.4f)\n",
            Ip_Laspeyres * Iq_Paasche, Iv))
cat(sprintf("   - Ip(Paasche) * Iq(Laspeyres) = %.4f  (Iv = %.4f)\n",
            Ip_Paasche * Iq_Laspeyres, Iv))
cat(sprintf("   - Ip(Fisher) * Iq(Fisher)     = %.4f  (Iv = %.4f)\n",
            Ip_Fisher * Iq_Fisher, Iv))

# Abszolút forgalomváltozás felbontása:
abszolut_tabla <- data.frame(
  Bontas_tipusa = c(
    "Teljes forgalomváltozás (V1 - V0)",
    "A) Árhatás (bázis mennyiséggel, p1q0 - p0q0)",
    "A) Volumenhatás (tárgy árral, p1q1 - p1q0)",
    "B) Árhatás (tárgy mennyiséggel, p1q1 - p0q1)",
    "B) Volumenhatás (bázis árral, p0q1 - p0q0)"
  ),
  Ertek = round(c(delta_V, arhatas_q0, volhatas_p1, arhatas_q1, volhatas_p0), 2),
  Arany_szazalek = round(c(
    100,
    (arhatas_q0 / delta_V) * 100,
    (volhatas_p1 / delta_V) * 100,
    (arhatas_q1 / delta_V) * 100,
    (volhatas_p0 / delta_V) * 100
  ), 1)
)

cat("\n4. ABSZOLÚT FORGALOMVÁLTOZÁS FELBONTÁSA (A és B pár is pontosan összeadódik):\n")
print(abszolut_tabla, row.names = FALSE)

# Kész szöveges összefoglaló (Fisher-indexek alapján):
cat("\n--------------------------------------------------------------------\n")
cat("GYORS SZÖVEGES ÉRTELMEZÉS:\n")
cat(sprintf(
  "- A teljes forgalom %.2f-ről %.2f-re (%+.2f egységgel, azaz %+.2f%%-kal) változott.\n",
  V0, V1, delta_V, (Iv - 1) * 100
))
cat(sprintf(
  "- A Fisher-féle árindex alapján az árak átlagosan %+.2f%%-kal változtak (Laspeyres: %+.2f%%, Paasche: %+.2f%%).\n",
  (Ip_Fisher - 1) * 100, (Ip_Laspeyres - 1) * 100, (Ip_Paasche - 1) * 100
))
cat(sprintf(
  "- A Fisher-féle volumenindex alapján az értékesített mennyiség átlagosan %+.2f%%-kal változott (Laspeyres: %+.2f%%, Paasche: %+.2f%%).\n",
  (Iq_Fisher - 1) * 100, (Iq_Laspeyres - 1) * 100, (Iq_Paasche - 1) * 100
))
cat("--------------------------------------------------------------------\n")