# ==============================================================================
# BÁZIS- ÉS LÁNCVISZONYSZÁMOK: MINDENFÉLE ÁTALAKÍTÁS (PARAMÉTERES SABLON — ALAP R)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# Időszakot jelölő oszlop neve (pl. "ev", "honap"):
ido_oszlop <- "ido_valtozo"

# Nyers értékek oszlopa (ha nyers adatból számolsz):
nyers_oszlop <- "nyers_valtozo"

# Meglévő bázis- és láncindex oszlopok nevei (ha kész indexeket alakítasz át):
bazis_oszlop <- "bazis_valtozo"
lanc_oszlop  <- "lanc_valtozo"

# A bemeneti indexeid százalékban vannak (pl. 115.2) vagy arányszámban (pl. 1.152)?
# TRUE = százalék (100% a bázis) | FALSE = arányszám (1.0 a bázis)
bemenet_szazalekban <- TRUE

# Melyik időszak legyen a bázis (a 100%-os viszonyítási alap)?
# (Írd pontosan úgy, ahogy az ido_oszlopban szerepel, pl. 2020 vagy "2020-Q1")
valasztott_bazis_ido <- 2020

# Bázisváltáshoz melyik legyen az ÚJ bázisidőszak?
uj_bazis_ido <- 2023

# Adatok időrendbe rendezése (láncindexnél kötelező!):
adatok <- adatok[order(adatok[[ido_oszlop]]), ]
n <- nrow(adatok)

# Segédfüggvény a százalék <-> arányszám konverzióhoz:
to_arany <- function(x) if (bemenet_szazalekban) x / 100 else x

# ==============================================================================
# 2. NYERS ADATSORBÓL -> BÁZISINDEX, LÁNCINDEX ÉS ÁTLAGOS ÜTEM (MÉRTANI ÁTLAG)
# ==============================================================================
y <- as.numeric(adatok[[nyers_oszlop]])
bazis_idx <- which(adatok[[ido_oszlop]] == valasztott_bazis_ido)[1]

# Bázisindex a választott időszakra (arányszám és %):
adatok$Bazis_arany <- y / y[bazis_idx]
adatok$Bazis_pct   <- round(adatok$Bazis_arany * 100, 2)
adatok$Bazis_valtozas_pct <- round((adatok$Bazis_arany - 1) * 100, 2)

# Láncindex (előző időszakhoz képest, az 1. sor mindig NA):
adatok$Lanc_arany <- c(NA, y[-1] / y[-n])
adatok$Lanc_pct   <- round(adatok$Lanc_arany * 100, 2)
adatok$Lanc_valtozas_pct <- round((adatok$Lanc_arany - 1) * 100, 2)

# Átlagos időszaki növekedési ütem (MÉRTANI ÁTLAG, nem számtani!):
atlagos_lanc_arany <- (y[n] / y[1])^(1 / (n - 1))
atlagos_novekedes_pct <- (atlagos_lanc_arany - 1) * 100

cat("\n--- 2. NYERS ADATBÓL SZÁMOLT BÁZIS- ÉS LÁNCINDEXEK ---\n")
print(adatok[, c(ido_oszlop, nyers_oszlop, "Bazis_pct", "Bazis_valtozas_pct",
                 "Lanc_pct", "Lanc_valtozas_pct")], row.names = FALSE)
cat(sprintf("\nÁtlagos időszaki dinamika (mértani átlag): %.2f%% (%+.2f%% / időszak)\n",
            atlagos_lanc_arany * 100, atlagos_novekedes_pct))

# ==============================================================================
# 3. BÁZISINDEXBŐL -> LÁNCINDEX (B_t / B_{t-1})
# ==============================================================================
B <- to_arany(as.numeric(adatok[[bazis_oszlop]]))

adatok$Lanc_bazisbol_arany <- c(NA, B[-1] / B[-n])
adatok$Lanc_bazisbol_pct   <- round(adatok$Lanc_bazisbol_arany * 100, 2)

cat("\n--- 3. BÁZISINDEXBŐL VISSZASZÁMOLT LÁNCINDEX ---\n")
print(adatok[, c(ido_oszlop, bazis_oszlop, "Lanc_bazisbol_pct")], row.names = FALSE)

# ==============================================================================
# 4. LÁNCINDEXBŐL -> BÁZISINDEX (LÁNCINDEXEK HALMOZOTT SZORZATA)
# ==============================================================================
# Megjegyzés: a 1. sorban a láncindex NA (vagy üres), azt a szorzáshoz 1-nek vesszük.
L <- to_arany(as.numeric(adatok[[lanc_oszlop]]))
L_tiszta <- ifelse(is.na(L), 1, L)

# Először az 1. időszakra vetített bázisindexet számoljuk ki:
bazis_elsohoz <- cumprod(L_tiszta)

# Majd átállítjuk a fent megadott valasztott_bazis_ido időszakra (100%-ra):
adatok$Bazis_lancbol_arany <- bazis_elsohoz / bazis_elsohoz[bazis_idx]
adatok$Bazis_lancbol_pct   <- round(adatok$Bazis_lancbol_arany * 100, 2)

# Átlagos ütem közvetlenül a láncindexekből (mértani átlag):
L_ervenyes <- L[!is.na(L)]
atlagos_lanc_L <- prod(L_ervenyes)^(1 / length(L_ervenyes))

cat("\n--- 4. LÁNCINDEXBŐL SZÁMOLT BÁZISINDEX (bázis =", valasztott_bazis_ido, ") ---\n")
print(adatok[, c(ido_oszlop, lanc_oszlop, "Bazis_lancbol_pct")], row.names = FALSE)
cat(sprintf("Átlagos láncindex (mértani átlag): %.2f%% (%+.2f%% / időszak)\n",
            atlagos_lanc_L * 100, (atlagos_lanc_L - 1) * 100))

# ==============================================================================
# 5. BÁZISVÁLTÁS (ÁTSOROLÁS ÚJ 100%-OS BÁZISRA)
# ==============================================================================
uj_idx <- which(adatok[[ido_oszlop]] == uj_bazis_ido)[1]

adatok$Bazis_uj_arany <- B / B[uj_idx]
adatok$Bazis_uj_pct   <- round(adatok$Bazis_uj_arany * 100, 2)

cat("\n--- 5. BÁZISVÁLTÁS (ÚJ BÁZIS =", uj_bazis_ido, "= 100%) ---\n")
print(adatok[, c(ido_oszlop, bazis_oszlop, "Bazis_uj_pct")], row.names = FALSE)

# ==============================================================================
# 6. NYERS ADATSOR VISSZASZÁMOLÁSA BÁZIS- VAGY LÁNCINDEXBŐL (+ 1 ISMERT ÉRTÉK)
# ==============================================================================
# Add meg egyetlen időszak ismert nyers értékét:
ismert_ido   <- 2022     # melyik időszak nyers értékét ismered?
ismert_ertek <- 150000   # mi a pontos nyers érték abban az időszakban?

ismert_idx <- which(adatok[[ido_oszlop]] == ismert_ido)[1]

# A) Ha bázisindexből számolod vissza:
adatok$Visszaszamolt_nyers_bazisbol <- round(ismert_ertek * (B / B[ismert_idx]), 2)

# B) Ha láncindexből számolod vissza (először bázisra hozva):
adatok$Visszaszamolt_nyers_lancbol  <- round(ismert_ertek * (bazis_elsohoz / bazis_elsohoz[ismert_idx]), 2)

cat("\n--- 6. VISSZASZÁMOLT NYERS ADATSOR ---\n")
print(adatok[, c(ido_oszlop, "Visszaszamolt_nyers_bazisbol",
                 "Visszaszamolt_nyers_lancbol")], row.names = FALSE)

# ==============================================================================
# 7. KÉT ELTÉRŐ BÁZISÚ INDEXSOR ÖSSZEKAPCSOLÁSA (LÁNCOSÍTÁS / SPLICING)
# ==============================================================================
# Használd ezt a blokkot, ha pl. van egy régi sorod (2015=100%, 2015–2020)
# és egy új sorod (2020=100%, 2020–2025), és egyetlen közös bázisra akarod hozni őket!

# --- Beállítások ehhez a blokkhoz ---
# regi_df <- regi_adathalmaz    # oszlopai: ido_oszlop, "regi_index"
# uj_df   <- uj_adathalmaz      # oszlopai: ido_oszlop, "uj_index"
# atfedes_ido <- 2020           # az az időszak, amelyik MINDEGYIK sorban szerepel

# Példa-függvény, amit bármelyik két adattáblán meghívhatsz:
osszekapcsol_indexsor <- function(regi_df, uj_df, ido_col, regi_col, uj_col, atfedes_ido) {
  r_val <- regi_df[[regi_col]][regi_df[[ido_col]] == atfedes_ido][1]
  u_val <- uj_df[[uj_col]][uj_df[[ido_col]] == atfedes_ido][1]
  szorzo <- r_val / u_val
  
  # 1. változat: Mindent a RÉGI bázisra hozunk:
  uj_regi_bazison <- uj_df[uj_df[[ido_col]] > atfedes_ido, , drop = FALSE]
  uj_regi_bazison$Kozos_regi_bazis <- uj_regi_bazison[[uj_col]] * szorzo
  
  regi_resz <- data.frame(
    Ido = regi_df[[ido_col]],
    Kozos_regi_bazis = regi_df[[regi_col]]
  )
  uj_resz <- data.frame(
    Ido = uj_regi_bazison[[ido_col]],
    Kozos_regi_bazis = uj_regi_bazison$Kozos_regi_bazis
  )
  egyesitett <- rbind(regi_resz, uj_resz)
  
  # 2. változat: Mindent az ÚJ bázisra hozunk (bázisváltással):
  egyesitett$Kozos_uj_bazis <- round(egyesitett$Kozos_regi_bazis / szorzo, 2)
  egyesitett$Kozos_regi_bazis <- round(egyesitett$Kozos_regi_bazis, 2)
  
  return(egyesitett)
}

# Meghívás példája (vedd ki a #-t, ha két táblát kapcsolsz össze):
# egyesitett_sor <- osszekapcsol_indexsor(
#   regi_df = regi_adathalmaz, uj_df = uj_adathalmaz,
#   ido_col = "ido_valtozo", regi_col = "regi_index_oszlop",
#   uj_col = "uj_index_oszlop", atfedes_ido = 2020
# )
# print(egyesitett_sor)