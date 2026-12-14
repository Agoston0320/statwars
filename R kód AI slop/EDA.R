# ==============================================================================
# TELJES EDA (FELTÁRÓ ADATELEMZÉS) ÉS ADATTISZTÍTÁS (PARAMÉTERES SABLON — ALAP R)
# ==============================================================================
# OPCIONÁLIS EGYSOROS CSOMAGOK (ha telepítve vannak, 1 sorban is mindent rajzolnak):
# install.packages(c("skimr", "DataExplorer", "psych"))
# skimr::skim(adathalmaz_neve)
# DataExplorer::plot_missing(adathalmaz_neve)
# DataExplorer::plot_histogram(adathalmaz_neve)
# DataExplorer::plot_bar(adathalmaz_neve)
# psych::pairs.panels(adathalmaz_neve[, sapply(adathalmaz_neve, is.numeric)])

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# Opcionális: azonosító (ID) oszlopok, amiket NE vegyen bele az eloszlásokba/korrelációba:
# (Ha nincs ilyen, hagyd üresen: c())
id_oszlopok <- c("id_valtozo")

# Opcionális: numerikusan tárolt oszlopok, amik valójában KATEGÓRIÁK (pl. kódok 1/2/3):
# (Ha nincs ilyen, hagyd üresen: c())
kategoria_kent_kezelendo <- c("kod_valtozonev")

# Max. hány kategóriát rajzoljon ki egy kategória-változónál (a túl sok szint elkerülésére):
max_kat_abra <- 10

# ==============================================================================
# 2. ÁLTALÁNOS ÁTTEKINTÉS, ADATTÍPUSOK, DUPLIKÁTUMOK, KONSTANS OSZLOPOK
# ==============================================================================
elemzendo <- adatok[, setdiff(names(adatok), id_oszlopok), drop = FALSE]

for (k in intersect(kategoria_kent_kezelendo, names(elemzendo))) {
  elemzendo[[k]] <- as.factor(elemzendo[[k]])
}

# Változók automatikus szétválogatása numerikusra és kategoriálisra:
num_nevek <- names(elemzendo)[sapply(elemzendo, is.numeric)]
kat_nevek <- names(elemzendo)[sapply(elemzendo, function(x) is.factor(x) || is.character(x) || is.logical(x))]

# Konstans (0 varianciás / 1 egyedi értékes) oszlopok keresése:
konstans_oszlopok <- names(elemzendo)[sapply(elemzendo, function(x) length(unique(x[!is.na(x)])) <= 1)]

cat("\n====================================================================\n")
cat("  1. ADATHALMAZ ÁTTEKINTÉSE\n")
cat("====================================================================\n")
cat("Sorok (megfigyelések) száma:       ", nrow(adatok), "\n")
cat("Oszlopok száma (összes / elemzett):", ncol(adatok), "/", ncol(elemzendo), "\n")
cat("Numerikus változók száma:          ", length(num_nevek), "\n")
cat("Kategoriális változók száma:       ", length(kat_nevek), "\n")
cat("Teljesen duplikált sorok száma:    ", sum(duplicated(adatok)), "\n")
cat("Teljes sorok (0 db NA) száma:      ", sum(complete.cases(elemzendo)),
    sprintf("(%.1f%%)\n", mean(complete.cases(elemzendo)) * 100))
if (length(konstans_oszlopok) > 0) {
  cat("FIGYELEM! Konstans (0 varianciás) oszlopok:", paste(konstans_oszlopok, collapse = ", "), "\n")
}

cat("\n--- VÁLTOZÓK TÍPUSA ÉS EGYEDI ÉRTÉKEK SZÁMA ---\n")
tipus_tabla <- data.frame(
  Valtozo = names(elemzendo),
  Tipus = sapply(elemzendo, function(x) class(x)[1]),
  Egyedi_ertekek = sapply(elemzendo, function(x) length(unique(x[!is.na(x)]))),
  row.names = NULL
)
print(tipus_tabla, row.names = FALSE)

# ==============================================================================
# 3. HIÁNYZÓ ADATOK (NA) VIZSGÁLATA + ÁBRA
# ==============================================================================
na_db  <- colSums(is.na(elemzendo))
na_pct <- round((na_db / nrow(elemzendo)) * 100, 2)

na_tabla <- data.frame(
  Valtozo = names(na_db),
  NA_db = as.numeric(na_db),
  NA_szazalek = as.numeric(na_pct),
  Ervenyes_db = nrow(elemzendo) - as.numeric(na_db),
  row.names = NULL
)
na_tabla <- na_tabla[order(-na_tabla$NA_db), ]

cat("\n====================================================================\n")
cat("  2. HIÁNYZÓ ADATOK (NA) OSZLOPONKÉNT\n")
cat("====================================================================\n")
print(na_tabla, row.names = FALSE)

# NA-k ábrázolása (csak ha van legalább 1 hiányzó érték):
if (any(na_db > 0)) {
  na_van <- na_tabla[na_tabla$NA_db > 0, ]
  par(mar = c(5, 8, 4, 2))
  barplot(
    rev(na_van$NA_szazalek),
    names.arg = rev(na_van$Valtozo),
    horiz = TRUE, las = 1,
    col = "tomato3", border = NA,
    xlab = "Hiányzó értékek aránya (%)",
    main = "Hiányzó adatok (NA) aránya változónként"
  )
  par(mar = c(5, 4, 4, 2) + 0.1)
} else {
  cat("Szuper: egyetlen hiányzó adat (NA) sincs az elemzett oszlopokban!\n")
}

# ==============================================================================
# 4. LEÍRÓ STATISZTIKÁK MINDEN VÁLTOZÓRA (NUMERIKUS + KATEGORIÁLIS)
# ==============================================================================
# A) Numerikus változók (átlag, szórás, kvantilisek, ferdeség, IQR-outlierek száma):
if (length(num_nevek) > 0) {
  num_leiro <- do.call(rbind, lapply(num_nevek, function(v) {
    x <- elemzendo[[v]]
    xv <- x[!is.na(x)]
    if (length(xv) == 0) {
      return(data.frame(Valtozo = v, n = 0, NA_db = length(x), Atlag = NA, SD = NA,
                        Min = NA, Q1 = NA, Median = NA, Q3 = NA, Max = NA,
                        Ferdeseg = NA, Outlier_db = NA))
    }
    q <- quantile(xv, probs = c(0.25, 0.50, 0.75))
    iqr_val <- q[3] - q[1]
    out_db  <- sum(xv < (q[1] - 1.5 * iqr_val) | xv > (q[3] + 1.5 * iqr_val))
    s <- sd(xv)
    ferd <- if (!is.na(s) && s > 0 && length(xv) >= 3) mean(((xv - mean(xv)) / s)^3) else NA
    
    data.frame(
      Valtozo = v,
      n = length(xv),
      NA_db = sum(is.na(x)),
      Atlag = round(mean(xv), 2),
      SD = round(s, 2),
      Min = round(min(xv), 2),
      Q1 = round(q[1], 2),
      Median = round(q[2], 2),
      Q3 = round(q[3], 2),
      Max = round(max(xv), 2),
      Ferdeseg = round(ferd, 2),
      Outlier_db = out_db,
      row.names = NULL
    )
  }))
  
  cat("\n====================================================================\n")
  cat("  3A. LEÍRÓ STATISZTIKÁK — NUMERIKUS VÁLTOZÓK\n")
  cat("  (Ferdeseg: |érték| > 1 erősen ferde | Outlier_db: 1.5*IQR szabály)\n")
  cat("====================================================================\n")
  print(num_leiro, row.names = FALSE)
}

# B) Kategoriális változók (szintek száma, módusz, top arány, részletes bontás):
if (length(kat_nevek) > 0) {
  kat_leiro <- do.call(rbind, lapply(kat_nevek, function(v) {
    x <- elemzendo[[v]]
    xv <- x[!is.na(x)]
    tab <- sort(table(xv), decreasing = TRUE)
    modusz <- if (length(tab) > 0) names(tab)[1] else NA
    modusz_pct <- if (length(tab) > 0) round(as.numeric(tab[1]) / length(xv) * 100, 1) else NA
    data.frame(
      Valtozo = v,
      n = length(xv),
      NA_db = sum(is.na(x)),
      Kategoriak_szama = length(tab),
      Modusz = modusz,
      Modusz_pct = modusz_pct,
      Ritka_kat_5_alatt = sum(tab < 5),
      row.names = NULL
    )
  }))
  
  cat("\n====================================================================\n")
  cat("  3B. LEÍRÓ STATISZTIKÁK — KATEGORIÁLIS VÁLTOZÓK\n")
  cat("====================================================================\n")
  print(kat_leiro, row.names = FALSE)
  
  cat("\n--- KATEGÓRIÁK RÉSZLETES MEGOSZLÁSA (%) ---\n")
  for (v in kat_nevek) {
    tab <- sort(table(elemzendo[[v]], useNA = "ifany"), decreasing = TRUE)
    pct <- round(prop.table(tab) * 100, 1)
    cat("\n*", v, "*:\n")
    print(data.frame(Kategoria = names(tab), Darab = as.numeric(tab), Szazalek = as.numeric(pct)),
          row.names = FALSE)
  }
}

# ==============================================================================
# 5. ÖSSZES NUMERIKUS VÁLTOZÓ ELOSZLÁSA (HISZTOGRAMOK + BOXPLOTOK)
# ==============================================================================
if (length(num_nevek) > 0) {
  # A) Hisztogramok rácsban (minden numerikus változó egyetlen ábrán):
  par(mfrow = n2mfrow(length(num_nevek)), mar = c(4, 3, 3, 1))
  for (v in num_nevek) {
    xv <- elemzendo[[v]][!is.na(elemzendo[[v]])]
    if (length(unique(xv)) > 1) {
      hist(xv, col = "steelblue3", border = "white", main = v, xlab = "", ylab = "Gyakoriság")
      abline(v = mean(xv), col = "darkred", lwd = 2, lty = 2)
      abline(v = median(xv), col = "darkgreen", lwd = 2, lty = 1)
    } else {
      plot.new(); title(paste(v, "(konstans)"))
    }
  }
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  
  # B) Boxplotok rácsban (kiugró értékek vizuális felderítése):
  par(mfrow = n2mfrow(length(num_nevek)), mar = c(3, 3, 3, 1))
  for (v in num_nevek) {
    xv <- elemzendo[[v]][!is.na(elemzendo[[v]])]
    if (length(xv) > 0) {
      boxplot(xv, col = "lightblue", border = "steelblue4", main = v, horizontal = TRUE)
    }
  }
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
}

# ==============================================================================
# 6. ÖSSZES KATEGORIÁLIS VÁLTOZÓ ELOSZLÁSA (OSZLOPDIAGRAMOK)
# ==============================================================================
if (length(kat_nevek) > 0) {
  par(mfrow = n2mfrow(length(kat_nevek)), mar = c(6, 4, 3, 1))
  for (v in kat_nevek) {
    tab <- sort(table(elemzendo[[v]]), decreasing = TRUE)
    cim <- v
    if (length(tab) > max_kat_abra) {
      tab <- head(tab, max_kat_abra)
      cim <- paste0(v, " (Top ", max_kat_abra, ")")
    }
    barplot(tab, col = "darkseagreen3", border = "white", las = 2, main = cim, ylab = "Darab")
  }
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
}

# ==============================================================================
# 7. PONTDIAGRAM-MÁTRIX MINDEN NUMERIKUS VÁLTOZÓ KÖZÖTT (EGYSOROS ALAP R)
# ==============================================================================
# Kiszűrjük a 0 varianciás numerikus oszlopokat:
num_aktiv <- num_nevek[sapply(elemzendo[, num_nevek, drop = FALSE],
                              function(x) sd(x, na.rm = TRUE) > 0)]

if (length(num_aktiv) >= 2) {
  num_adat <- elemzendo[, num_aktiv, drop = FALSE]
  
  # Ha túl sok numerikus változód van (>10), érdemes csak az első 8-10-et ábrázolni:
  if (ncol(num_adat) > 10) {
    cat("\nMegjegyzés: 10-nél több numerikus változó van, a pontdiagram az első 10-et mutatja.\n")
    pairs_adat <- num_adat[, 1:10]
  } else {
    pairs_adat <- num_adat
  }
  
  # AZ EGYSOROS PONTDIAGRAM-MÁTRIX (piros trendvonallal kiegészítve):
  pairs(
    pairs_adat,
    lower.panel = panel.smooth,
    pch = 19,
    col = rgb(0.2, 0.4, 0.6, 0.45),
    main = "Pontdiagram-mátrix (minden numerikus változópárra)"
  )
  
  # ============================================================================
  # 8. KORRELÁCIÓS MÁTRIX (PEARSON ÉS SPEARMAN) + HŐTÉRKÉP
  # ============================================================================
  kor_pearson  <- round(cor(num_adat, use = "pairwise.complete.obs", method = "pearson"), 3)
  kor_spearman <- round(cor(num_adat, use = "pairwise.complete.obs", method = "spearman"), 3)
  
  cat("\n====================================================================\n")
  cat("  4. PEARSON KORRELÁCIÓS MÁTRIX\n")
  cat("====================================================================\n")
  print(kor_pearson)
  
  cat("\n====================================================================\n")
  cat("  5. SPEARMAN KORRELÁCIÓS MÁTRIX\n")
  cat("====================================================================\n")
  print(kor_spearman)
  
  # Hőtérkép a Pearson korrelációhoz:
  k <- ncol(kor_pearson)
  szinek <- colorRampPalette(c("#B2182B", "white", "#2166AC"))(100)
  par(mar = c(6, 6, 3, 1))
  image(1:k, 1:k, t(kor_pearson[k:1, , drop = FALSE]),
        col = szinek, zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "",
        main = "Korrelációs hőtérkép (Pearson r)")
  axis(1, at = 1:k, labels = colnames(kor_pearson), las = 2, tick = FALSE, cex.axis = 0.85)
  axis(2, at = 1:k, labels = rev(rownames(kor_pearson)), las = 2, tick = FALSE, cex.axis = 0.85)
  box()
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      val <- kor_pearson[i, j]
      text(j, k - i + 1, labels = sprintf("%.2f", val),
           col = ifelse(abs(val) > 0.6, "white", "black"), cex = 0.8, font = 2)
    }
  }
  par(mar = c(5, 4, 4, 2) + 0.1)
}