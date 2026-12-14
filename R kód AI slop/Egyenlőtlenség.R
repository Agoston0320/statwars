# ==============================================================================
# EGYENLŐTLENSÉGI ÉS KONCENTRÁCIÓS MUTATÓK (PARAMÉTERES SABLON — ALAP R)
# ==============================================================================

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A vizsgált numerikus változó neve (pl. jövedelem, bér, árbevétel):
vizsgalt_valtozo <- "valtozonev"

# A Theil-index felbontásához használt csoportosító változó neve (pl. régió, nem, iparág):
# (Ha nem akarsz csoportos felbontást, írd ide: NULL)
csoportvaltozo <- "csoportvaltozo_neve"

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS ELLENŐRZÉSE
# ==============================================================================
if (!is.null(csoportvaltozo)) {
  teljes <- complete.cases(adatok[, c(vizsgalt_valtozo, csoportvaltozo)])
  egyenl_adat <- adatok[teljes, c(vizsgalt_valtozo, csoportvaltozo)]
} else {
  teljes <- !is.na(adatok[[vizsgalt_valtozo]])
  egyenl_adat <- adatok[teljes, vizsgalt_valtozo, drop = FALSE]
}

x <- as.numeric(egyenl_adat[[vizsgalt_valtozo]])

# Negatív értékek szűrése (az egyenlőtlenségi mutatók nem értelmezhetők negatív számokra):
if (any(x < 0)) {
  warning("FIGYELEM! Negatív értékek találhatók a változóban, ezek ki lettek szűrve!")
  egyenl_adat <- egyenl_adat[x >= 0, , drop = FALSE]
  x <- x[x >= 0]
}

n <- length(x)
x_rendezett <- sort(x)
osszeg <- sum(x_rendezett)

# ==============================================================================
# 3. ALAPMUTATÓK: GINI, S80/S20, PALMA-RÁTA, HHI
# ==============================================================================
# A) Gini-együttható (0 = teljes egyenlőség, 1 = teljes egyenlőtlenség):
i <- seq_len(n)
gini <- sum((2 * i - n - 1) * x_rendezett) / (n * osszeg)

# B) Lorenz-görbe koordinátái (kumulált népesség- és jövedelemhányad):
p_kum <- c(0, i / n)
L_kum <- c(0, cumsum(x_rendezett) / osszeg)

# C) S80/S20 és Palma-ráta (a Lorenz-görbéről pontosan leolvasva):
also_20_arany  <- approx(p_kum, L_kum, xout = 0.20)$y
felso_20_arany <- 1 - approx(p_kum, L_kum, xout = 0.80)$y
s80_s20 <- felso_20_arany / also_20_arany

also_40_arany  <- approx(p_kum, L_kum, xout = 0.40)$y
felso_10_arany <- 1 - approx(p_kum, L_kum, xout = 0.90)$y
palma_rata <- felso_10_arany / also_40_arany

# D) Herfindahl–Hirschman-index (HHI) mindhárom alakban:
reszesedesek <- x / osszeg
hhi_01    <- sum(reszesedesek^2)                   # [1/n, 1] skála
hhi_10000 <- sum((reszesedesek * 100)^2)           # [10000/n, 10000] skála
hhi_min   <- 1 / n                                 # elméleti alsó határ
hhi_norm  <- (hhi_01 - hhi_min) / (1 - hhi_min)    # normalizált [0, 1] skála

# Összefoglaló táblázat kiírása:
alap_tabla <- data.frame(
  Mutato = c(
    "Megfigyelések száma (n)",
    "Gini-együttható (0 - 1)",
    "S80/S20 (felső 20% / alsó 20%)",
    "Palma-ráta (felső 10% / alsó 40%)",
    "HHI (1/n és 1 között)",
    "HHI elméleti minimuma (1/n)",
    "Normalizált HHI* (0 - 1)",
    "HHI (versenyhatósági, 0 - 10 000)"
  ),
  Ertek = c(
    n,
    round(gini, 4),
    round(s80_s20, 3),
    round(palma_rata, 3),
    round(hhi_01, 4),
    round(hhi_min, 4),
    round(hhi_norm, 4),
    round(hhi_10000, 1)
  )
)

cat("\n====================================================================\n")
cat("  EGYENLŐTLENSÉGI ÉS KONCENTRÁCIÓS MUTATÓK:", vizsgalt_valtozo, "\n")
cat("====================================================================\n")
print(alap_tabla, row.names = FALSE)

# ==============================================================================
# 4. LORENZ-GÖRBE ÁBRÁZOLÁSA
# ==============================================================================
plot(
  p_kum * 100, L_kum * 100,
  type = "l", lwd = 2.5, col = "steelblue",
  xlim = c(0, 100), ylim = c(0, 100),
  xlab = "Megfigyelések halmozott aránya (%)",
  ylab = paste0(vizsgalt_valtozo, " halmozott aránya (%)"),
  main = paste0("Lorenz-görbe (Gini = ", round(gini, 3), ")")
)
# Teljes egyenlőség vonala (45 fokos átló):
abline(a = 0, b = 1, lty = 2, col = "darkred", lwd = 1.5)
# Az átló és a görbe közötti terület halvány kitöltése:
polygon(
  c(p_kum * 100, rev(p_kum * 100)),
  c(L_kum * 100, rev(p_kum * 100)),
  col = rgb(0.27, 0.51, 0.71, alpha = 0.15),
  border = NA
)
grid()
legend(
  "topleft",
  legend = c("Teljes egyenlőség (45°)", "Lorenz-görbe"),
  col = c("darkred", "steelblue"),
  lty = c(2, 1), lwd = c(1.5, 2.5), bty = "n"
)

# ==============================================================================
# 5. THEIL-INDEX (THEIL-T ÉS THEIL-L) CSOPORTOKRA BONTÁSA (BETWEEN + WITHIN)
# ==============================================================================
# A Theil-index logaritmust használ, ezért csak szigorúan pozitív (x > 0) adatokra működik:
pozitiv_idx <- x > 0
if (any(!pozitiv_idx)) {
  cat("\nMegjegyzés: A Theil-indexhez", sum(!pozitiv_idx),
      "db nulla értékű megfigyelés ki lett hagyva (ln(0) nem értelmezhető).\n")
}

x_pos <- x[pozitiv_idx]
N_pos <- length(x_pos)
mu_teljes <- mean(x_pos)

# Teljes Theil-T és Theil-L:
theil_T_teljes <- mean((x_pos / mu_teljes) * log(x_pos / mu_teljes))
theil_L_teljes <- mean(log(mu_teljes / x_pos))

if (!is.null(csoportvaltozo)) {
  csoport_pos <- as.factor(egyenl_adat[[csoportvaltozo]][pozitiv_idx])
  csoport_nevek <- levels(csoport_pos)
  
  # Csoportonkénti statisztikák és saját Theil-értékek:
  csop_lista <- lapply(csoport_nevek, function(g) {
    xg <- x_pos[csoport_pos == g]
    ng <- length(xg)
    mug <- mean(xg)
    pg <- ng / N_pos                           # létszámarány (Theil-L súlya)
    sg <- sum(xg) / sum(x_pos)                 # jövedelem/értékarány (Theil-T súlya)
    Tg <- mean((xg / mug) * log(xg / mug))     # csoporton belüli Theil-T
    Lg <- mean(log(mug / xg))                  # csoporton belüli Theil-L
    
    data.frame(
      Csoport = g,
      Letszam = ng,
      Letszam_arany_pct = round(pg * 100, 1),
      Ertek_arany_pct = round(sg * 100, 1),
      Csoport_atlag = round(mug, 2),
      Theil_T_belso = round(Tg, 4),
      Theil_L_belso = round(Lg, 4),
      pg = pg, sg = sg, mug = mug, Tg = Tg, Lg = Lg
    )
  })
  csop_df <- do.call(rbind, csop_lista)
  
  # Felbontás: Within (csoporton belüli) + Between (csoportok közötti) = Teljes
  theil_T_within  <- sum(csop_df$sg * csop_df$Tg)
  theil_T_between <- sum(csop_df$sg * log(csop_df$mug / mu_teljes))
  
  theil_L_within  <- sum(csop_df$pg * csop_df$Lg)
  theil_L_between <- sum(csop_df$pg * log(mu_teljes / csop_df$mug))
  
  theil_felbontas <- data.frame(
    Komponens = c(
      "Teljes Theil-index (Between + Within)",
      "  -> Csoportok közötti (Between)",
      "  -> Csoporton belüli (Within)"
    ),
    Theil_T = round(c(theil_T_teljes, theil_T_between, theil_T_within), 4),
    Theil_T_pct = round(c(100, (theil_T_between / theil_T_teljes) * 100,
                          (theil_T_within / theil_T_teljes) * 100), 1),
    Theil_L = round(c(theil_L_teljes, theil_L_between, theil_L_within), 4),
    Theil_L_pct = round(c(100, (theil_L_between / theil_L_teljes) * 100,
                          (theil_L_within / theil_L_teljes) * 100), 1)
  )
  
  cat("\n====================================================================\n")
  cat("  THEIL-INDEX FELBONTÁSA CSOPORTOK SZERINT:", csoportvaltozo, "\n")
  cat("====================================================================\n")
  print(theil_felbontas, row.names = FALSE)
  
  cat("\n--- CSOPORTONKÉNTI RÉSZLETEK ---\n")
  print(csop_df[, c("Csoport", "Letszam", "Letszam_arany_pct", "Ertek_arany_pct",
                    "Csoport_atlag", "Theil_T_belso", "Theil_L_belso")], row.names = FALSE)
  
  # Gyors szöveges összefoglaló a Theil-felbontásról:
  cat("\n--------------------------------------------------------------------\n")
  cat("GYORS SZÖVEGES ÉRTELMEZÉS (THEIL-T):\n")
  cat(sprintf(
    "- A teljes egyenlőtlenség %.1f%%-át magyarázzák a %s csoportok közötti átlagkülönbségek (Between).\n",
    (theil_T_between / theil_T_teljes) * 100, csoportvaltozo
  ))
  cat(sprintf(
    "- A fennmaradó %.1f%% az egyes csoportokon belüli egyenlőtlenségből fakad (Within).\n",
    (theil_T_within / theil_T_teljes) * 100
  ))
  cat("--------------------------------------------------------------------\n")
  
} else {
  cat("\nTeljes Theil-T:", round(theil_T_teljes, 4),
      "| Teljes Theil-L:", round(theil_L_teljes, 4), "\n")
}