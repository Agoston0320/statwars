# ==============================================================================
# 0. CSOMAGOK TELEPÍTÉSE ÉS BETÖLTÉSE
# ==============================================================================
# Ha még nincs telepítve, vedd ki a kettőskeresztet az alábbi sor elől:
# install.packages(c("car", "lmtest", "sandwich"))

library(car)       # VIF (multikollinearitás)
library(lmtest)    # coeftest, coefci, Breusch–Pagan, Ramsey RESET
library(sandwich)  # HC3 robusztus standard hibák (LPM-hez kötelező!)

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# Bináris célváltozó (Y, 0/1 vagy kétkategóriás változó) neve:
celvaltozo <- "celvaltozo_neve"

# Magyarázó változók (X-ek) nevei:
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")

# Mely változókat kezelje a kód kategória (dummy) változóként? (Ha nincs: c())
kategorialis_valtozok <- c("valtozonev4")

# Opcionális: Interakciós tagok (pl. c("valtozonev1:valtozonev2"), ha nincs: c()):
interakciok <- c()

# Alapértelmezett valószínűségi vágási küszöb a klasszifikációhoz (általában 0.50):
kuszob_alap <- 0.50

# ==============================================================================
# 2. ADATOK ELŐKÉSZÍTÉSE ÉS BINÁRIS CÉLVÁLTOZÓ ELLENŐRZÉSE
# ==============================================================================
osszes_valtozo <- unique(c(celvaltozo, magyarazo_valtozok, kategorialis_valtozok))
lpm_adat <- adatok[complete.cases(adatok[, osszes_valtozo]), osszes_valtozo, drop = FALSE]

# Célváltozó biztosítása 0/1 numerikus formában:
y_nyers <- lpm_adat[[celvaltozo]]
if (is.factor(y_nyers) || is.character(y_nyers) || is.logical(y_nyers)) {
  y_fac <- as.factor(y_nyers)
  if (nlevels(y_fac) != 2) {
    stop("HIBA: A célváltozónak pontosan 2 értéke lehet (0 és 1)!")
  }
  lpm_adat[[celvaltozo]] <- as.numeric(y_fac) - 1
  cat("Megjegyzés: Célváltozó átkódolva -> 0 =", levels(y_fac)[1], "| 1 =", levels(y_fac)[2], "\n")
} else {
  if (!all(y_nyers %in% c(0, 1))) {
    stop("HIBA: A numerikus célváltozó csak 0 és 1 értékeket tartalmazhat!")
  }
  lpm_adat[[celvaltozo]] <- as.numeric(y_nyers)
}

# Kategória változók faktorrá alakítása:
for (kv in kategorialis_valtozok) {
  lpm_adat[[kv]] <- as.factor(lpm_adat[[kv]])
}

# Formula összerakása:
jobb_oldal <- magyarazo_valtozok
if (length(interakciok) > 0) {
  jobb_oldal <- c(jobb_oldal, interakciok)
}
modell_formula <- as.formula(paste(celvaltozo, "~", paste(jobb_oldal, collapse = " + ")))

# ==============================================================================
# 3. LPM BECSLÉS ÉS HC3 ROBUSZTUS STANDARD HIBÁK
# ==============================================================================
lpm_modell <- lm(modell_formula, data = lpm_adat)
lpm_sum    <- summary(lpm_modell)
n          <- nrow(lpm_adat)
y_vec      <- lpm_adat[[celvaltozo]]

# HC3 robusztus standard hibák, p-értékek és 95%-os konfidenciaintervallumok:
hc3_vcov <- vcovHC(lpm_modell, type = "HC3")
koef_hc3 <- coeftest(lpm_modell, vcov = hc3_vcov)
ci_hc3   <- coefci(lpm_modell, vcov = hc3_vcov)
koef_ols <- lpm_sum$coefficients

eredmeny_tabla <- data.frame(
  Valtozo          = rownames(koef_hc3),
  Beta             = round(koef_hc3[, "Estimate"], 4),
  Szazalekpont_hat = sprintf("%+.2f pp", koef_hc3[, "Estimate"] * 100),
  SE_HC3           = round(koef_hc3[, "Std. Error"], 4),
  p_HC3            = round(koef_hc3[, "Pr(>|t|)"], 4),
  CI95_HC3_also    = round(ci_hc3[, 1], 4),
  CI95_HC3_felso   = round(ci_hc3[, 2], 4),
  SE_sima_OLS      = round(koef_ols[, "Std. Error"], 4),
  p_sima_OLS       = round(koef_ols[, "Pr(>|t|)"], 4),
  row.names        = NULL
)

cat("\n====================================================================\n")
cat("  1. LPM EGYÜTTHATÓK HC3 ROBUSZTUS HIBÁKKAL (n =", n, ")\n")
cat("  Események aránya a mintában (Y = 1):", round(mean(y_vec) * 100, 1), "%\n")
cat("====================================================================\n")
print(eredmeny_tabla, row.names = FALSE)

# ==============================================================================
# 4. LPM-SPECIFIKUS ELLENŐRZÉSEK: [0, 1] HATÁROK, ILLESZKEDÉS, DIAGNOSZTIKA
# ==============================================================================
p_hat <- fitted(lpm_modell)

alatta_db  <- sum(p_hat < 0)
felette_db <- sum(p_hat > 1)
kint_pct   <- ((alatta_db + felette_db) / n) * 100

f_stat <- lpm_sum$fstatistic
f_p    <- pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
brier  <- mean((p_hat - y_vec)^2) # Brier-pontszám (0 = tökéletes, kisebb = jobb)

josag_tabla <- data.frame(
  Mutato = c(
    "R2 (determinációs együttható)",
    "Korrigált R2 (Adjusted R2)",
    "Globális F-próba (F / p-érték)",
    "Brier-pontszám (valószínűségi hiba, kisebb jobb)",
    "AIC / BIC",
    "0 alatti becsült valószínűségek (p < 0)",
    "1 feletti becsült valószínűségek (p > 1)",
    "Összes [0, 1]-ből kilógó becslés aránya"
  ),
  Ertek = c(
    round(lpm_sum$r.squared, 4),
    round(lpm_sum$adj.r.squared, 4),
    sprintf("%.2f (p = %.4f)", f_stat[1], f_p),
    round(brier, 4),
    sprintf("%.1f / %.1f", AIC(lpm_modell), BIC(lpm_modell)),
    sprintf("%d db (min = %.3f)", alatta_db, min(p_hat)),
    sprintf("%d db (max = %.3f)", felette_db, max(p_hat)),
    sprintf("%.1f%%", kint_pct)
  )
)

cat("\n====================================================================\n")
cat("  2. MODELLJÓSÁG ÉS [0, 1] VALÓSZÍNŰSÉGI HATÁROK ELLENŐRZÉSE\n")
cat("====================================================================\n")
print(josag_tabla, row.names = FALSE)

# Diagnosztikai tesztek (VIF, Breusch–Pagan, Ramsey RESET):
cat("\n====================================================================\n")
cat("  3. DIAGNOSZTIKAI TESZTEK (VIF, HETEROSZKEDASZTICITÁS, LINEARITÁS)\n")
cat("====================================================================\n")

X_mat <- model.matrix(lpm_modell)[, -1, drop = FALSE]
if (ncol(X_mat) >= 2) {
  vif_nyers <- tryCatch(vif(lpm_modell), error = function(e) NULL)
  if (!is.null(vif_nyers)) {
    vif_vals <- if (is.matrix(vif_nyers)) (vif_nyers[, "GVIF^(1/(2*Df))"])^2 else vif_nyers
    vif_df <- data.frame(
      Valtozo = names(vif_vals),
      VIF = round(vif_vals, 2),
      Statusz = ifelse(vif_vals > 10, "SÚLYOS (>10)", ifelse(vif_vals > 5, "FIGYELEM (>5)", "OK")),
      row.names = NULL
    )
    print(vif_df, row.names = FALSE)
  }
}

bp_teszt    <- bptest(lpm_modell)
reset_teszt <- resettest(lpm_modell, power = 2:3, type = "fitted")

cat(sprintf("\nBreusch–Pagan teszt: chi2 = %.3f | p = %.4f (LPM-nél várhatóan szignifikáns -> HC3 használva)\n",
            bp_teszt$statistic, bp_teszt$p.value))
cat(sprintf("Ramsey RESET teszt:  F    = %.3f | p = %.4f (%s)\n",
            reset_teszt$statistic, reset_teszt$p.value,
            ifelse(reset_teszt$p.value < 0.05, "FIGYELEM: nemlineáris hatás / Logit-Probit javasolt!", "OK")))

# ==============================================================================
# 5. KLASSZIFIKÁCIÓ: TÉVESZTÉSI MÁTRIX, ROC-GÖRBE, AUC ÉS OPTIMÁLIS KÜSZÖB
# ==============================================================================
# Segédfüggvény a klasszifikációs mutatók számításához adott küszöbnél:
klasszifikacio_metrikak <- function(y_valos, p_becsult, kuszob) {
  y_pred <- ifelse(p_becsult >= kuszob, 1, 0)
  TP <- sum(y_valos == 1 & y_pred == 1)
  TN <- sum(y_valos == 0 & y_pred == 0)
  FP <- sum(y_valos == 0 & y_pred == 1)
  FN <- sum(y_valos == 1 & y_pred == 0)
  
  acc     <- (TP + TN) / length(y_valos)
  sens    <- ifelse((TP + FN) > 0, TP / (TP + FN), NA) # Recall / TPR
  spec    <- ifelse((TN + FP) > 0, TN / (TN + FP), NA) # TNR
  prec    <- ifelse((TP + FP) > 0, TP / (TP + FP), NA) # PPV
  f1      <- ifelse(!is.na(prec) && !is.na(sens) && (prec + sens) > 0,
                    2 * prec * sens / (prec + sens), NA)
  bal_acc <- mean(c(sens, spec), na.rm = TRUE)
  
  cm <- matrix(
    c(TN, FN, FP, TP), nrow = 2,
    dimnames = list(Valos = c("0 (Nem)", "1 (Igen)"),
                    Becsult = c("0 (Nem)", "1 (Igen)"))
  )
  list(cm = cm, acc = acc, sens = sens, spec = spec, prec = prec, f1 = f1, bal_acc = bal_acc)
}

# Pontos AUC számítás (Mann–Whitney U / rangalapú ekvivalencia):
n1 <- sum(y_vec == 1)
n0 <- sum(y_vec == 0)
rangok <- rank(p_hat)
auc_ertek <- (sum(rangok[y_vec == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)

# ROC-görbe koordináták és Youden-féle optimális küszöb (max(Szenzitivitás + Specificitás - 1)):
ord <- order(p_hat, decreasing = TRUE)
y_ord <- y_vec[ord]
p_ord <- p_hat[ord]
dupl <- duplicated(p_ord, fromLast = TRUE)

tpr_vec  <- c(0, cumsum(y_ord == 1)[!dupl] / n1, 1)
fpr_vec  <- c(0, cumsum(y_ord == 0)[!dupl] / n0, 1)
kuszobok <- c(Inf, p_ord[!dupl], -Inf)

youden_j   <- tpr_vec - fpr_vec
opt_idx    <- which.max(youden_j)
opt_kuszob <- kuszobok[opt_idx]
if (!is.finite(opt_kuszob)) opt_kuszob <- 0.50

kl_alap <- klasszifikacio_metrikak(y_vec, p_hat, kuszob_alap)
kl_opt  <- klasszifikacio_metrikak(y_vec, p_hat, opt_kuszob)

cat("\n====================================================================\n")
cat("  4. KLASSZIFIKÁCIÓS TELJESÍTMÉNY ÉS TÉVESZTÉSI MÁTRIXOK\n")
cat(sprintf("  ROC-görbe alatti terület (AUC) = %.4f\n", auc_ertek))
cat("====================================================================\n")

cat(sprintf("\nA) TÉVESZTÉSI MÁTRIX — ALAP KÜSZÖB (p >= %.2f):\n", kuszob_alap))
print(addmargins(kl_alap$cm))

cat(sprintf("\nB) TÉVESZTÉSI MÁTRIX — OPTIMÁLIS YOUDEN-KÜSZÖB (p >= %.3f):\n", opt_kuszob))
print(addmargins(kl_opt$cm))

kl_osszefoglalo <- data.frame(
  Mutato = c(
    "Vágási küszöb",
    "Teljes találati arány (Accuracy)",
    "Kiegyensúlyozott pontosság (Balanced Acc.)",
    "Szenzitivitás / Recall (valódi 1-esek eltalálása)",
    "Specificitás (valódi 0-k eltalálása)",
    "Precizitás (Precision / PPV)",
    "F1-pontszám (F1-score)"
  ),
  Alap_kuszob = c(
    sprintf("%.2f", kuszob_alap),
    sprintf("%.1f%%", kl_alap$acc * 100),
    sprintf("%.1f%%", kl_alap$bal_acc * 100),
    sprintf("%.1f%%", kl_alap$sens * 100),
    sprintf("%.1f%%", kl_alap$spec * 100),
    sprintf("%.1f%%", kl_alap$prec * 100),
    round(kl_alap$f1, 3)
  ),
  Optimalis_Youden = c(
    sprintf("%.3f", opt_kuszob),
    sprintf("%.1f%%", kl_opt$acc * 100),
    sprintf("%.1f%%", kl_opt$bal_acc * 100),
    sprintf("%.1f%%", kl_opt$sens * 100),
    sprintf("%.1f%%", kl_opt$spec * 100),
    sprintf("%.1f%%", kl_opt$prec * 100),
    round(kl_opt$f1, 3)
  )
)

cat("\nC) KLASSZIFIKÁCIÓS MUTATÓK ÖSSZEHASONLÍTÁSA:\n")
print(kl_osszefoglalo, row.names = FALSE)

# Visszacsatolás az eredeti adathalmazba (becsült valószínűség és besorolás):
teljes_idx <- complete.cases(adatok[, osszes_valtozo])
adatok$LPM_valoszinuseg <- NA
adatok$LPM_valoszinuseg[teljes_idx] <- round(p_hat, 4)

adatok$LPM_besorolas_alap <- NA
adatok$LPM_besorolas_alap[teljes_idx] <- ifelse(p_hat >= kuszob_alap, 1, 0)

# ==============================================================================
# 6. ÁBRÁK: BECSÜLT VALÓSZÍNŰSÉGEK ELOSZLÁSA ÉS ROC-GÖRBE
# ==============================================================================
par(mfrow = c(1, 2))

# 1. ábra: Becsült valószínűségek a tényleges 0 és 1 csoportban (látszik, ha kilóg [0,1]-ből)
boxplot(
  p_hat ~ y_vec,
  col = c("grey80", "lightblue"),
  border = "steelblue4",
  names = c("Valós: 0 (Nem)", "Valós: 1 (Igen)"),
  ylab = "Becsült valószínűség (LPM)",
  main = "Becsült valószínűségek csoportok szerint"
)
abline(h = c(0, 1), col = "darkred", lty = 2, lwd = 1.5)
abline(h = kuszob_alap, col = "darkgreen", lty = 3, lwd = 1.5)
legend(
  "topleft",
  legend = c("0 és 1 határ", paste0("Küszöb (", kuszob_alap, ")")),
  col = c("darkred", "darkgreen"),
  lty = c(2, 3), lwd = 1.5, bty = "n", cex = 0.85
)

# 2. ábra: ROC-görbe az AUC értékkel és az optimális Youden-ponttal
plot(
  fpr_vec, tpr_vec,
  type = "l", col = "steelblue", lwd = 2.5,
  xlab = "Hamis pozitív ráta (1 - Specificitás)",
  ylab = "Valódi pozitív ráta (Szenzitivitás)",
  main = sprintf("ROC-görbe (AUC = %.3f)", auc_ertek)
)
abline(a = 0, b = 1, col = "grey60", lty = 2, lwd = 1.5)
points(fpr_vec[opt_idx], tpr_vec[opt_idx], pch = 19, col = "darkred", cex = 1.4)
text(
  fpr_vec[opt_idx], tpr_vec[opt_idx],
  labels = sprintf("  Opt. küszöb: %.2f", opt_kuszob),
  pos = 4, col = "darkred", cex = 0.85, font = 2
)

par(mfrow = c(1, 1)) # rajzterület visszaállítása