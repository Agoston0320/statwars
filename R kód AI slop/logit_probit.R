# ==============================================================================
# 0. CSOMAGOK TELEPÍTÉSE ÉS BETÖLTÉSE
# ==============================================================================
# Ha még nincs telepítve, vedd ki a kettőskeresztet az alábbi sor elől:
# install.packages(c("car", "lmtest", "sandwich"))

library(car)       # VIF (multikollinearitás)
library(lmtest)    # coeftest, coefci
library(sandwich)  # HC3 robusztus standard hibák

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
bin_adat <- adatok[complete.cases(adatok[, osszes_valtozo]), osszes_valtozo, drop = FALSE]

y_nyers <- bin_adat[[celvaltozo]]
if (is.factor(y_nyers) || is.character(y_nyers) || is.logical(y_nyers)) {
  y_fac <- as.factor(y_nyers)
  if (nlevels(y_fac) != 2) {
    stop("HIBA: A célváltozónak pontosan 2 értéke lehet (0 és 1)!")
  }
  bin_adat[[celvaltozo]] <- as.numeric(y_fac) - 1
  cat("Megjegyzés: Célváltozó átkódolva -> 0 =", levels(y_fac)[1], "| 1 =", levels(y_fac)[2], "\n")
} else {
  if (!all(y_nyers %in% c(0, 1))) {
    stop("HIBA: A numerikus célváltozó csak 0 és 1 értékeket tartalmazhat!")
  }
  bin_adat[[celvaltozo]] <- as.numeric(y_nyers)
}

for (kv in kategorialis_valtozok) {
  bin_adat[[kv]] <- as.factor(bin_adat[[kv]])
}

jobb_oldal <- magyarazo_valtozok
if (length(interakciok) > 0) {
  jobb_oldal <- c(jobb_oldal, interakciok)
}
modell_formula <- as.formula(paste(celvaltozo, "~", paste(jobb_oldal, collapse = " + ")))

# ==============================================================================
# 3. LOGIT ÉS PROBIT BECSLÉS + NYERS EGYÜTTHATÓK ÖSSZEHASONLÍTÁSA
# ==============================================================================
logit_modell  <- glm(modell_formula, data = bin_adat, family = binomial(link = "logit"))
probit_modell <- glm(modell_formula, data = bin_adat, family = binomial(link = "probit"))

n     <- nrow(bin_adat)
y_vec <- bin_adat[[celvaltozo]]

# HC3 robusztus kovariancia-mátrixok és tesztek:
vcov_logit  <- vcovHC(logit_modell, type = "HC3")
vcov_probit <- vcovHC(probit_modell, type = "HC3")

koef_logit  <- coeftest(logit_modell, vcov = vcov_logit)
koef_probit <- coeftest(probit_modell, vcov = vcov_probit)

nyers_tabla <- data.frame(
  Valtozo        = rownames(koef_logit),
  Logit_Beta     = round(koef_logit[, "Estimate"], 4),
  Logit_SE_HC3   = round(koef_logit[, "Std. Error"], 4),
  Logit_p        = round(koef_logit[, "Pr(>|z|)"], 4),
  Probit_Beta    = round(koef_probit[, "Estimate"], 4),
  Probit_SE_HC3  = round(koef_probit[, "Std. Error"], 4),
  Probit_p       = round(koef_probit[, "Pr(>|z|)"], 4),
  Arany_L_per_P  = round(koef_logit[, "Estimate"] / koef_probit[, "Estimate"], 2),
  row.names      = NULL
)

cat("\n====================================================================\n")
cat("  1. NYERS EGYÜTTHATÓK: LOGIT VS. PROBIT (HC3 ROBUSZTUS HIBÁKKAL, n =", n, ")\n")
cat("  Események aránya a mintában (Y = 1):", round(mean(y_vec) * 100, 1), "%\n")
cat("====================================================================\n")
print(nyers_tabla, row.names = FALSE)

# ==============================================================================
# 4. ESÉLYHÁNYADOSOK (ODDS RATIOS) — LOGIT MODELLHEZ
# ==============================================================================
ci_logit_hc3 <- coefci(logit_modell, vcov = vcov_logit)
or_ertekek   <- exp(koef_logit[, "Estimate"])
or_ci_also   <- exp(ci_logit_hc3[, 1])
or_ci_felso  <- exp(ci_logit_hc3[, 2])

or_tabla <- data.frame(
  Valtozo           = rownames(koef_logit),
  Odds_Ratio        = round(or_ertekek, 4),
  Esely_valtozas    = sprintf("%+.1f%%", (or_ertekek - 1) * 100),
  OR_CI95_also      = round(or_ci_also, 4),
  OR_CI95_felso     = round(or_ci_felso, 4),
  p_ertek           = round(koef_logit[, "Pr(>|z|)"], 4),
  row.names         = NULL
)

cat("\n====================================================================\n")
cat("  2. ESÉLYHÁNYADOSOK (ODDS RATIO = exp(Beta)) — LOGIT MODELL\n")
cat("====================================================================\n")
print(or_tabla[-1, ], row.names = FALSE) # a konstanst elrejtve

# ==============================================================================
# 5. ÁTLAGOS MARGINÁLIS HATÁSOK (AME) — LOGIT ÉS PROBIT EGYSZERRE
# ==============================================================================
# Pontos analitikus AME + HC3 delta-módszeres standard hiba (dummy-kra diszkrét,
# folytonos változókra derivált alapú számítás):
ame_szamito <- function(modell, vcov_mat, link = "logit", van_interakcio = FALSE) {
  X <- model.matrix(modell)
  beta <- coef(modell)
  eta <- as.numeric(X %*% beta)
  n_obs <- nrow(X)
  k_col <- ncol(X)
  
  F_fun <- if (link == "logit") plogis else pnorm
  f_fun <- if (link == "logit") dlogis else dnorm
  fp_fun <- if (link == "logit") {
    function(z) dlogis(z) * (1 - 2 * plogis(z))
  } else {
    function(z) -z * dnorm(z)
  }
  
  f_eta  <- f_fun(eta)
  fp_eta <- fp_fun(eta)
  
  ame_vec <- numeric(k_col - 1)
  se_vec  <- numeric(k_col - 1)
  nevek   <- colnames(X)[-1]
  
  for (idx in seq_along(nevek)) {
    j <- idx + 1
    x_j <- X[, j]
    is_dummy <- (!van_interakcio) && all(x_j %in% c(0, 1))
    
    if (is_dummy) {
      X1 <- X; X1[, j] <- 1
      X0 <- X; X0[, j] <- 0
      eta1 <- as.numeric(X1 %*% beta)
      eta0 <- as.numeric(X0 %*% beta)
      ame_vec[idx] <- mean(F_fun(eta1) - F_fun(eta0))
      grad <- as.numeric((t(X1) %*% f_fun(eta1) - t(X0) %*% f_fun(eta0)) / n_obs)
    } else {
      ame_vec[idx] <- mean(f_eta) * beta[j]
      e_j <- numeric(k_col); e_j[j] <- 1
      grad <- as.numeric((mean(f_eta) * e_j) + (beta[j] * (t(X) %*% fp_eta) / n_obs))
    }
    se_vec[idx] <- sqrt(as.numeric(t(grad) %*% vcov_mat %*% grad))
  }
  
  z_vec <- ame_vec / se_vec
  p_vec <- 2 * (1 - pnorm(abs(z_vec)))
  data.frame(
    Valtozo = nevek,
    AME = ame_vec,
    AME_pp = ame_vec * 100,
    SE = se_vec,
    p_ertek = p_vec,
    CI95_also = ame_vec - 1.96 * se_vec,
    CI95_felso = ame_vec + 1.96 * se_vec,
    row.names = NULL
  )
}

van_int <- length(interakciok) > 0
ame_logit  <- ame_szamito(logit_modell, vcov_logit, link = "logit", van_interakcio = van_int)
ame_probit <- ame_szamito(probit_modell, vcov_probit, link = "probit", van_interakcio = van_int)

ame_tabla <- data.frame(
  Valtozo          = ame_logit$Valtozo,
  Logit_AME        = round(ame_logit$AME, 4),
  Logit_pp         = sprintf("%+.2f pp", ame_logit$AME_pp),
  Logit_SE         = round(ame_logit$SE, 4),
  Logit_p          = round(ame_logit$p_ertek, 4),
  Probit_AME       = round(ame_probit$AME, 4),
  Probit_pp        = sprintf("%+.2f pp", ame_probit$AME_pp),
  Probit_SE        = round(ame_probit$SE, 4),
  Probit_p         = round(ame_probit$p_ertek, 4),
  row.names        = NULL
)

cat("\n====================================================================\n")
cat("  3. ÁTLAGOS MARGINÁLIS HATÁSOK (AME — SZÁZALÉKPONTOS HATÁS)\n")
cat("====================================================================\n")
print(ame_tabla, row.names = FALSE)

# ==============================================================================
# 6. MODELLJÓSÁG ÉS PSEUDO-R2 MUTATÓK (LOGIT VS. PROBIT)
# ==============================================================================
josag_szamito <- function(modell) {
  null_mod <- update(modell, . ~ 1)
  ll_mod   <- as.numeric(logLik(modell))
  ll_null  <- as.numeric(logLik(null_mod))
  k_param  <- length(coef(modell)) - 1
  n_obs    <- nobs(modell)
  
  lr_chi2  <- 2 * (ll_mod - ll_null)
  lr_p     <- pchisq(lr_chi2, df = k_param, lower.tail = FALSE)
  
  mcfadden     <- 1 - (ll_mod / ll_null)
  mcfadden_adj <- 1 - ((ll_mod - k_param) / ll_null)
  cox_snell    <- 1 - exp((2 / n_obs) * (ll_null - ll_mod))
  nagelkerke   <- cox_snell / (1 - exp((2 / n_obs) * ll_null))
  brier        <- mean((fitted(modell) - model.response(model.frame(modell)))^2)
  
  c(
    ll_mod = round(ll_mod, 2),
    lr_chi2 = round(lr_chi2, 2),
    lr_p = round(lr_p, 4),
    mcfadden = round(mcfadden, 4),
    mcfadden_adj = round(mcfadden_adj, 4),
    cox_snell = round(cox_snell, 4),
    nagelkerke = round(nagelkerke, 4),
    aic = round(AIC(modell), 2),
    bic = round(BIC(modell), 2),
    brier = round(brier, 4)
  )
}

jl <- josag_szamito(logit_modell)
jp <- josag_szamito(probit_modell)

josag_tabla <- data.frame(
  Mutato = c(
    "Log-Likelihood (modell)",
    "LR khi-négyzet próba (chi2)",
    "LR khi-négyzet próba (p-érték)",
    "McFadden Pseudo-R2 (0.20 - 0.40 már erős)",
    "Korrigált McFadden Pseudo-R2",
    "Cox–Snell Pseudo-R2",
    "Nagelkerke Pseudo-R2",
    "AIC (kisebb = jobb)",
    "BIC (kisebb = jobb)",
    "Brier-pontszám (kisebb = pontosabb)"
  ),
  Logit  = as.numeric(jl),
  Probit = as.numeric(jp)
)

cat("\n====================================================================\n")
cat("  4. MODELLJÓSÁGI ÉS PSEUDO-R2 MUTATÓK\n")
cat("====================================================================\n")
print(josag_tabla, row.names = FALSE)

# ==============================================================================
# 7. DIAGNOSZTIKA: VIF, PREGIBON LINK-TESZT ÉS HOSMER–LEMESHOW PRÓBA
# ==============================================================================
cat("\n====================================================================\n")
cat("  5. DIAGNOSZTIKAI TESZTEK (p > 0.05 A JÓ HÍR)\n")
cat("====================================================================\n")

# A) Multikollinearitás (VIF):
X_mat <- model.matrix(logit_modell)[, -1, drop = FALSE]
if (ncol(X_mat) >= 2) {
  vif_nyers <- tryCatch(vif(logit_modell), error = function(e) NULL)
  if (!is.null(vif_nyers)) {
    vif_vals <- if (is.matrix(vif_nyers)) (vif_nyers[, "GVIF^(1/(2*Df))"])^2 else vif_nyers
    vif_df <- data.frame(
      Valtozo = names(vif_vals),
      VIF = round(vif_vals, 2),
      Statusz = ifelse(vif_vals > 10, "SÚLYOS (>10)", ifelse(vif_vals > 5, "FIGYELEM (>5)", "OK")),
      row.names = NULL
    )
    cat("\nA) MULTIKOLLINEARITÁS (VIF < 5 jó):\n")
    print(vif_df, row.names = FALSE)
  }
}

# B) Pregibon Link-teszt (ha hat2 p > 0.05, a specifikáció / link rendben van):
link_teszt <- function(modell) {
  eta_hat <- predict(modell, type = "link")
  eta_hat2 <- eta_hat^2
  y_resp <- model.response(model.frame(modell))
  lt_mod <- glm(y_resp ~ eta_hat + eta_hat2, family = modell$family)
  summary(lt_mod)$coefficients["eta_hat2", c("z value", "Pr(>|z|)")]
}
lt_logit  <- link_teszt(logit_modell)
lt_probit <- link_teszt(probit_modell)

# C) Hosmer–Lemeshow illeszkedési próba (10 csoportra bontva; p > 0.05 -> jól illeszkedik):
hosmer_lemeshow <- function(y_valos, p_becsult, g = 10) {
  csoport <- cut(rank(p_becsult, ties.method = "first"), breaks = g, labels = FALSE)
  obs_1  <- tapply(y_valos, csoport, sum)
  obs_0  <- tapply(1 - y_valos, csoport, sum)
  exp_1  <- tapply(p_becsult, csoport, sum)
  exp_0  <- tapply(1 - p_becsult, csoport, sum)
  hl_chi2 <- sum((obs_1 - exp_1)^2 / pmax(exp_1, 1e-6) +
                   (obs_0 - exp_0)^2 / pmax(exp_0, 1e-6))
  hl_p <- pchisq(hl_chi2, df = g - 2, lower.tail = FALSE)
  list(chi2 = hl_chi2, df = g - 2, p = hl_p,
       obs_arany = tapply(y_valos, csoport, mean),
       exp_arany = tapply(p_becsult, csoport, mean))
}

p_logit  <- fitted(logit_modell)
p_probit <- fitted(probit_modell)

hl_logit  <- hosmer_lemeshow(y_vec, p_logit)
hl_probit <- hosmer_lemeshow(y_vec, p_probit)

diag_df <- data.frame(
  Teszt = c(
    "Pregibon Link-teszt (hat2 p-érték)",
    "Hosmer–Lemeshow illeszkedés (chi2)",
    "Hosmer–Lemeshow illeszkedés (p-érték)"
  ),
  Logit  = c(round(lt_logit[2], 4), round(hl_logit$chi2, 3), round(hl_logit$p, 4)),
  Probit = c(round(lt_probit[2], 4), round(hl_probit$chi2, 3), round(hl_probit$p, 4)),
  Megjegyzes = c(
    "p > 0.05: nincs hiányzó nemlinearitás",
    "10 decilis alapján (df = 8)",
    "p > 0.05: a modell jól kalibrált"
  )
)

cat("\nB) SPECIFIKÁCIÓS ÉS ILLESZKEDÉSI PRÓBÁK:\n")
print(diag_df, row.names = FALSE)

# ==============================================================================
# 8. KLASSZIFIKÁCIÓ: TÉVESZTÉSI MÁTRIXOK, ROC-GÖRBE, AUC ÉS YOUDEN-KÜSZÖB
# ==============================================================================
roc_es_metrikak <- function(y_valos, p_becsult, kuszob_alap) {
  n1 <- sum(y_valos == 1)
  n0 <- sum(y_valos == 0)
  rangok <- rank(p_becsult)
  auc <- (sum(rangok[y_valos == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  
  ord <- order(p_becsult, decreasing = TRUE)
  y_ord <- y_valos[ord]
  p_ord <- p_becsult[ord]
  dupl <- duplicated(p_ord, fromLast = TRUE)
  
  tpr <- c(0, cumsum(y_ord == 1)[!dupl] / n1, 1)
  fpr <- c(0, cumsum(y_ord == 0)[!dupl] / n0, 1)
  kuszobok <- c(Inf, p_ord[!dupl], -Inf)
  
  opt_idx <- which.max(tpr - fpr)
  opt_kuszob <- kuszobok[opt_idx]
  if (!is.finite(opt_kuszob)) opt_kuszob <- 0.50
  
  szamol_cm <- function(thr) {
    y_pred <- ifelse(p_becsult >= thr, 1, 0)
    TP <- sum(y_valos == 1 & y_pred == 1)
    TN <- sum(y_valos == 0 & y_pred == 0)
    FP <- sum(y_valos == 0 & y_pred == 1)
    FN <- sum(y_valos == 1 & y_pred == 0)
    
    acc  <- (TP + TN) / length(y_valos)
    sens <- ifelse((TP + FN) > 0, TP / (TP + FN), NA)
    spec <- ifelse((TN + FP) > 0, TN / (TN + FP), NA)
    prec <- ifelse((TP + FP) > 0, TP / (TP + FP), NA)
    f1   <- ifelse(!is.na(prec) && !is.na(sens) && (prec + sens) > 0,
                   2 * prec * sens / (prec + sens), NA)
    bal  <- mean(c(sens, spec), na.rm = TRUE)
    cm   <- matrix(c(TN, FN, FP, TP), nrow = 2,
                   dimnames = list(Valos = c("0 (Nem)", "1 (Igen)"),
                                   Becsult = c("0 (Nem)", "1 (Igen)")))
    list(cm = cm, acc = acc, bal = bal, sens = sens, spec = spec, prec = prec, f1 = f1)
  }
  
  list(
    auc = auc, tpr = tpr, fpr = fpr,
    opt_idx = opt_idx, opt_kuszob = opt_kuszob,
    alap = szamol_cm(kuszob_alap),
    opt  = szamol_cm(opt_kuszob)
  )
}

kl_logit  <- roc_es_metrikak(y_vec, p_logit, kuszob_alap)
kl_probit <- roc_es_metrikak(y_vec, p_probit, kuszob_alap)

cat("\n====================================================================\n")
cat("  6. KLASSZIFIKÁCIÓS TELJESÍTMÉNY (LOGIT VS. PROBIT)\n")
cat("====================================================================\n")

cat(sprintf("\nLOGIT TÉVESZTÉSI MÁTRIX — ALAP KÜSZÖB (p >= %.2f):\n", kuszob_alap))
print(addmargins(kl_logit$alap$cm))

cat(sprintf("\nLOGIT TÉVESZTÉSI MÁTRIX — OPTIMÁLIS YOUDEN-KÜSZÖB (p >= %.3f):\n", kl_logit$opt_kuszob))
print(addmargins(kl_logit$opt$cm))

kl_osszehasonlito <- data.frame(
  Mutato = c(
    "AUC (ROC-görbe alatti terület)",
    "Alap vágási küszöb",
    "Találati arány — Accuracy (alap)",
    "Kiegyensúlyozott pontosság (alap)",
    "Szenzitivitás / Recall (alap)",
    "Specificitás (alap)",
    "Precizitás / PPV (alap)",
    "F1-pontszám (alap)",
    "Optimális Youden-küszöb",
    "Találati arány — Accuracy (Youden)",
    "Szenzitivitás / Recall (Youden)",
    "Specificitás (Youden)",
    "F1-pontszám (Youden)"
  ),
  Logit = c(
    sprintf("%.4f", kl_logit$auc),
    sprintf("%.2f", kuszob_alap),
    sprintf("%.1f%%", kl_logit$alap$acc * 100),
    sprintf("%.1f%%", kl_logit$alap$bal * 100),
    sprintf("%.1f%%", kl_logit$alap$sens * 100),
    sprintf("%.1f%%", kl_logit$alap$spec * 100),
    sprintf("%.1f%%", kl_logit$alap$prec * 100),
    sprintf("%.3f", kl_logit$alap$f1),
    sprintf("%.3f", kl_logit$opt_kuszob),
    sprintf("%.1f%%", kl_logit$opt$acc * 100),
    sprintf("%.1f%%", kl_logit$opt$sens * 100),
    sprintf("%.1f%%", kl_logit$opt$spec * 100),
    sprintf("%.3f", kl_logit$opt$f1)
  ),
  Probit = c(
    sprintf("%.4f", kl_probit$auc),
    sprintf("%.2f", kuszob_alap),
    sprintf("%.1f%%", kl_probit$alap$acc * 100),
    sprintf("%.1f%%", kl_probit$alap$bal * 100),
    sprintf("%.1f%%", kl_probit$alap$sens * 100),
    sprintf("%.1f%%", kl_probit$alap$spec * 100),
    sprintf("%.1f%%", kl_probit$alap$prec * 100),
    sprintf("%.3f", kl_probit$alap$f1),
    sprintf("%.3f", kl_probit$opt_kuszob),
    sprintf("%.1f%%", kl_probit$opt$acc * 100),
    sprintf("%.1f%%", kl_probit$opt$sens * 100),
    sprintf("%.1f%%", kl_probit$opt$spec * 100),
    sprintf("%.3f", kl_probit$opt$f1)
  )
)

cat("\nÖSSZEFOGLALÓ KLASSZIFIKÁCIÓS TÁBLÁZAT:\n")
print(kl_osszehasonlito, row.names = FALSE)

# Visszacsatolás az eredeti adathalmazba:
teljes_idx <- complete.cases(adatok[, osszes_valtozo])
adatok$Logit_valoszinuseg  <- NA; adatok$Logit_valoszinuseg[teljes_idx]  <- round(p_logit, 4)
adatok$Logit_besorolas     <- NA; adatok$Logit_besorolas[teljes_idx]     <- ifelse(p_logit >= kuszob_alap, 1, 0)
adatok$Probit_valoszinuseg <- NA; adatok$Probit_valoszinuseg[teljes_idx] <- round(p_probit, 4)
adatok$Probit_besorolas    <- NA; adatok$Probit_besorolas[teljes_idx]    <- ifelse(p_probit >= kuszob_alap, 1, 0)

# ==============================================================================
# 9. ÁBRÁK (4 AZ 1-BEN: LOGIT VS PROBIT, ELOSZLÁS, ROC-GÖRBÉK, KALIBRÁCIÓ)
# ==============================================================================
par(mfrow = c(2, 2))

# 1. ábra: Logit vs. Probit becsült valószínűségek (45°-os egyenesre kell simulniuk)
plot(
  p_logit, p_probit,
  pch = 19, col = rgb(0.2, 0.4, 0.6, 0.5),
  xlim = c(0, 1), ylim = c(0, 1),
  xlab = "Logit becsült valószínűség",
  ylab = "Probit becsült valószínűség",
  main = "Logit vs. Probit valószínűségek"
)
abline(a = 0, b = 1, col = "darkred", lty = 2, lwd = 2)

# 2. ábra: Logit becsült valószínűségek a valós 0 és 1 csoportban
boxplot(
  p_logit ~ y_vec,
  col = c("grey80", "lightblue"), border = "steelblue4",
  names = c("Valós: 0 (Nem)", "Valós: 1 (Igen)"),
  ylim = c(0, 1),
  ylab = "Becsült valószínűség (Logit)",
  main = "Valószínűségek szétválása"
)
abline(h = kuszob_alap, col = "darkgreen", lty = 2, lwd = 1.5)

# 3. ábra: ROC-görbék (Logit és Probit egymáson)
plot(
  kl_logit$fpr, kl_logit$tpr,
  type = "l", col = "steelblue", lwd = 2.5,
  xlab = "Hamis pozitív ráta (1 - Specificitás)",
  ylab = "Valódi pozitív ráta (Szenzitivitás)",
  main = sprintf("ROC-görbe (AUC: Logit=%.3f | Probit=%.3f)", kl_logit$auc, kl_probit$auc)
)
lines(kl_probit$fpr, kl_probit$tpr, col = "darkorange", lwd = 2, lty = 2)
abline(a = 0, b = 1, col = "grey60", lty = 3)
points(kl_logit$fpr[kl_logit$opt_idx], kl_logit$tpr[kl_logit$opt_idx],
       pch = 19, col = "darkred", cex = 1.3)
legend(
  "bottomright",
  legend = c("Logit", "Probit", sprintf("Opt. Youden (%.2f)", kl_logit$opt_kuszob)),
  col = c("steelblue", "darkorange", "darkred"),
  lty = c(1, 2, NA), pch = c(NA, NA, 19), lwd = 2, bty = "n", cex = 0.85
)

# 4. ábra: Kalibrációs ábra (Hosmer–Lemeshow decilisek: becsült vs. tényleges arány)
plot(
  hl_logit$exp_arany, hl_logit$obs_arany,
  type = "b", pch = 19, col = "steelblue", lwd = 2,
  xlim = c(0, 1), ylim = c(0, 1),
  xlab = "Átlagos becsült valószínűség (decilisenként)",
  ylab = "Tényleges eseményarány (Y = 1)",
  main = sprintf("Kalibrációs ábra (HL p = %.3f)", hl_logit$p)
)
abline(a = 0, b = 1, col = "darkred", lty = 2, lwd = 1.5)

par(mfrow = c(1, 1)) # rajzterület visszaállítása