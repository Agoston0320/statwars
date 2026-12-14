# ==============================================================================
# 0. CSOMAGOK TELEPÍTÉSE ÉS BETÖLTÉSE
# ==============================================================================
# Ha még nincs telepítve, vedd ki a kettőskeresztet az alábbi sor elől:
# install.packages(c("car", "lmtest", "sandwich"))

library(car)       # VIF (multikollinearitás)
library(lmtest)    # Breusch–Pagan, Durbin–Watson, Ramsey RESET, coeftest
library(sandwich)  # HC3 robusztus standard hibák

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# Célváltozó (Y) neve:
celvaltozo <- "celvaltozo_neve"

# Logaritmizáljuk-e a célváltozót? (TRUE = Log-Lin modell, ln(Y); FALSE = sima Y)
celvaltozo_log <- FALSE

# Magyarázó változók (X-ek) nevei:
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")

# Mely változókat kezelje a kód kategória (dummy) változóként?
# (Ha nincs ilyen, hagyd üresen: c())
kategorialis_valtozok <- c("valtozonev4")

# Opcionális: Interakciós tagok (pl. c("valtozonev1:valtozonev2"), ha nincs: c()):
interakciok <- c()

# Opcionális: Négyzetes (polinom) tagok (pl. c("valtozonev1"), ha nincs: c()):
negyzetes_valtozok <- c()

# ==============================================================================
# 2. ADATOK ÉS FORMULA ELŐKÉSZÍTÉSE
# ==============================================================================
osszes_valtozo <- unique(c(celvaltozo, magyarazo_valtozok, kategorialis_valtozok))
reg_adat <- adatok[complete.cases(adatok[, osszes_valtozo]), osszes_valtozo, drop = FALSE]

# Kategória változók faktorrá alakítása (az első szint lesz a báziskategória):
for (kv in kategorialis_valtozok) {
  reg_adat[[kv]] <- as.factor(reg_adat[[kv]])
}

# Célváltozó logaritmizálása, ha kérted:
if (celvaltozo_log) {
  if (any(reg_adat[[celvaltozo]] <= 0)) {
    warning("FIGYELEM! 0 vagy negatív Y értékek ki lettek szűrve a logaritmizáláshoz!")
    reg_adat <- reg_adat[reg_adat[[celvaltozo]] > 0, , drop = FALSE]
  }
  y_tag <- paste0("log(", celvaltozo, ")")
} else {
  y_tag <- celvaltozo
}

# Formula összerakása az extrákkal (interakciók + négyzetes tagok):
jobb_oldal <- magyarazo_valtozok
if (length(negyzetes_valtozok) > 0) {
  jobb_oldal <- c(jobb_oldal, paste0("I(", negyzetes_valtozok, "^2)"))
}
if (length(interakciok) > 0) {
  jobb_oldal <- c(jobb_oldal, interakciok)
}

modell_formula <- as.formula(paste(y_tag, "~", paste(jobb_oldal, collapse = " + ")))

# ==============================================================================
# 3. OLS BECSLÉS, STANDARDIZÁLT BÉTÁK ÉS HC3 ROBUSZTUS STANDARD HIBÁK
# ==============================================================================
ols_modell <- lm(modell_formula, data = reg_adat)
ols_sum    <- summary(ols_modell)
n          <- nrow(reg_adat)

# Klasszikus OLS együtthatók és 95%-os konfidenciaintervallum:
koef_ols <- ols_sum$coefficients
ci_ols   <- confint(ols_modell)

# Robusztus (HC3 — White / Huber–White) standard hibák és p-értékek:
hc3_vcov <- vcovHC(ols_modell, type = "HC3")
koef_hc3 <- coeftest(ols_modell, vcov = hc3_vcov)

# Standardizált együtthatók (Beta) számítása:
X_mat <- model.matrix(ols_modell)[, -1, drop = FALSE]
y_vec <- model.response(model.frame(ols_modell))
beta_std <- c(NA, coef(ols_modell)[-1] * (apply(X_mat, 2, sd) / sd(y_vec)))

# Összevont együttható-táblázat (klasszikus vs. robusztus egymás mellett):
eredmeny_tabla <- data.frame(
  Valtozo      = rownames(koef_ols),
  B            = round(koef_ols[, "Estimate"], 4),
  Beta_std     = round(beta_std, 3),
  SE_OLS       = round(koef_ols[, "Std. Error"], 4),
  p_OLS        = round(koef_ols[, "Pr(>|t|)"], 4),
  SE_HC3       = round(koef_hc3[, "Std. Error"], 4),
  p_HC3        = round(koef_hc3[, "Pr(>|t|)"], 4),
  CI95_also    = round(ci_ols[, 1], 4),
  CI95_felso   = round(ci_ols[, 2], 4),
  row.names    = NULL
)

# Ha Log-Lin modell, tegyük mellé a pontos százalékos hatást is: (e^B - 1) * 100
if (celvaltozo_log) {
  eredmeny_tabla$Pontos_pct_hatas <- c(NA, round((exp(coef(ols_modell)[-1]) - 1) * 100, 2))
}

cat("\n====================================================================\n")
cat("  1. REGRESSZIÓS EGYÜTTHATÓK (OLS ÉS HC3 ROBUSZTUS HIBÁVAL, n =", n, ")\n")
cat("  Formula:", deparse(modell_formula), "\n")
cat("====================================================================\n")
print(eredmeny_tabla, row.names = FALSE)

# ==============================================================================
# 4. MODELLJÓSÁG (R2, KORRIGÁLT R2, F-PRÓBA, RMSE, AIC, BIC)
# ==============================================================================
f_stat <- ols_sum$fstatistic
f_p    <- pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
rmse   <- sqrt(mean(residuals(ols_modell)^2))

josag_tabla <- data.frame(
  Mutato = c(
    "R2 (determinációs együttható)",
    "Korrigált R2 (Adjusted R2)",
    "Globális F-próba (F)",
    "Globális F-próba (p-érték)",
    "Becslés standard hibája (SEE)",
    "RMSE (átlagos becslési hiba)",
    "AIC (információs kritérium)",
    "BIC (információs kritérium)"
  ),
  Ertek = c(
    round(ols_sum$r.squared, 4),
    round(ols_sum$adj.r.squared, 4),
    round(f_stat[1], 3),
    round(f_p, 4),
    round(ols_sum$sigma, 4),
    round(rmse, 4),
    round(AIC(ols_modell), 2),
    round(BIC(ols_modell), 2)
  )
)

cat("\n====================================================================\n")
cat("  2. MODELLJÓSÁGI MUTATÓK\n")
cat("====================================================================\n")
print(josag_tabla, row.names = FALSE)

# ==============================================================================
# 5. DIAGNOSZTIKAI TESZTEK (VIF, HETEROSZKEDASZTICITÁS, NORMALITÁS, DW, RESET)
# ==============================================================================
cat("\n====================================================================\n")
cat("  3. DIAGNOSZTIKAI TESZTEK\n")
cat("====================================================================\n")

# A) Multikollinearitás (VIF és Tolerancia):
max_vif <- NA
if (ncol(X_mat) >= 2) {
  vif_nyers <- tryCatch(vif(ols_modell), error = function(e) NULL)
  if (!is.null(vif_nyers)) {
    if (is.matrix(vif_nyers)) {
      # K