# ==============================================================================
# 0. CSOMAG TELEPÍTÉSE ÉS BETÖLTÉSE
# ==============================================================================
# Ha még nincs telepítve, vedd ki a kettőskeresztet az alábbi sor elől:
# install.packages("quantreg")

library(quantreg)

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# A célváltozó (Y) neve:
celvaltozo <- "celvaltozo_neve"

# A magyarázó változók (X-ek) nevei:
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3")

# Kvantilisek 5%-onként (0.05, 0.10, 0.15, ..., 0.95):
kvantilisek <- seq(0.05, 0.95, by = 0.05)

# Különbségteszthez melyik két (vagy több) kvantilist hasonlítsuk össze?
teszt_tau_1 <- 0.10
teszt_tau_2 <- 0.90

# Standard hiba számítási módja: "nid" (gyors, alap) vagy "boot" (robusztusabb, lassabb)
se_mod <- "nid"

# ==============================================================================
# 2. ADATOK ÉS FORMULA ELŐKÉSZÍTÉSE
# ==============================================================================
osszes_valtozo <- c(celvaltozo, magyarazo_valtozok)
qr_adat <- adatok[complete.cases(adatok[, osszes_valtozo]), osszes_valtozo]

modell_formula <- as.formula(
  paste(celvaltozo, "~", paste(magyarazo_valtozok, collapse = " + "))
)

# ==============================================================================
# 3. KVANTILIS REGRESSZIÓ FUTTATÁSA 5%-ONKÉNT (ÉS OLS ÖSSZEHASONLÍTÁSHOZ)
# ==============================================================================
set.seed(123)
qr_modell <- rq(modell_formula, tau = kvantilisek, data = qr_adat)
qr_osszefoglalo <- summary(qr_modell, se = se_mod)

# Sima OLS modell összehasonlítási alapnak:
ols_modell <- lm(modell_formula, data = qr_adat)

# Áttekinthető eredménytábla összeállítása minden 5%-os kvantilisre (CI-vel és p-értékkel):
eredmeny_lista <- lapply(seq_along(kvantilisek), function(i) {
  koef <- as.data.frame(qr_osszefoglalo[[i]]$coefficients)
  data.frame(
    Tau = kvantilisek[i],
    Valtozo = rownames(koef),
    Becslo_Beta = round(koef$Value, 4),
    Std_Hiba = round(koef$`Std. Error`, 4),
    CI_also_95 = round(koef$Value - 1.96 * koef$`Std. Error`, 4),
    CI_felso_95 = round(koef$Value + 1.96 * koef$`Std. Error`, 4),
    p_ertek = round(koef$`Pr(>|t|)`, 4),
    row.names = NULL
  )
})
teljes_eredmeny_tabla <- do.call(rbind, eredmeny_lista)

cat("\n--- KVANTILIS REGRESSZIÓ EREDMÉNYEK (5%-ONKÉNT) ---\n")
print(teljes_eredmeny_tabla)

# Ha csak egyetlen változóra akarod kiszűrve látni az 5%-os bontást:
# subset(teljes_eredmeny_tabla, Valtozo == "valtozonev1")

# ==============================================================================
# 4. ÁBRÁZOLÁS KONFIDENCIAINTERVALLUMMAL (ÉS OLS ÖSSZEHASONLÍTÁSSAL)
# ==============================================================================
# Fekete pontok + szürke sáv = kvantilis regresszió becslései és 95%-os CI-je
# Piros folytonos vonal + piros szaggatott vonalak = sima OLS becslés és 95%-os CI-je
plot(
  qr_osszefoglalo,
  parm = magyarazo_valtozok, # a konstanst kihagyva csak a magyarázó változókat rajzolja
  xlab = "Kvantilis (tau)",
  ylab = "Együttható (Beta)",
  main = "Kvantilis regressziós együtthatók (95%-os CI)"
)

# ==============================================================================
# 5. KÜLÖNBSÉGTESZT AZ EGYÜTTHATÓK KÖZÖTT (SLOPE EQUALITY TEST)
# ==============================================================================
# H0: A vizsgált kvantiliseken az együtthatók megegyeznek (nincs eltérés a hatásban)
# Ha p < 0.05 -> szignifikánsan eltér a hatás a két kvantilis között!
rq_1 <- rq(modell_formula, tau = teszt_tau_1, data = qr_adat)
rq_2 <- rq(modell_formula, tau = teszt_tau_2, data = qr_adat)

cat("\n--- GLOBÁLIS KÜLÖNBSÉGTESZT (ÖSSZES VÁLTOZÓ EGYÜTT:",
    teszt_tau_1, "vs.", teszt_tau_2, ") ---\n")
print(anova(rq_1, rq_2, joint = TRUE))

cat("\n--- VÁLTOZÓNKÉNTI KÜLÖNBSÉGTESZT (KÜLÖN-KÜLÖN:",
    teszt_tau_1, "vs.", teszt_tau_2, ") ---\n")
print(anova(rq_1, rq_2, joint = FALSE))

# Tipp: ha egyszerre 3 kvantilist (pl. 0.10, 0.50, 0.90) akarsz tesztelni:
# rq_3 <- rq(modell_formula, tau = 0.50, data = qr_adat)
# anova(rq_1, rq_3, rq_2, joint = FALSE)

# ==============================================================================
# 6. KOENKER–MACHADO PSEUDO-R2 MINDEN 5%-OS KVANTILISRE
# ==============================================================================
null_formula <- as.formula(paste(celvaltozo, "~ 1"))
qr_null <- rq(null_formula, tau = kvantilisek, data = qr_adat)

pseudo_r2_ertekek <- 1 - (qr_modell$rho / qr_null$rho)

pseudo_r2_tabla <- data.frame(
  Tau = kvantilisek,
  Pseudo_R2 = round(pseudo_r2_ertekek, 4)
)

cat("\n--- KOENKER–MACHADO PSEUDO-R2 (5%-ONKÉNT) ---\n")
print(pseudo_r2_tabla)
cat("Összehasonlításképp a sima OLS R2:", round(summary(ols_modell)$r.squared, 4), "\n")

# Pseudo-R2 alakulásának ábrázolása a kvantilisek mentén:
plot(
  pseudo_r2_tabla$Tau, pseudo_r2_tabla$Pseudo_R2,
  type = "b", pch = 19, col = "steelblue", lwd = 2,
  xlab = "Kvantilis (tau)",
  ylab = "Pseudo-R2 (Koenker–Machado)",
  main = "A modell illeszkedése (Pseudo-R2) az eloszlás mentén"
)