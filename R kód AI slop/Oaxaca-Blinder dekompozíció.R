# ==============================================================================
# 0. CSOMAGOK TELEPÍTÉSE ÉS BETÖLTÉSE
# ==============================================================================
# Ha még nincs telepítve, vedd ki a kettőskeresztet az alábbi sor elől:
# install.packages(c("oaxaca", "ggplot2"))

library(oaxaca)
library(ggplot2)

# ==============================================================================
# 1. BEÁLLÍTÁSOK — CSAK EZT A RÉSZT KELL ÁTÍRNOD
# ==============================================================================
adatok <- adathalmaz_neve

# Célváltozó (Y, pl. bér vagy logaritmizált bér):
celvaltozo <- "celvaltozo_neve"

# Csoportváltozó (0/1 vagy FALSE/TRUE legyen!):
# 0 = A csoport (érdemes a magasabb átlagút 0-ra kódolni)
# 1 = B csoport (alacsonyabb átlagú) -> a különbség mindig: A mínusz B
csoportvaltozo <- "csoportvaltozo_neve"

# Magyarázó változók (X-ek):
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")

# Opcionális: ha vannak többkategóriás dummy-változók, amiket normalizálni akarsz,
# sorold fel itt az összes kategóriájukat (ha nincs ilyen, hagyd üresen: c()):
normalizalt_dummyk <- c()
# Példa: normalizalt_dummyk <- c("alapfok", "kozepfok", "felsofok")

# Referenciasúly a kétutas felbontáshoz:
# -2 = közös (pooled) modell csoportváltozóval (Jann, 2008 — AJÁNLOTT)
# -1 = közös (pooled) modell csoportváltozó nélkül (Neumark)
#  0 = A csoport együtthatói | 1 = B csoport együtthatói | 0.5 = átlag
referencia_suly <- -2

# Bootstrap ismétlések száma (próbafuttatáshoz 100 gyors, véglegeshez érdemes 500-1000):
bootstrap_R <- 100

# Csoportok nevei a vízesésdiagramhoz:
a_csoport_nev <- "A csoport átlaga"
b_csoport_nev <- "B csoport átlaga"

# ==============================================================================
# 2. ADATOK ÉS FORMULA ELŐKÉSZÍTÉSE
# ==============================================================================
osszes_valtozo <- unique(c(celvaltozo, csoportvaltozo, magyarazo_valtozok, normalizalt_dummyk))
ob_adat <- adatok[complete.cases(adatok[, osszes_valtozo]), osszes_valtozo]

# Formula összeállítása (normalizált dummy-kkal vagy anélkül):
alap_formula_szoveg <- paste(
  celvaltozo, "~", paste(magyarazo_valtozok, collapse = " + "),
  "|", csoportvaltozo
)
if (length(normalizalt_dummyk) > 0) {
  alap_formula_szoveg <- paste(
    alap_formula_szoveg, "|", paste(normalizalt_dummyk, collapse = " + ")
  )
}
ob_formula <- as.formula(alap_formula_szoveg)

# ==============================================================================
# 3. OAXACA–BLINDER DEKOMPOZÍCIÓ FUTTATÁSA
# ==============================================================================
set.seed(123)
ob_eredmeny <- oaxaca(formula = ob_formula, data = ob_adat, R = bootstrap_R)

# A választott referenciasúly (pl. -2) sorának megkeresése:
suly_idx <- which(abs(ob_eredmeny$twofold$overall[, "group.weight"] - referencia_suly) < 1e-6)

# ==============================================================================
# 4. TELJES (OVERALL) KÉTUTAS EREDMÉNYEK KIÍRÁSA
# ==============================================================================
y_A <- ob_eredmeny$y$y.A
y_B <- ob_eredmeny$y$y.B
y_diff <- ob_eredmeny$y$y.diff

ov <- ob_eredmeny$twofold$overall[suly_idx, ]

teljes_tabla <- data.frame(
  Komponens = c("A csoport átlaga", "B csoport átlaga", "Teljes különbség (A - B)",
                "Megmagyarázott rész (Explained)", "Nem magyarázott rész (Unexplained)"),
  Ertek = round(c(y_A, y_B, y_diff, ov["coef(explained)"], ov["coef(unexplained)"]), 4),
  Std_Hiba = round(c(NA, NA, NA, ov["se(explained)"], ov["se(unexplained)"]), 4),
  p_ertek = round(c(
    NA, NA, NA,
    2 * (1 - pnorm(abs(ov["coef(explained)"] / ov["se(explained)"]))),
    2 * (1 - pnorm(abs(ov["coef(unexplained)"] / ov["se(unexplained)"])))
  ), 4),
  Arany_szazalek = round(c(
    NA, NA, 100,
    (ov["coef(explained)"] / y_diff) * 100,
    (ov["coef(unexplained)"] / y_diff) * 100
  ), 1)
)

cat("\n--- KÉTUTAS OAXACA–BLINDER: ÖSSZESÍTETT EREDMÉNY (súly =", referencia_suly, ") ---\n")
print(teljes_tabla, row.names = FALSE)

# ==============================================================================
# 5. RÉSZLETES (VÁLTOZÓNKÉNTI) FELBONTÁS KIÍRÁSA
# ==============================================================================
vars_mat <- ob_eredmeny$twofold$variables[[suly_idx]]

reszletes_tabla <- data.frame(
  Valtozo = rownames(vars_mat),
  Magyarazott_koef = round(vars_mat[, "coef(explained)"], 4),
  Magyarazott_p = round(2 * (1 - pnorm(abs(vars_mat[, "coef(explained)"] / vars_mat[, "se(explained)"]))), 4),
  Magyarazott_szazalek = round((vars_mat[, "coef(explained)"] / y_diff) * 100, 1),
  Nem_magy_koef = round(vars_mat[, "coef(unexplained)"], 4),
  Nem_magy_p = round(2 * (1 - pnorm(abs(vars_mat[, "coef(unexplained)"] / vars_mat[, "se(unexplained)"]))), 4),
  Nem_magy_szazalek = round((vars_mat[, "coef(unexplained)"] / y_diff) * 100, 1),
  row.names = NULL
)

cat("\n--- RÉSZLETES FELBONTÁS VÁLTOZÓNKÉNT ---\n")
print(reszletes_tabla, row.names = FALSE)

# ==============================================================================
# 6. VÍZESÉSDIAGRAM (WATERFALL CHART) — B ÁTLAG -> VÁLTOZÓK -> NEM MAGYARÁZOTT -> A ÁTLAG
# ==============================================================================
# A konstans (Intercept) megmagyarázott része mindig 0, ezért a diagramon kihagyjuk:
valtozo_sorok <- rownames(vars_mat) != "(Intercept)"
magy_vektor <- vars_mat[valtozo_sorok, "coef(explained)"]
nem_magy_osszes <- as.numeric(ov["coef(unexplained)"])

# Lépések nevei és értékei (a B csoport átlagából indulva eljutunk az A csoport átlagáig):
lepes_nevek <- c(names(magy_vektor), "Nem magyarázott rész")
lepes_ertekek <- c(as.numeric(magy_vektor), nem_magy_osszes)

vegpontok <- y_B + cumsum(lepes_ertekek)
kezdopontok <- c(y_B, vegpontok[-length(vegpontok)])

# Adattábla a vízesésdiagramhoz:
wf_adat <- data.frame(
  Kategoria = c(b_csoport_nev, lepes_nevek, a_csoport_nev),
  Ertek = c(y_B, lepes_ertekek, y_A),
  ymin = c(0, pmin(kezdopontok, vegpontok), 0),
  ymax = c(y_B, pmax(kezdopontok, vegpontok), y_A),
  Tipus = c(
    "Csoportátlag",
    ifelse(lepes_ertekek >= 0, "Pozitív hatás (+)", "Negatív hatás (-)"),
    "Csoportátlag"
  )
)

# Sorrend rögzítése és oszlop-koordináták:
wf_adat$Kategoria <- factor(wf_adat$Kategoria, levels = wf_adat$Kategoria)
wf_adat$id <- seq_len(nrow(wf_adat))

# Összekötő szaggatott vonalak koordinátái a lépcsők között:
osszekoto <- data.frame(
  x = wf_adat$id[-nrow(wf_adat)] + 0.35,
  xend = wf_adat$id[-1] - 0.35,
  y = c(y_B, vegpontok)
)

# Feliratok formázása (a közbenső lépéseknél előjellel):
wf_adat$Felirat <- ifelse(
  wf_adat$Tipus == "Csoportátlag",
  round(wf_adat$Ertek, 2),
  sprintf("%+.2f", wf_adat$Ertek)
)

# Vízesésdiagram megrajzolása:
ggplot(wf_adat) +
  geom_rect(
    aes(xmin = id - 0.35, xmax = id + 0.35, ymin = ymin, ymax = ymax, fill = Tipus),
    color = "white", linewidth = 0.4
  ) +
  geom_segment(
    data = osszekoto,
    aes(x = x, xend = xend, y = y, yend = y),
    linetype = "dashed", color = "grey50"
  ) +
  geom_text(
    aes(x = id, y = ymax, label = Felirat),
    vjust = -0.5, size = 3.5, fontface = "bold"
  ) +
  scale_x_continuous(breaks = wf_adat$id, labels = wf_adat$Kategoria) +
  scale_fill_manual(values = c(
    "Csoportátlag" = "#3B6998",
    "Pozitív hatás (+)" = "#2E8B57",
    "Negatív hatás (-)" = "#C0392B"
  )) +
  labs(
    title = "Oaxaca–Blinder kétutas dekompozíció (Vízesésdiagram)",
    subtitle = paste0("Teljes különbség (A - B): ", round(y_diff, 2),
                      " | Referenciasúly: ", referencia_suly),
    x = NULL,
    y = celvaltozo,
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    legend.position = "bottom",
    panel.grid.major.x = element_blank()
  )