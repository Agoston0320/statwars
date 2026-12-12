# KSH STAT WARS UNI 2026 – Döntő R Playbook (`Optimizers`)

Ez a repó 1-az-1-ben leképezi a **`Módszertani gyűjtemény.docx`** teljes tematikáját rövid, másolható R / `tidyverse` szintaxissablonokra (**60 perces helyszíni döntő**, 2 fő, 2 gép, internet elérhető, **AI tilos**).  
Minden szkript csak a pontos, 1–5 soros kódszintaxist tartalmazza (`df`, `y`, `x1`, `x2` helyőrzőkkel — a döntőben elég beírni a beolvasott CSV/Excel oszlopneveit), felesleges műszaki körítés nélkül.

---

## 1. Villámgyors indulás a helyszíni gépen (első 2 perc)

1. Nyissátok meg a repót → **Code → Download ZIP** → csomagoljátok ki → nyissátok meg a `statwars-2026-playbook.Rproj` fájlt mindkét gépen.
2. Ha a helyszíni gépen hiányoznának csomagok, a `00_setup/00_packages.R`-ben vedd ki a kommentből a telepítő sort és futtasd le egyszer.
3. A megtisztított magyar térképek (20 megye, 174+1 járás, 7 és 8 régió, országhatár) azonnal használhatók a `00_setup/geo_rds/` mappából (`readRDS()` + `left_join()`).

---

## 2. Módszertani gyűjtemény → Fájl térkép (1-az-1 lefedettség)

| Fejezet | Módszerek és témakörök (Ctrl+F kereséshez!) | Fájl |
|---|---|---|
| **0. Alap & Térképek** | Csomagok telepítése, `theme_statwars()`, `save_plot()`, `clean_hun_name()`, `join_geo()`, `.rds` térképek | `00_setup/00_packages.R`, `00_setup/00_theme_helpers.R` |
| **1. Adatelőkészítés** | Beolvasás (`read_excel`, `read.csv`, `read_csv2`), típusátírás, sor/oszlop törlés, `separate()` cellabontás, `pivot_longer`/`pivot_wider` (wide–long), `left_join`, területi aggregálás, `distinct()` duplikátum, szövegnormalizálás, szűrés | `01_adatelokeszites/01_beolvasas_tisztitas.R` |
| | Értékátírás (`na_if`), hiányarány, NA-flag, imputálás (medián, csoportos medián, regressziós), outlierek (IQR, Z-score), irreális érték (`between`), Cook-távolság, leverage (`hatvalues`) | `01_adatelokeszites/02_hiany_outlier_imputalas.R` |
| | `log`/`log1p`, Z-score standardizálás, min-max normalizálás, binning (`cut`, `ntile`), súlyozott átlag/regresszió, **deflálás (CPI/HICP, GDP-deflátor, PPS)**, **adatszivárgás (data leakage)** elkerülése | `01_adatelokeszites/03_transzformacio_deflalas_leakage.R` |
| **2. Ábrák & Táblák** | **Mind a 8 alap ábra + minden módszertan Canva-kész `ggplot2` ábrája:** box, vonal, hisztogram, pont, vízesés, Forest, small multiple, térkép, **Lorenz, korreláció, OLS diagnosztika, ROC/kalibráció, Event Study, LASSO, forecast, IRF, Moran/LISA/GWR, klaszter, kvantilis** | `02_abrak/01_abrak_ggplot.R`, `02_abrak/03_modszertani_abrak.R` |
| | Táblázat export Excelbe (`write_xlsx`) és publikációs `.html`/`.docx` táblába (`modelsummary`) | `02_abrak/02_tablazat_export.R` |
| **3. Alapstatisztika** | Viszonyszámok, középértékek, kvantilisek, CV, momentumok (`moments`), **Gini, Lorenz, HHI (`ineq`), S80/S20, Palma-ráta, Theil (between+within)**, **standardizálás (főátlag-felbontás + SMR)**, **időbeli és területi érték/ár/volumenindex (Laspeyres, Paasche, Fisher)** | `03_alapstatisztika/01_leiro_koncentracio_index.R` |
| | Becsléselmélet (CI), paraméteres próbák (`t.test`, `var.test`, `prop.test`), nemparaméteres illeszkedés (`chisq.test`, `ks.test`, `shapiro.test`) és homogenitás (`wilcox.test`, `kruskal.test`), asszociáció, ANOVA + `TukeyHSD`, **Pearson & parciális korreláció (`ppcor`)**, rangkorreláció, **útelemzés (`lavaan`)**, **hatásméretek (Cohen-d, Cramér-V, η²)**, robusztusság (`MASS::rlm`) | `03_alapstatisztika/02_becsles_hipotezis_kapcsolat.R` |
| **4. Ökonometria** | **Mindenes:** látens változók (PCA + Z-score), **Oaxaca–Blinder (`oaxaca`)**, szakaszonként lineáris szplájn, LOWESS, bin-átlag (`case_when`), Monte Carlo (`map_dbl`), winsorizálás | `04_okonometria/01_mindenes.R` |
| | **Regresszió & diagnosztika:** 4 standard hiba (homo, HC3, klaszterezett, **`boot`**), F- & Wald-teszt, **Bonferroni & Benjamini–Hochberg (FDR)**, VIF, Breusch–Pagan, **Durbin–Watson & Breusch–Godfrey**, Ramsey RESET, **Jarque–Bera & Shapiro–Wilk** | `04_okonometria/02_regresszio_diagnosztika.R` |
| | **Valószínűségi modellek:** LPM (HC3), Logit, Probit + AME (`marginaleffects`), R², **Brier-score, McFadden R², Log-loss, PCP, kalibrációs görbe** | `04_okonometria/03_valoszinusegi_modellek.R` |
| | **Oksági & Panelmodellek:** Rubin & CIA, **PSM (`MatchIt`)**, **IV / 2SLS (`ivreg` / `feols`)**, **RDD (`rdrobust`)**, **DiD**, **Event Study**, **Szintetikus kontroll (`tidysynth`)**, **FE, RE, Hausman (`plm::phtest`), TWFE (`fixest`)** | `04_okonometria/04_oksagi_es_panel_modellek.R` |
| | **Folytonos predikció & CV:** MSE/RMSE/MAE, **torzítás–variancia**, Adj. R²/AIC/BIC, **80/20, k-fold, TimeSeriesSplit, GroupKFold, Spatial CV (`rsample`)**, **Lasso, Ridge, Elastic Net (`glmnet`)** | `04_okonometria/05_folytonos_predikcio_cv.R` |
| | **Klasszifikáció:** Accuracy, TPR/TNR, **ROC + AUC (`pROC`)**, **Youden & veszteségfüggvény-küszöb**, Downsampling, Oversampling, **SMOTE (`themis`)** | `04_okonometria/06_klasszifikacio.R` |
| **5. Idősorelemzés** | Additív/multiplikatív dekompozíció (`decompose`, `stl`), mozgóátlag (`rollmean`), Holt–Winters, szezonális indexek, **X-13ARIMA-SEATS (`seasonal::seas`)**, MoM/QoQ/YoY, 4 trendillesztés, **Chow-teszt & Bai–Perron (`strucchange`)** | `05_idosorelemzes/01_dekompozicio_trend_torespont.R` |
| | CCF, **ADF (`adf.test`)**, ACF/PACF, differenciálás (`ndiffs`/`nsdiffs`), **ARIMA/SARIMA, ARIMAX/SARIMAX, ETS, Naive & SNaive** (`forecast`) | `05_idosorelemzes/02_egyvaltozos_elorejelzes.R` |
| | **VAR (`vars`)**, **Granger-okság**, **IRF (`vars::irf`)**, **kointegráció (Engle–Granger, Johansen `ca.jo`)**, **VECM (`cajorls`)** | `05_idosorelemzes/03_tobbvaltozos_var_vecm.R` |
| **6. Területi statisztika** | **Térbeli súlymátrixok (Queen, Rook, KNN, inverz távolság)**, Globális Moran's I, **LISA (`localmoran`) & Getis–Ord Gi\* (`localG`)** | `06_teruleti_terokonometria/01_sulyok_moran_hotspot.R` |
| | Rao-Score (LM) tesztek, **SLM / SAR (`lagsarlm`)**, **SEM (`errorsarlm`)**, **GWR (`spgwr`)** | `06_teruleti_terokonometria/02_sar_sem_gwr.R` |
| **7. Saját extrák** | **Klaszterezés** (K-means, Ward hierarchikus, Silhouette) | `07_sajat_extrak/01_klaszterezes.R` |
| | **Kvantilis regresszió** (`quantreg::rq`) | `07_sajat_extrak/02_kvantilis_regresszio.R` |
| **8. Canva & Q&A** | 15 diás moduláris Canva sablon-útmutató + `.pptx` vészterv + magyar Q&A védőmondatok | `08_canva_es_qa/CANVA_SABLON_UTMUTATO.md`, `08_canva_es_qa/MODSZERTAN_PUSKA_QA.md` |

---

## 3. 60 perces, 2 fős, 2 gépes csata-terv (Battle Plan)

> **Szabály:** A 45. percben **leáll a kódolás** — az utolsó 15 perc kizárólag a diák véglegesítésére, az ábrák/számok összeolvasására és az előadás elosztására kell!

| Idősáv | **Gép A (Adat, Ökonometria & Robusztusság)** | **Gép B (EDA, Térkép, Vizualizáció & Canva)** | Közös döntési pont |
|---|---|---|---|
| **0–5. perc** | Feladatkiírás + `01_adatelokeszites/01_beolvasas_tisztitas.R`, mértékegységek tisztázása. | Canva sablon megnyitása (vagy `.pptx` backup), megosztott mappa / Drive létrehozása. | **5. perc:** Pontosan mi a célváltozó (`Y`) és a fő kérdés? |
| **5–15. perc** | `01_adatelokeszites/02_ és 03_` (NA, outlierek, deflálás, arányok) + alapmodell. | `03_alapstatisztika/` + `06_teruleti_terokonometria/01_` (első térképek és eloszlások!). | **15. perc:** Tiszta adat átadása + 3–4 fő hipotézis. |
| **15–35. perc** | Fő elemzés (`04_okonometria/` vagy `05_idosorelemzes/`) + 1–2 extra módszer (`07_sajat_extrak/`). | `02_abrak/01_abrak_ggplot.R` és `02_tablazat_export.R` → ábrák folyamatosan Canvába. | **35. perc:** Megvan-e a fő válasz és a **3 javaslat**? |
| **35–45. perc** | **Q&A pajzs:** robusztussági check (Budapest/outlierek nélkül, alternatív SE/modell). | Összes végleges PNG ábra beillesztése, **akciócímek (Action Titles)** megírása minden diára. | **45. perc: KÓD STOP!** Export PPTX/PDF biztonsági mentésnek! |
| **45–60. perc** | **Próbafelmondás & átadás:** Ki melyik diát mondja? Fő számok egyeztetése. | Időmérés stopperrel, limitációk doboz ellenőrzése, Q&A válaszok átnézése (`08_canva_es_qa/`). | **60. perc:** Kész prezentáció + biztos előadás. |

---

## 4. Canva-kompatibilis `save_plot()` és színpaletta puska

* **`SW_COLORS`:** háttér `#FAF7F0` | szöveg `#331B0D` | bronz `#8C7753` | fő szín `#1F4E79` (kék) | kontraszt `#B23A2B` (terrakotta) | 3. szín `#2E6F63` (teal)
* **`save_plot(p, "nev.png", w = 9, h = 5.5)` (300 dpi):** két ábrához egymás mellé `w = 6.5, h = 5.5`; nagy ábra mellé szöveggel `w = 9, h = 5.5`; teljes diára `w = 11.5, h = 6.2`; térképhez `w = 10, h = 6.5`.
