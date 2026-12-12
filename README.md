# KSH STAT WARS UNI 2026 – Döntő R Playbook (`Optimizers`)

Ez a repó a **60 perces helyszíni döntőre** (2 fő, 2 gép, internet elérhető, **AI tilos**) felépített, azonnal futtatható RStudio eszköztár.  
Minden szkript felül egyetlen `=== 0. PARAMÉTEREK ===` blokkal működik, beépített `RUN_DEMO <- TRUE` tesztadattal tanulható otthon, és automatikusan a 2. fordulós Canva-arculatotokhoz (`#FAF7F0` krém háttér, `#331B0D` eszpresszó szöveg, `#1F4E79` mélykék, `#B23A2B` terrakotta) igazított, **300 dpi-s PNG ábrákat** ment az `abrak/` mappába.

---

## 1. Villámgyors indulás a helyszíni gépen (első 2 perc)

1. Nyissátok meg a repót a böngészőben → **Code → Download ZIP** (ha publikus a repó, **nem kell GitHub 2FA belépés!**) → csomagoljátok ki → nyissátok meg a `statwars-2026-playbook.Rproj` fájlt mindkét gépen.
2. Ha a helyszíni gépen hiányoznának csomagok, az egyikőtök rögtön futtassa le (Windows binary módban, gyorsan telepít):
   ```r
   source("00_setup/00_packages.R")
   ensure_packages(c(CORE_PKGS, "sf", "spdep", "spatialreg", "fixest", "mgcv", "quantreg", "car", "lmtest", "sandwich", "forecast", "glmnet", "marginaleffects", "ranger"), install_missing = TRUE)
   ```
3. A magyar térképek (20 megye, 174+1 járás, 7 és 8 régió, országhatár) **előre megtisztítva** itt vannak a `00_setup/geo_rds/` mappában — 0 shapefile-debugging, 5 sor kód!

---

## 2. 60 perces, 2 fős, 2 gépes csata-terv (Battle Plan)

> **Szabály:** A 45. percben **leáll a kódolás** — az utolsó 15 perc kizárólag a diák véglegesítésére, az ábrák/számok összeolvasására és a 10 perces előadás elosztására kell!

| Idősáv | **Gép A (Adat, Ökonometria & Robusztusság)** | **Gép B (EDA, Térkép, Vizualizáció & Canva)** | Közös döntési pont |
|---|---|---|---|
| **0–5. perc** | Feladatkiírás + adattáblák beolvasása (`01_eda_clean/01_import_ksh_clean.R`), kulcsok/mértékegységek tisztázása. | Canva sablon megnyitása (vagy `Statwars_Sablon_Backup.pptx`), megosztott mappa / Drive / Git-szinkron létrehozása. | **5. perc:** Pontosan mi a fő elemzési kérdés és mi a célváltozó (`Y`)? |
| **5–15. perc** | `01_eda_clean/03_feature_engineering.R` (per capita, reálérték, YoY, index) + alap modell felállítása. | `01_eda_clean/02_instant_eda.R` + ha van területi adat: `02_cross_section_spatial/05_spatial_maps_moran_lisa.R` (első térképek!). | **15. perc:** Tiszta `adat_clean.rds` átadása Gép B-nek + 3–4 fő hipotézis rögzítése. |
| **15–35. perc** | Fő elemzés + **1–2 „villantós” módszer** a lenti döntési fából (pl. OLS+HC3+GAM / Panel FE+Event Study / VAR+IRF / Oaxaca / LASSO) + robusztussági check. | Top/Bottom rangsorok, Dumbbell/Kvadráns/Small Multiples ábrák (`06_viz_tables/01_viz_cookbook.R`), összefoglaló táblák (`02_export_tables_png.R`) → folyamatos feltöltés Canvába. | **35. perc:** Megvan-e a fő válasz és a **3 szakpolitikai/üzleti javaslat**? |
| **35–45. perc** | **Q&A pajzs futtatása:** outlier/Budapest nélküli check, alternatív specifikáció, konkrét számok (R², β, p-érték, % hatás) bediktálása. | Összes végleges PNG ábra beemelése a Canvába, **akciócímek (Action Titles)** megírása minden dia tetejére (pl. ne *„Eredmények”*, hanem *„A képzettség 3× többet magyaráz, mint a településméret”*). | **45. perc: KÓD STOP!** Export PPTX/PDF biztonsági mentésnek is! |
| **45–60. perc** | **Próbafelmondás & átadás:** Ki melyik diát mondja (váltás középen)? Számok egyeztetése a dián és fejben. | Időmérés stopperrel (cél: max 85–90%-a a keretnek), limitációk doboz ellenőrzése, fő Q&A válaszok átnézése (`99_cheatsheets/MODSZERTAN_PUSKA_QA.md`). | **60. perc:** Kész, letisztult prezentáció + biztos előadás. |

---

## 3. Döntési fa: Milyen adatot kaptunk → Melyik fájlt nyissam meg?

| A kapott feladat / adat típusa | 1. lépés (Alap + ábra) | 2. lépés („Villantós” zsűri-nyerő módszer) |
|---|---|---|
| **Minden feladat elején** | `01_eda_clean/01_import_ksh_clean.R` → `02_instant_eda.R` | `01_eda_clean/03_feature_engineering.R` |
| **Keresztmetszeti (megye, járás, település, EU-ország)** | `02_cross_section_spatial/01_ols_diagnostics_robust.R` | `05_spatial_maps_moran_lisa.R` (**Moran's I + LISA hotspot + SAR/SEM**) + `03_quantile_gam_nonlinear.R` (**GAM + kvantilis**) |
| **Két csoport közti rés magyarázata** *(Kelet–Nyugat, KKV–nagyvállalat, férfi–nő)* | `02_cross_section_spatial/04_decompositions_shapley_oaxaca.R` | **Oaxaca–Blinder dekompozíció** (adottság vs. strukturális hatás) + **Shapley–Owen R²** |
| **Komplex index építése / térségek tipizálása** | `02_cross_section_spatial/06_pca_index_clustering.R` | **Cronbach-α + Kaiser PCA + Silhouette K-means Profil Hőtérkép** |
| **Igen/Nem (0/1), Arány (0–100%), Darabszám (0,1,2...)** | `02_cross_section_spatial/02_glm_logit_marginal.R` | **Average Marginal Effects (AME)** százalékpontban + ROC/AUC / Fractional Logit |
| **Idősor (havi/negyedéves makró, energia, infláció)** | `03_timeseries/01_ts_stl_hp_breaks.R` | **STL + HP-szűrő + Strukturális töréspont**; előrejelzéshez `02_ts_forecast_arima_ets.R` (**backtestelt fan chart**); átgyűrűzéshez `03_ts_var_granger_irf.R` (**Granger + IRF**) |
| **Paneladat (több egység × több év, vagy sokk/támogatás előtt–után)** | `04_panel_causal_inequality/01_panel_fe_did_eventstudy.R` | **Two-Way Fixed Effects (`fixest`) + Dinamikus Event Study** (parallel trends ábra!) |
| **Egyenlőtlenség, koncentráció, felzárkózás** | `04_panel_causal_inequality/02_inequality_convergence.R` | **Theil-index (within vs. between) + β- és σ-konvergencia + HHI** |
| **Sok korrelált magyarázó változó, kis elemszám** | `05_interpretable_ml/01_lasso_rf_importance.R` | **CV LASSO / Elastic Net + Random Forest Permutation Importance & PDP** |
| **Bármilyen gyors, látványos ábra vagy táblázat Canvába** | `06_viz_tables/01_viz_cookbook.R` | `06_viz_tables/02_export_tables_png.R` (Canva krém hátterű PNG táblázat!) |

---

## 4. Canva-kompatibilis `save_plot()` és színpaletta puska

Minden `theme_statwars()` ábra háttere pontosan **`#FAF7F0`** (a 2. fordulós Canva sablon háttere), így keret nélkül, natívan beleolvad a diákba!

* **Fő színek (`SW_COLORS`):**
  * Háttér (`bg`): `#FAF7F0` | Fő szöveg (`ink`): `#331B0D` | Alcím/bronz (`bronze`): `#8C7753`
  * Fő adatszín (`navy`): `#1F4E79` | Kontraszt/negatív (`terracotta`): `#B23A2B` | 3. szín (`teal`): `#2E6F63` | 4. szín (`amber`): `#C97B2B`
* **`save_plot()` méret-presetek (300 dpi):**
  * `layout = "half"` (`6.5 × 5.5 in`): 2 egymás melletti ábra, vagy jobb oldali szöveg mellé.
  * `layout = "wide"` (`9.0 × 5.5 in`): nagy főábra balra + rövid bulletlista jobbra.
  * `layout = "full"` (`11.5 × 6.2 in`): teljes diát kitöltő dashboard / small multiples / facet ábra.
  * `layout = "square"` (`6.5 × 6.5 in`): korrelációs hőtérkép, biplot, Lorenz-görbe.
  * `layout = "map"` (`10.0 × 6.5 in`): Magyarország térképek (megye / járás / régió).
