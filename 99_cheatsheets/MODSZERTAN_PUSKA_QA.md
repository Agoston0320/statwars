# Módszertani Puska & Zsűri Q&A Pajzs (KSH + MNB + MEKH)

Rövid, magyar nyelvű összefoglaló minden „villantós” módszerhez a repóban: **mikor érdemes bevetni**, **hogyan kell egyetlen pontos mondatban prezentálni**, és **mit kérdez róla leggyakrabban a szakmai zsűri**.

---

## 1. Térbeli statisztika: Moran’s I, LISA Hotspot & SAR/SEM (`02_cross_section_spatial/05_spatial_maps_moran_lisa.R`)

* **Mikor használd?** Ha megyei, járási vagy régiós adatod van és szemmel látszik a földrajzi tömörülés.
* **1 mondatos prezentációs üzenet:** *„A globális Moran’s I szignifikáns térbeli klasztereződést igazol (I = …, p < 0,01), a LISA-térkép pedig statisztikailag szignifikáns lemaradó (Low-Low) és húzó (High-High) gócokat különít el – ezért a területi tovagyűrűzést kezelő SAR/SEM modellt is lefuttattuk.”*
* **Top zsűri-kérdések:**
  * *„Mi a különbség a SAR (Spatial Lag) és a SEM (Spatial Error) között?”* → **SAR** esetén maga a célváltozó gyűrűzik át a szomszédokba (agglomerációs/piaci spillover), **SEM** esetén a meg nem figyelt közös területi sokkok (pl. infrastruktúra, földrajz) okozzák a hibatagok korrelációját. A Lagrange-szorzó (Rao-score) teszt dönt köztük.
  * *„Mi a szomszédsági mátrix?”* → Queen-kontiguitás (közös határ vagy csúcs), sor-standardizálva (`style = "W"`).

## 2. Oaxaca–Blinder dekompozíció (`02_cross_section_spatial/04_decompositions_shapley_oaxaca.R`)

* **Mikor használd?** Ha két csoport (Kelet vs. Nyugat, város vs. vidék, KKV vs. nagyvállalat, nők vs. férfiak) közötti átlagkülönbség okát kérdezik.
* **1 mondatos prezentációs üzenet:** *„A két csoport közti X egységnyi különbség Y%-a az eltérő adottságokból (Explained – pl. képzettség, tőke), míg Z%-a strukturális/hozambeli eltérésből (Unexplained – ugyanaz az adottság máshogy térül meg) fakad.”*
* **Top zsűri-kérdés:**
  * *„Az ’Unexplained’ rész biztosan diszkrimináció vagy hatékonysági hiba?”* → Nem feltétlenül: benne vannak a megfigyelésből kimaradt minőségi tényezők is (pl. szektorösszetétel, elérhetőség), ezért óvatosan *strukturális / modellben nem magyarázott* komponensként nevezzük meg.

## 3. GAM – Generalized Additive Model (`02_cross_section_spatial/03_quantile_gam_nonlinear.R`)

* **Mikor használd?** Ha csökkenő hozadékra, telítődésre, U-alakra vagy küszöbértékre gyanakszol (vagy a Ramsey RESET teszt elbukott).
* **1 mondatos prezentációs üzenet:** *„A GAM modell F-tesztje igazolja (p < 0,05), hogy a kapcsolat szignifikánsan nemlineáris: X értéke alatt meredek a felzárkózási hozam, e küszöb felett viszont ellaposodik a hatás.”*
* **Top zsűri-kérdés:**
  * *„Nem túltanulja (overfit) az adatot a spline?”* → A `mgcv::gam` REML/GCV büntetéssel szabályozza az effektív szabadságfokot (`edf`), és alacsony bázisfokot (`k = 5`) használunk.

## 4. Kvantilis regresszió & Fractional Logit (`02_cross_section_spatial/02_ és 03_`)

* **Mikor használd?** Kvantilis regresszió: ha más segít a sereghajtóknak (`τ = 0,10`), mint az élbolynak (`τ = 0,90`). Fractional Logit: ha az Y változó 0–1 vagy 0–100 közé korlátos index/arány.
* **1 mondatos prezentációs üzenet:** *„Az átlagos (OLS) hatás elfedi a heterogenitást: míg az alsó decilisben X húzza a fejlődést, a felső decilisben Y hatása dominál; a 0–100-as korlát miatti torzítást Fractional Logittal is ellenőriztük.”*

## 5. Panel Fix Hatások (Two-Way FE) + DiD & Event Study (`04_panel_causal_inequality/01_panel_fe_did_eventstudy.R`)

* **Mikor használd?** Több év × több egység adaton; különösen ha volt egy sokk, válság vagy szakpolitikai beavatkozás egy időponttól.
* **1 mondatos prezentációs üzenet:** *„Egység- és idő-fix hatásokkal kiszűrtük az állandó térségi adottságokat és a közös makrosokkokat; az Event Study igazolja, hogy a beavatkozás előtt nem volt eltérő trend (`t < 0`), utána viszont tartós elmozdulás látszik.”*
* **Top zsűri-kérdések:**
  * *„Miért az egységre klaszterezett standard hiba?”* → Mert ugyanazon megye/cég egymást követő évei időben korrelálnak; enélkül túl szűk lenne a konfidenciasáv.
  * *„Mi garantálja az oksági értelmezést?”* → Csak a párhuzamos trendek feltétele (`t < 0` együtthatók közel nullák); ha mégis van szelekció, *feltételes együttmozgásként / kvázi-kísérleti becslésként* fogalmazzunk.

## 6. Idősor: STL + HP-szűrő + Töréspont + VAR / Jordà LP IRF (`03_timeseries/01_ és 03_`)

* **Mikor használd?** Makró, infláció, energiafogyasztás, árak idősorain.
* **1 mondatos prezentációs üzenet:** *„Az STL és HP-szűrő leválasztotta a szezonalitást és a hosszú távú trendet, a strukturális töréspont-teszt pedig adatvezérelten igazolta a rezsimváltást; a Granger-teszt és az impulzus-válasz (IRF) megmutatja, hogy a sokk csúcsa H hónappal később gyűrűzik át.”*
* **Top zsűri-kérdések:**
  * *„Miért differenciáltátok az adatot a Granger/VAR előtt?”* → Nem stacionárius (trendelő) sorokon a közönséges regresszió látszat-korrelációt (spurious regression) okoz; az `ndiffs()` vagy log-differencia biztosítja a stacionaritást.
  * *„Miért jó a Local Projections IRF vagy az ARIMA/ETS backtest?”* → Mert nem csak a mintán belüli illeszkedést nézzük, hanem az utolsó H hónapon valódi out-of-sample előrejelzési hibát (RMSE, MAPE) mérünk és fehérzaj-maradékot ellenőrzünk (Ljung–Box).

## 7. Theil-felbontás + β- és σ-konvergencia (`04_panel_causal_inequality/02_inequality_convergence.R`)

* **Mikor használd?** Területi különbségek és felzárkózás értékelésére.
* **1 mondatos prezentációs üzenet:** *„A Theil-index additív felbontása szerint az egyenlőtlenség X%-a a nagyobb régiókon BELÜLI különbségekből adódik, és a negatív β-meredekség enyhe felzárkózást mutat.”*
* **Top zsűri-kérdés:** *„Elég a β-konvergencia a különbségek csökkenéséhez?”* → Nem! A β-konvergencia szükséges, de nem elégséges feltétele a szórás csökkenésének (σ-konvergencia, Galton-tévedés) — ezért **mindkettőt** együtt nézzük.

## 8. LASSO / Elastic Net + Random Forest PDP (`05_interpretable_ml/01_lasso_rf_importance.R`)

* **Mikor használd?** Sok korrelált változó kis mintán (LASSO), vagy ha nemlineáris interakciók mellett akartok robusztus változófontosságot ellenőrizni (Random Forest).
* **1 mondatos prezentációs üzenet:** *„Keresztvalidált LASSO-val kiszűrtük a multikollinearitásból adódó zajt, a Random Forest permutációs fontossága és PDP-görbéje pedig megerősítette a kulcsváltozók irányát és küszöbértékeit.”*
* **Top zsűri-kérdés:** *„A LASSO által kiválasztott változó egyben oksági tényező is?”* → Nem: erős kollinearitás mellett két hasonló mutató közül önkényesen választ egyet (ezért jó mellé az `alpha = 0,5` Elastic Net és a közgazdasági elmélet).

## 9. Univerzális Q&A túlélő mondatok (ha megfogós kérdés jön)
1. **„És mi van Budapest / az outlierek nélkül?”** → *„Külön lefuttattuk a robusztussági tesztet a Cook-outlierek / Budapest nélkül és M-becsléssel (`rlm`) is — a fő irány és szignifikancia változatlan maradt.”*
2. **„Nem endogén / fordított az okság?”** → *„Jogos felvetés; keresztmetszeten nem állítunk szigorú kauzalitást, hanem feltételes együttmozgást / strukturális mintázatot azonosítunk, aminek időbeli és panel-irányú ellenőrzésére mutattuk a késleltetett / fix hatásos eredményeket.”*
3. **„Mire elég 1 óra / mi lenne a következő lépés?”** → *„Ha több időnk és mikroadatunk (település/vállalat szintű panel) lenne, a feltárt küszöbértékeket instrumentális változóval vagy párosított (PSM) kontrollcsoporttal tesztelnénk tovább.”*
