# Módszertani Puska & Zsűri Q&A Pajzs (KSH + MNB + MEKH)

Rövid, magyar nyelvű összefoglaló minden „villantós” módszerhez a repóban: **mikor érdemes bevetni**, **hogyan kell egyetlen pontos mondatban prezentálni**, és **mit kérdez róla leggyakrabban a szakmai zsűri**.

---

## 1. Térbeli statisztika: Moran’s I, LISA Hotspot & SAR/SEM (`06_teruleti_terokonometria/01_ és 02_`)

* **Mikor használd?** Ha megyei, járási vagy régiós adatod van és szemmel látszik a földrajzi tömörülés.
* **1 mondatos prezentációs üzenet:** *„A globális Moran’s I szignifikáns térbeli klasztereződést igazol (I = …, p < 0,01), a LISA-térkép pedig statisztikailag szignifikáns lemaradó (Low-Low) és húzó (High-High) gócokat különít el – ezért a területi tovagyűrűzést kezelő SAR/SEM modellt is lefuttattuk.”*
* **Top zsűri-kérdések:**
  * *„Mi a különbség a SAR (Spatial Lag) és a SEM (Spatial Error) között?”* → **SAR** esetén maga a célváltozó gyűrűzik át a szomszédokba (agglomerációs/piaci spillover), **SEM** esetén a meg nem figyelt közös területi sokkok (pl. infrastruktúra, földrajz) okozzák a hibatagok korrelációját. A Lagrange-szorzó (Rao-score) teszt dönt köztük.
  * *„Mi a szomszédsági mátrix?”* → Queen-kontiguitás (közös határ vagy csúcs), sor-standardizálva (`style = "W"`).

## 2. Oaxaca–Blinder dekompozíció (`04_okonometria/01_mindenes.R`)

* **Mikor használd?** Ha két csoport (Kelet vs. Nyugat, város vs. vidék, KKV vs. nagyvállalat, nők vs. férfiak) közötti átlagkülönbség okát kérdezik.
* **1 mondatos prezentációs üzenet:** *„A két csoport közti X egységnyi különbség Y%-a az eltérő adottságokból (Explained – pl. képzettség, tőke), míg Z%-a strukturális/hozambeli eltérésből (Unexplained – ugyanaz az adottság máshogy térül meg) fakad.”*
* **Top zsűri-kérdés:**
  * *„Az ’Unexplained’ rész biztosan diszkrimináció vagy hatékonysági hiba?”* → Nem feltétlenül: benne vannak a megfigyelésből kimaradt minőségi tényezők is (pl. szektorösszetétel, elérhetőség), ezért óvatosan *strukturális / modellben nem magyarázott* komponensként nevezzük meg.

## 3. Nemlinearitás: Szakaszonként lineáris szplájn & LOWESS (`04_okonometria/01_mindenes.R`)

* **Mikor használd?** Ha csökkenő hozadékra, telítődésre, U-alakra vagy küszöbértékre gyanakszol (vagy a Ramsey RESET teszt elbukott).
* **1 mondatos prezentációs üzenet:** *„A Ramsey RESET teszt és a szplájn modell igazolja, hogy a kapcsolat nemlineáris: a küszöbérték alatt meredek a felzárkózási hozam, felette viszont megtörik / ellaposodik a meredekség.”*
* **Top zsűri-kérdés:**
  * *„Miért pont ide tettétek a küszöbértéket?”* → Gazdasági definíció (pl. KKV-határ / átlag alatti réteg) alapján választottuk, és a paramétermentes LOWESS simítás is pontosan ugyanitt mutat megtörést.

## 4. Kvantilis regresszió (`07_sajat_extrak/02_kvantilis_regresszio.R`) & Logit (`04_okonometria/03_`)

* **Mikor használd?** Kvantilis regresszió: ha más segít a sereghajtóknak (`τ = 0,10`), mint az élbolynak (`τ = 0,90`). Logit/Probit AME: ha a célváltozó 0/1 esemény.
* **1 mondatos prezentációs üzenet:** *„Az átlagos (OLS) hatás elfedi a heterogenitást: míg az alsó decilisben X húzza a fejlődést, a felső decilisben Y hatása dominál (bootstrap konfidenciasávval igazolva).”*

## 5. Panel Fix Hatások (Two-Way FE) + DiD & Event Study (`04_okonometria/04_oksagi_es_panel_modellek.R`)

* **Mikor használd?** Több év × több egység adaton; különösen ha volt egy sokk, válság vagy szakpolitikai beavatkozás egy időponttól.
* **1 mondatos prezentációs üzenet:** *„Egység- és idő-fix hatásokkal kiszűrtük az állandó térségi adottságokat és a közös makrosokkokat; az Event Study igazolja, hogy a beavatkozás előtt nem volt eltérő trend (`t < 0`), utána viszont tartós elmozdulás látszik.”*
* **Top zsűri-kérdések:**
  * *„Miért az egységre klaszterezett standard hiba?”* → Mert ugyanazon megye/cég egymást követő évei időben korrelálnak; enélkül túl szűk lenne a konfidenciasáv.
  * *„Mi garantálja az oksági értelmezést?”* → Csak a párhuzamos trendek feltétele (`t < 0` együtthatók közel nullák); ha mégis van szelekció, *feltételes együttmozgásként / kvázi-kísérleti becslésként* fogalmazzunk.

## 6. Idősor: X-13 + Töréspont + ARIMA/ETS/VAR (`05_idosorelemzes/01_, 02_ és 03_`)

* **Mikor használd?** Makró, infláció, energiafogyasztás, árak idősorain.
* **1 mondatos prezentációs üzenet:** *„Az STL/X-13 leválasztotta a szezonalitást, a Bai–Perron és Chow-teszt pedig igazolta a strukturális töréspontot; a Granger-teszt és az IRF megmutatja, hogy a sokk H hónappal később gyűrűzik át.”*
* **Top zsűri-kérdések:**
  * *„Miért differenciáltátok az adatot a Granger/VAR előtt?”* → Nem stacionárius (trendelő) sorokon a közönséges regresszió látszat-korrelációt (spurious regression) okoz; az `ndiffs()` vagy első differencia biztosítja a stacionaritást.
  * *„Miért jó az ARIMA/ETS out-of-sample backtest?”* → Mert nem csak a mintán belüli illeszkedést nézzük, hanem a félretett teszt-időszakon mérünk előrejelzési hibát (RMSE, MAPE), Naive/SNaive benchmarkhoz viszonyítva, és fehérzaj-maradékot ellenőrzünk (`checkresiduals`).

## 7. Koncentráció & Theil-felbontás (`03_alapstatisztika/01_leiro_koncentracio_index.R`)

* **Mikor használd?** Területi különbségek, egyenlőtlenség és koncentráció értékelésére.
* **1 mondatos prezentációs üzenet:** *„A Gini, a Palma-ráta és a Theil-index additív felbontása szerint az egyenlőtlenség X%-a a nagyobb régiókon BELÜLI különbségekből adódik.”*
* **Top zsűri-kérdés:** *„Mit mér a Palma-ráta vagy a Theil a Ginihez képest?”* → A Palma-ráta kifejezetten a felső 10% és az alsó 40% szakadására érzékeny, míg a Theil-index pontosan szétbontható régiók közötti és régiókon belüli részre.

## 8. LASSO / Elastic Net (`04_okonometria/05_folytonos_predikcio_cv.R`)

* **Mikor használd?** Sok korrelált magyarázó változó esetén túltanulás (overfitting) ellen és változószelekcióra.
* **1 mondatos prezentációs üzenet:** *„Keresztvalidált LASSO-val (`lambda.1se`) kiszűrtük a multikollinearitásból adódó zajt és a valóban meghatározó tényezőket tartottuk bent.”*
* **Top zsűri-kérdés:** *„A LASSO által kiválasztott változó egyben oksági tényező is?”* → Nem: erős kollinearitás mellett két hasonló mutató közül önkényesen választ egyet (ezért jó mellé az `alpha = 0,5` Elastic Net és a közgazdasági elmélet).

## 9. Univerzális Q&A túlélő mondatok (ha megfogós kérdés jön)
1. **„És mi van Budapest / az outlierek nélkül?”** → *„Külön lefuttattuk a robusztussági tesztet a Cook-outlierek / Budapest nélkül és M-becsléssel (`rlm`) is — a fő irány és szignifikancia változatlan maradt.”*
2. **„Nem endogén / fordított az okság?”** → *„Jogos felvetés; keresztmetszeten nem állítunk szigorú kauzalitást, hanem feltételes együttmozgást / strukturális mintázatot azonosítunk, aminek időbeli és panel-irányú ellenőrzésére mutattuk a késleltetett / fix hatásos eredményeket.”*
3. **„Mire elég 1 óra / mi lenne a következő lépés?”** → *„Ha több időnk és mikroadatunk (település/vállalat szintű panel) lenne, a feltárt küszöbértékeket instrumentális változóval vagy párosított (PSM) kontrollcsoporttal tesztelnénk tovább.”*
