# Canva Prezentációs Sablon Útmutató (KSH STAT WARS UNI 2026 Döntő)

A 2. fordulós Canva prezentációtok (`Optimizers_2_fordulo`) letisztult, meleg krém–eszpresszó–bronz vizuális világa kifejezetten erős — érdemes **ebből duplikálva** felépíteni egy **15 diás moduláris döntős sablont**, majd a helyszínen csak kitörölni a nem használt 5–7 diát.

---

## 1. Pontos arculati adatok (ezeket használja az R `theme_statwars()` is!)

| Elem | Használt érték (2. fordulós `.pptx` alapján) | Mire használd? |
|---|---|---|
| **Háttérszín** | `#FAF7F0` (meleg krém) | Minden dia és minden R ábra háttere (nincs fehér doboz-effektus!) |
| **Fő szöveg / cím** | `#331B0D` (sötét eszpresszó) | Diacímek, tengelyfeliratok, fő KPI-számok |
| **Másodlagos kiemelés** | `#8C7753` (bronz) / `#A5958B` (taupe) | Alcímek, elválasztó vonalak, forrásmegjelölés |
| **Kiemelő adatszínek** | `#1F4E79` (mélykék) / `#B23A2B` (terrakotta) / `#2E6F63` (pávazöld) | Az R grafikonok fő színei + dobozkeretek a Canvában |
| **Betűtípusok** | `Open Sauce` / `Open Sauce Bold` | Címsorok 24–28 pt félkövér, szöveg min. 14–15 pt |

---

## 2. Javasolt 15 diás moduláris Canva sablon-lista

Duplikáljátok a 2. fordulós Canva fájlt `Optimizers_Donto_Sablon_2026` néven, töröljétek a régi szövegeket/ábrákat, és tartsátok meg / hozzátok létre ezt a 15 sablondiát (a döntőben 8–10 marad benn):

### Kötelező keretdiák (4 db)
1. **Címdia:** `[TÉMÁHOZ IGAZÍTOTT FŐCÍM]` | `OPTIMIZERS` | Dudás Ágoston, Sélley László Balázs | KSH STAT WARS UNI 2026 – Döntő.
2. **Executive Summary (1. tartalmi dia!):**
   * Felül: 1 kiemelt barna keretes sáv: **„Fő válasz / TL;DR 1 mondatban”**.
   * Középen: **3 nagy KPI-kártya** (nagy szám + 1 soros magyarázat, pl. `+38%`, `R² = 84%`, `p < 0,001`).
   * Alul: 3 kulcsmegállapítás röviden.
3. **Adat & Módszertani Pipeline:** 4 nyilas lépéskártya (*1. Adattisztítás & KSH-illesztés → 2. Feltárás & Térbeli/Időbeli mintázat → 3. Ökonometriai / ML modell → 4. Robusztusság & Javaslatok*).
4. **Záródia – Szakpolitikai javaslatok & Limitációk:**
   * Bal/közép 70%: **3 konkrét javaslat kártya** (*Mit? Kinek? Várható hatás?*).
   * Jobb 30% (halvány bronz doboz): **„Korlátok & További lépések”** (pl. okság vs. korreláció, hiányzó kontrollok, adatévek határa — *ez eleve megválaszolja a zsűri kritikáinak felét!*).

### Rugalmas elemzési layoutok (ebből válogattok élőben, 11 db)
5. **Nagy bal ábra (`wide`) + jobb 3 bullet + alul 1 kiemelt Takeaway doboz** *(ez lesz a fő igásló — tegyetek belőle 3 példányt a sablonba!)*.
6. **Nagy jobb ábra (`wide`) + bal szöveg** *(ritmusváltásnak 1–2 példány)*.
7. **2 ábra egymás mellett (`half` + `half`) + alul közös Takeaway sáv** *(pl. Hisztogram + Térkép, vagy Shapley + Oaxaca — 2 példány)*.
8. **Térképes + Top/Bottom 5 rangsor dia** *(Bal 62%: `map` elrendezésű Magyarország térkép; Jobb 38%: Top 5 / Bottom 5 Lollipop vagy táblázat)*.
9. **Komplex táblázat / Modell-összehasonlítás dia** *(teljes szélességű PNG táblázat a `02_export_tables_png.R`-ből + alatta 2 kiemelő sáv)*.
10. **Robusztussági & Diagnosztikai Pajzs dia** *(Bal oldalon: Forest Plot / Event Study / Backtest ábra; Jobb oldalon: 3 pipa-kártya: 1. Diagnosztika OK, 2. Outlier-szűrt minta stabil, 3. Alternatív modell egyezik)*.
11. **4-kártyás Klaszter / Szegmens Profil dia** *(4 egyforma kártya a 4 klaszter nevével, elemszámával és kulcsjellemzőivel, alatta vagy mellette a Hőtérkép)*.

---

## 3. Arany szabályok a helyszíni diázáshoz (idő- és pontmentő!)

1. **Akciócím (Action Title) minden dián:** Soha ne írjátok azt, hogy *„Regressziós eredmények”*. Írjátok azt, ami az ábráról leolvasható: ***„A végzettség magyarázza a területi fejlettségi különbségek 62%-át”***. Ha a zsűri csak a diacímeket olvassa végig, akkor is megérti a teljes sztorit.
2. **Képcsere 1 kattintással:** A Canvában ne sima képeket, hanem **Kereteket (Frames)** tegyetek a sablonba pontos `16:10` / `9:5.5` aránnyal, akkor az R-ből kimentett PNG-t elég ráhúzni a keretre!
3. **Helyszíni vészterv (KRITIKUS!):**
   * Idegen gépen a **Canva 2FA belépés** telefon nélkül vagy korlátozott hálózaton akadhat!
   * **A verseny előtt itthon exportáljátok le a kész 15 diás Canva sablont `.pptx`-ként**, és mentsétek be ide: `07_slides_canva_guide/Statwars_Sablon_Backup.pptx` (vagy nyissátok meg PowerPointban a helyszínen, ha a Canva akad).
   * Ellenőrizzétek itthon a `.pptx` exportban, hogy az *Open Sauce* fontok olvashatók-e a KSH-s Windows gépen is (szükség esetén legyen fallback `Calibri`/`Segoe UI` variáns, hogy ne csússzanak szét a dobozok).
4. **2 gépes munkamegosztás Canvában:** Mindkét gépen legyen belépve ugyanabba a Canva prezentációba (vagy Gép B szerkeszti a Canvát, és Gép A egy közös OneDrive/Google Drive/pendrive mappába dobja az elkészült `abrak/*.png` fájlokat).
