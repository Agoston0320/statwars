# ==============================================================================
# 01_adatelokeszites/01_beolvasas_tisztitas.R - Adatbeolvasás, áttekintés, tisztítás
# ==============================================================================
library(tidyverse); library(readxl)

# ADAT: Cél a tidy (long) forma: 1 sor = 1 megfigyelés (pl. megye vagy megye x év), 1 oszlop = 1 változó.

# --- 1. Adatok beolvasása ---
df <- read_csv("adat.csv", na = c("", "NA", "-", "..", "...", "x"))     # sima UTF-8 vesszős CSV
df <- read_csv2("adat.csv", locale = locale(encoding = "Windows-1250"), na = c("", "NA", "-", "..", "...", "x")) # pontosvesszős magyar CSV
excel_sheets("adat.xlsx")                                                # Excel munkalapok nevei
df <- read_excel("adat.xlsx", sheet = 1, skip = 1)                       # skip = kihagyott fejléc sorok

# --- 2. Adat felépítésének átnézése ---
glimpse(df); summary(df); head(df, 10); names(df)
df |> count(csoport, sort = TRUE)

# --- 3. Változótípusok átírása & faktorizálás ---
df <- df |> mutate(
  csoport = as_factor(csoport),
  ertek   = ertek |> as.character() |> str_remove_all("\\s") |> parse_number(locale = locale(decimal_mark = ",")),
  datum   = ymd(datum_str)
)

# --- 4. Sorok / oszlopok törlése & szűrés ---
df <- df |> select(-felesleges_oszlop) |> slice(-n()) |> filter(ev >= 2020, !is.na(y))

# --- 5. Cellák felbontása összetevőire (pl. év-hónap-nap) ---
df <- df |> separate_wider_delim(datum_str, delim = "-", names = c("ev", "honap", "nap"))
df <- df |> mutate(ev = year(datum), honap = month(datum), nap = day(datum))

# --- 6. Wide <-> Long váltás ---
df_long <- df |> pivot_longer(`2020`:`2024`, names_to = "ev", values_to = "ertek", names_transform = list(ev = as.integer))
df_wide <- df_long |> pivot_wider(names_from = ev, values_from = ertek)

# --- 7. Táblák összekapcsolása & Időbeli/területi aggregálás ---
df <- df |> left_join(masik_df, by = "kulcs")     # figyelj: duplikált kulcsnál megduplázódnak a sorok (relationship = "many-to-one")
df_agg <- df |> summarise(atlag = mean(y, na.rm = TRUE), osszeg = sum(y, na.rm = TRUE), .by = c(regio, ev))

# --- 8. Duplikátumok & Szöveges / kategóriaváltozók normalizálása ---
sum(duplicated(df))
df <- df |> distinct()
df <- df |> mutate(
  nev     = nev |> str_squish() |> str_to_lower(),
  csoport = fct_recode(csoport, "Nyugat" = "nyugat-mo"),
  csoport = fct_lump_n(csoport, n = 5, other_level = "Egyéb")
)
