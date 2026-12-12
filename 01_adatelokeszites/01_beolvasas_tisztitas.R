# ==============================================================================
# 01_adatelokeszites/01_beolvasas_tisztitas.R - Beolvasás, típusok, wide/long, join, aggregálás
# ==============================================================================
library(readxl); library(readr); library(dplyr); library(tidyr); library(stringr)

# --- 1. Adatok beolvasása (döntőben vedd ki a kommentből a fájlod szerint!) ---
# excel_sheets("adat.xlsx")
# df <- read_excel("adat.xlsx", sheet = 1, skip = 1)
# df <- read.csv("adat.csv", sep = ";", dec = ",", fileEncoding = "UTF-8", check.names = FALSE)
# df <- read_csv2("adat.csv", locale = locale(encoding = "Windows-1250"))

parse_num <- function(x) {
  s <- gsub("\u00a0|\\s+", "", as.character(x))
  s[s %in% c("", "..", "...", "-", "–", "NA", "N/A", "*")] <- NA
  suppressWarnings(as.numeric(gsub(",", ".", s, fixed = TRUE)))
}
norm_txt <- function(x) chartr("áéíóöőúüű", "aeiooouuu", tolower(str_squish(x)))

# --- Demo adat (döntőben cseréld a saját df-re!) ---
df_raw <- data.frame(
  megye     = c("  Budapest ", "Pest ", "Pest ", "Győr-Moson-Sopron", "Forrás: KSH"),
  datum_str = c("2024-03-15", "2024-03-15", "2024-03-15", "2024-06-20", NA),
  `2022`    = c("1 245,6", "890,2", "890,2", "745,0", NA),
  `2023`    = c("1 310,4", "940,5", "940,5", "782,1", NA),
  felesleg  = 1:5, check.names = FALSE
)
regio_tabla <- data.frame(megye_kulcs = c("budapest", "pest", "gyormosonsopron"),
                          regio = c("Közép-Mo.", "Közép-Mo.", "Nyugat-Dunántúl"))

# 2. Szűrés, oszlop-törlés, duplikátumok, típusok, dátum-felbontás, szöveg normalizálás
df_clean <- df_raw |>
  filter(!grepl("^forrás", tolower(trimws(megye)))) |>       # szűrés (lábléc ki)
  select(-felesleg) |>                                      # oszlop törlése
  distinct() |>                                             # duplikátumok törlése
  separate(datum_str, into = c("ev", "ho", "nap"), sep = "-", convert = TRUE) |> # cella felbontása
  mutate(
    megye_kulcs = gsub("[^a-z]", "", norm_txt(megye)),      # szöveg normalizálás
    megye       = as.factor(str_squish(megye)),             # típus átírása (factor)
    across(c(`2022`, `2023`), parse_num)                    # szöveges szám -> numeric
  )

# 3. Wide <-> Long váltás + Táblák összekapcsolása (join) + Területi aggregálás
df_long <- df_clean |>
  pivot_longer(c(`2022`, `2023`), names_to = "ev_adat", values_to = "ertek") |>
  mutate(ev_adat = as.integer(ev_adat)) |>
  left_join(regio_tabla, by = "megye_kulcs")                # táblák összekapcsolása

df_wide <- pivot_wider(df_long, names_from = ev_adat, values_from = ertek, names_prefix = "y_")
df_regio <- df_long |> group_by(regio, ev_adat) |> summarise(atlag = mean(ertek, na.rm = TRUE), .groups = "drop")

print(df_regio)
