# ==============================================================================
# 01_adatelokeszites/01_beolvasas_tisztitas.R - Beolvasás, típusok, wide/long, join, aggregálás
# ==============================================================================
library(tidyverse); library(readxl)

# --- 1. Adatok beolvasása (döntőben vedd ki a kommentből a fájlod szerint!) ---
# excel_sheets("adat.xlsx")
# df <- read_excel("adat.xlsx", sheet = 1, skip = 1)
# df <- read_csv2("adat.csv", locale = locale(encoding = "UTF-8")) # vagy "Windows-1250"
# df <- read_delim("adat.csv", delim = ";", locale = locale(decimal_mark = ","))

parse_num <- function(x) {
  x |> as.character() |> str_remove_all("[\u00a0\\s]") |>
    na_if("..") |> na_if("...") |> na_if("-") |> na_if("–") |> na_if("N/A") |>
    str_replace_all(",", ".") |> parse_number(na = c("", "NA"))
}
norm_txt <- function(x) x |> str_squish() |> str_to_lower() |> chartr("áéíóöőúüű", "aeiooouuu", x = _)

# --- Demo adat (döntőben cseréld a saját df-re!) ---
df_raw <- tibble(
  megye     = c("  Budapest ", "Pest ", "Pest ", "Győr-Moson-Sopron", "Forrás: KSH"),
  datum_str = c("2024-03-15", "2024-03-15", "2024-03-15", "2024-06-20", NA),
  `2022`    = c("1 245,6", "890,2", "890,2", "745,0", NA),
  `2023`    = c("1\u00a0310,4", "940,5", "940,5", "782,1", NA),
  felesleg  = 1:5
)
regio_tabla <- tibble(megye_kulcs = c("budapest", "pest", "gyormosonsopron"),
                      regio = c("Közép-Mo.", "Közép-Mo.", "Nyugat-Dunántúl"))

# 2. Szűrés, oszlop-törlés, duplikátumok, cellabontás, típusok, normalizálás
df_clean <- df_raw |>
  filter(!str_detect(str_to_lower(str_squish(megye)), "^forrás")) |>
  select(-felesleg) |>
  distinct() |>
  separate_wider_delim(datum_str, delim = "-", names = c("ev", "ho", "nap")) |>
  mutate(
    across(c(ev, ho, nap), as.integer),
    megye_kulcs = str_remove_all(norm_txt(megye), "[^a-z]"),
    megye       = as_factor(str_squish(megye)),
    across(c(`2022`, `2023`), parse_num)
  )

# 3. Wide <-> Long váltás + Join + Területi aggregálás
df_long <- df_clean |>
  pivot_longer(c(`2022`, `2023`), names_to = "ev_adat", values_to = "ertek") |>
  mutate(ev_adat = as.integer(ev_adat)) |>
  left_join(regio_tabla, by = "megye_kulcs")

df_wide  <- pivot_wider(df_long, names_from = ev_adat, values_from = ertek, names_prefix = "y_")
df_regio <- df_long |> summarise(atlag = mean(ertek, na.rm = TRUE), .by = c(regio, ev_adat))

print(df_regio)
