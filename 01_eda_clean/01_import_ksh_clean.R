# ==============================================================================
# 01_eda_clean/01_import_ksh_clean.R - KSH Excel/CSV beolvasás és tisztítás
# ==============================================================================
library(readxl)
library(readr)
library(dplyr)
library(tidyr)

# --- 1. Gyors beolvasási receptek (döntőben vedd ki a kommentből!) ---
# excel_sheets("adat.xlsx")
# df <- read_excel("adat.xlsx", sheet = 1, skip = 1)
# df <- read.csv("adat.csv", sep = ";", dec = ",", fileEncoding = "UTF-8", check.names = FALSE)
# df <- read_csv2("adat.csv", locale = locale(encoding = "Windows-1250"))

# --- 2. KSH szám- és oszlopnév-tisztító függvények ---
parse_num <- function(x) {
  if (is.numeric(x)) return(x)
  s <- gsub("\u00a0|\\s+", "", as.character(x))
  s[s %in% c("", "..", "...", "-", "–", "NA", "N/A", "*")] <- NA
  s <- gsub(",", ".", s, fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

clean_names_simple <- function(df) {
  nms <- chartr("áéíóöőúüű", "aeiooouuu", tolower(trimws(names(df))))
  nms <- gsub("[^a-z0-9]+", "_", gsub("%", "_pct", nms))
  names(df) <- make.unique(gsub("^_+|_+$", "", nms), sep = "_")
  df
}

# --- 3. Demo adat (döntőben cseréld a saját df-re!) ---
df_raw <- data.frame(
  megye = c("Budapest", "Pest", "Győr-Moson-Sopron", "Borsod-Abaúj-Zemplén", "Forrás: KSH"),
  y2022 = c("1 245,6", "890,2", "745,0", "..", NA),
  y2023 = c("1\u00a0310,4", "940,5", "782,1", "512,8", NA),
  novekedes = c("5,2", "5,6", "5,0", "-", NA)
) |> setNames(c("Megye neve", "2022", "2023", "Növekedés %"))

df_clean <- df_raw |>
  filter(!grepl("^forrás|^megjegyz", tolower(`Megye neve`))) |>
  clean_names_simple() |>
  mutate(across(c(`2022`, `2023`, novekedes_pct), parse_num))

# Széles éves oszlopok -> hosszú panel (2022, 2023 -> ev, ertek)
df_long <- df_clean |>
  pivot_longer(cols = matches("^(19|20)\\d{2}$"), names_to = "ev", values_to = "ertek") |>
  mutate(ev = as.integer(ev))

print(df_long)
