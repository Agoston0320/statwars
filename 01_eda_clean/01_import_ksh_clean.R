# ==============================================================================
# 01_eda_clean/01_import_ksh_clean.R
# KSH STAT WARS UNI 2026 - KSH-kompatibilis adatbeolvasás és adattisztítás
# ==============================================================================
# Mikor használd? A döntő első 5 percében! Kezeli a tipikus KSH Excel / CSV /
#   STADAT buktatókat: fejléc-ugrás, lábléc-törlés, UTF-8 vs Windows-1250,
#   pontosvessző + tizedesvessző, ".." / "-" / "N/A", ezres szóközök és NBSP,
#   ékezetes oszlopnevek és széles (évenkénti oszlopos) táblázatok pivotálása.
# Mit ad ki? Tiszta `df` táblát (tibble) és oszlop-összesítőt.
# Csomagigény: readxl, readr, dplyr, tidyr, stringr (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "tidyr", "readr", "stringr", "readxl"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO     <- TRUE
FAJL_UTVONAL <- "Adatok.xlsx"     # pl. "adat.xlsx" vagy "adat.csv"
MUNKALAP     <- 1                 # Excel munkalap neve vagy sorszáma
SKIP_SOROK   <- 0                 # Hány cím/alcím sort kell átugrani az elején?
LABLEC_SOROK <- 0                 # Hány lábjegyzet sort kell levágni a végéről?
CSV_SEP      <- ";"               # ";" vagy ","
CSV_DEC      <- ","               # "," vagy "."
CSV_ENC      <- "UTF-8"           # Ha rosszak az ékezetek: "Windows-1250" vagy "latin1"
# ==============================================================================

# 1. Segédfüggvények KSH adatsorokhoz ------------------------------------------

# KSH numerikus értékek tisztítása ("..", "-", "N/A", szóköz/NBSP, tizedesvessző)
parse_ksh_numeric <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  s <- as.character(x)
  s <- gsub("\u00a0", "", s, fixed = TRUE)      # Nem törő szóköz (NBSP)
  s <- gsub("\\s+", "", s)                      # Minden szóköz eltávolítása
  s <- trimws(s)
  # Hiányzó / titkosított KSH jelölések -> NA
  s[s %in% c("", "..", "...", "-", "\u2013", "\u2014", "NA", "N/A", "na", "null", "NULL", "*")] <- NA_character_
  s[grepl("^\\s*\\.\\s*$", s)] <- NA_character_
  # Ha van tizedesvessző (pl. "1234,56"), vessző -> pont
  has_comma <- grepl(",", s, fixed = TRUE)
  has_dot   <- grepl("\\.", s)
  # Ha mindkettő van (pl. angol ezres vessző "1,234.56" vs német "1.234,56")
  s[has_comma & !has_dot] <- gsub(",", ".", s[has_comma & !has_dot], fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

# Tiszta, ékezetmentes snake_case oszlopnevek (janitor csomag nélkül is működik)
clean_col_names <- function(df) {
  nms <- names(df)
  nms <- tolower(trimws(nms))
  nms <- gsub("\u00e1", "a", nms)
  nms <- gsub("\u00e9", "e", nms)
  nms <- gsub("\u00ed", "i", nms)
  nms <- gsub("[\u00f3\u00f6\u0151]", "o", nms)
  nms <- gsub("[\u00fa\u00fc\u0171]", "u", nms)
  nms <- gsub("%", "_pct", nms, fixed = TRUE)
  nms <- gsub("[^a-z0-9]+", "_", nms)
  nms <- gsub("^_+|_+$", "", nms)
  nms[nms == ""] <- paste0("col_", which(nms == ""))
  names(df) <- make.unique(nms, sep = "_")
  df
}

# KSH tábla beolvasása automatikus vagy explicit lábléc-levágással
read_ksh_file <- function(path, sheet = 1, skip = 0, tail_drop = 0,
                          sep = ";", dec = ",", encoding = "UTF-8") {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("xlsx", "xls")) {
    cat("Excel munkalapok:", paste(readxl::excel_sheets(path), collapse = ", "), "\n")
    raw <- readxl::read_excel(path, sheet = sheet, skip = skip, col_types = "text")
  } else if (ext %in% c("csv", "txt")) {
    raw <- read.csv(
      path, sep = sep, dec = dec, fileEncoding = encoding,
      stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character"
    )
  } else {
    stop("Nem támogatott fájlkiterjesztés: ", ext)
  }

  raw <- tibble::as_tibble(raw)
  # Üres sorok eldobása
  all_na_row <- apply(raw, 1, function(r) all(is.na(r) | trimws(as.character(r)) == ""))
  raw <- raw[!all_na_row, , drop = FALSE]

  if (tail_drop > 0 && nrow(raw) > tail_drop) {
    raw <- raw[1:(nrow(raw) - tail_drop), , drop = FALSE]
  }
  raw
}

# Széles KSH éves tábla -> hosszú panel formátum (pl. 2015..2025 oszlopok)
pivot_ksh_years <- function(df, year_pattern = "^(19|20)\\d{2}$",
                            names_to = "ev", values_to = "ertek") {
  year_cols <- grep(year_pattern, names(df), value = TRUE)
  if (length(year_cols) == 0) stop("Nem található évszám oszlop a mintával: ", year_pattern)
  df %>%
    tidyr::pivot_longer(cols = dplyr::all_of(year_cols), names_to = names_to, values_to = values_to) %>%
    dplyr::mutate(
      !!names_to := as.integer(.data[[names_to]]),
      !!values_to := parse_ksh_numeric(.data[[values_to]])
    )
}

# Automatikus típusfelismerés: szöveges numerikus oszlopok konvertálása
auto_parse_ksh_columns <- function(df, min_numeric_share = 0.7) {
  for (col in names(df)) {
    if (is.character(df[[col]])) {
      non_empty <- df[[col]][!is.na(df[[col]]) & trimws(df[[col]]) != ""]
      if (length(non_empty) == 0) next
      parsed <- parse_ksh_numeric(non_empty)
      # Csak akkor konvertáljuk, ha a nem üres cellák többsége szám vagy KSH hiányjel
      ksh_na <- trimws(non_empty) %in% c("..", "...", "-", "\u2013", "\u2014", "NA", "N/A", "*")
      valid_share <- mean(!is.na(parsed) | ksh_na)
      if (valid_share >= min_numeric_share && any(!is.na(parsed))) {
        df[[col]] <- parse_ksh_numeric(df[[col]])
      }
    }
  }
  df
}

# === 2. FUTTATÁS (DEMO VAGY VALÓS FÁJL) ========================================
if (isTRUE(RUN_DEMO)) {
  cat(">>> DEMO MÓD: Tipikus KSH koszos STADAT tábla tisztítása...\n")
  raw_demo <- data.frame(
    a = c("Budapest", "Pest", "Gy\u0151r-Moson-Sopron", "Borsod-Aba\u00faj-Zempl\u00e9n", "Forr\u00e1s: KSH"),
    b = c("1 245,6", "890,2", "745,0", "..", NA),
    c = c("1\u00a0310,4", "940,5", "782,1", "512,8", NA),
    d = c("5,2", "5,6", "5,0", "-", NA),
    stringsAsFactors = FALSE
  )
  names(raw_demo) <- c("Megye neve", "2022", "2023", "N\u00f6veked\u00e9s %")
  raw_demo <- tibble::as_tibble(raw_demo)
  # Lábléc eltávolítása ("Forrás:" sor)
  raw_clean <- raw_demo %>%
    dplyr::filter(!grepl("^forr\u00e1s|^megjegyz", tolower(trimws(`Megye neve`)))) %>%
    clean_col_names() %>%
    auto_parse_ksh_columns()

  cat("\nTisztított tábla:\n")
  print(raw_clean)

  panel_demo <- pivot_ksh_years(raw_clean, year_pattern = "^(20\\d{2}|x20\\d{2})$")
  # Megjegyzés: ha az oszlopnév tisztán "2022", marad "2022"
  cat("\nPanel (hosszú) formátum:\n")
  print(panel_demo)
} else {
  raw_df <- read_ksh_file(
    path = FAJL_UTVONAL, sheet = MUNKALAP, skip = SKIP_SOROK,
    tail_drop = LABLEC_SOROK, sep = CSV_SEP, dec = CSV_DEC, encoding = CSV_ENC
  )
  df <- raw_df %>%
    clean_col_names() %>%
    auto_parse_ksh_columns()

  cat("Sikeres beolvasás! Sorok:", nrow(df), "| Oszlopok:", ncol(df), "\n")
  cat("Oszlopnevek:\n")
  print(names(df))
  dplyr::glimpse(df)
}
