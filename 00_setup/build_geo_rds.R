# ==============================================================================
# 00_setup/build_geo_rds.R
# KSH STAT WARS UNI 2026 - Könnyített magyar térképi .rds fájlok legyártása
# ==============================================================================
# Mikor használd? Előkészítésként egyszer futtatandó (a kész .rds fájlok mennek
#   a GitHub repóba, így a döntőben 5 sorból rajzolható minden térkép!).
# Kimenet (00_setup/geo_rds/):
#   - hun_megyek.rds      (20 egység: 19 vármegye + Budapest)
#   - hun_regiok_8.rds    (8 NUTS-2 régió: Budapest és Pest külön)
#   - hun_regiok_7.rds    (7 klasszikus statisztikai régió)
#   - hun_jarasok.rds     (175 egység: 174 vidéki járás + 1 összevont Budapest)
#   - hun_orszaghatar.rds (1 országhatár kontúr)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
})

sf_use_s2(FALSE)

# Segédfüggvény a clean_hun_name betöltéséhez
if (file.exists("00_setup/00_theme_helpers.R")) {
  source("00_setup/00_theme_helpers.R")
  shp_dir <- file.path("..", "..", "Adat", "hun_geo")
  adat_csv <- file.path("..", "..", "Adat", "Adatok.csv")
  out_dir <- file.path("00_setup", "geo_rds")
} else {
  # KSH gyökérből futtatva
  pb_root <- file.path("D\u00f6nt\u0151", "statwars-2026-playbook")
  source(file.path(pb_root, "00_setup", "00_theme_helpers.R"))
  shp_dir <- file.path("Adat", "hun_geo")
  adat_csv <- file.path("Adat", "Adatok.csv")
  out_dir <- file.path(pb_root, "00_setup", "geo_rds")
}

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
stopifnot(dir.exists(shp_dir))

cat(">>> Shapefile-ok beolvasása innen:", shp_dir, "\n")
shp0 <- st_read(file.path(shp_dir, "hun_admin0.shp"), quiet = TRUE)
shp1 <- st_read(file.path(shp_dir, "hun_admin1.shp"), quiet = TRUE)
shp2 <- st_read(file.path(shp_dir, "hun_admin2.shp"), quiet = TRUE)

# Vármegye -> hivatalos ékezetes név + régió besorolások
megye_lookup <- data.frame(
  adm1_raw = c(
    "Bacs Kiskun", "Baranya", "Bekes", "Borsod Abauj Zemplen", "Budapest",
    "Csongrad", "Fejer", "Gyor Moson Sopron", "Hajdu Bihar", "Heves",
    "Jasz Nagykun Szolnok", "Komarom Esztergom", "Nograd", "Pest megye", "Somogy",
    "Szabolcs Szatmar Bereg", "Tolna", "Vas", "Veszprem", "Zala"
  ),
  megye_nev = c(
    "B\u00e1cs-Kiskun", "Baranya", "B\u00e9k\u00e9s", "Borsod-Aba\u00faj-Zempl\u00e9n", "Budapest",
    "Csongr\u00e1d-Csan\u00e1d", "Fej\u00e9r", "Gy\u0151r-Moson-Sopron", "Hajd\u00fa-Bihar", "Heves",
    "J\u00e1sz-Nagykun-Szolnok", "Kom\u00e1rom-Esztergom", "N\u00f3gr\u00e1d", "Pest", "Somogy",
    "Szabolcs-Szatm\u00e1r-Bereg", "Tolna", "Vas", "Veszpr\u00e9m", "Zala"
  ),
  regio_8 = c(
    "D\u00e9l-Alf\u00f6ld", "D\u00e9l-Dun\u00e1nt\u00fal", "D\u00e9l-Alf\u00f6ld", "\u00c9szak-Magyarorsz\u00e1g", "Budapest",
    "D\u00e9l-Alf\u00f6ld", "K\u00f6z\u00e9p-Dun\u00e1nt\u00fal", "Nyugat-Dun\u00e1nt\u00fal", "\u00c9szak-Alf\u00f6ld", "\u00c9szak-Magyarorsz\u00e1g",
    "\u00c9szak-Alf\u00f6ld", "K\u00f6z\u00e9p-Dun\u00e1nt\u00fal", "\u00c9szak-Magyarorsz\u00e1g", "Pest", "D\u00e9l-Dun\u00e1nt\u00fal",
    "\u00c9szak-Alf\u00f6ld", "D\u00e9l-Dun\u00e1nt\u00fal", "Nyugat-Dun\u00e1nt\u00fal", "K\u00f6z\u00e9p-Dun\u00e1nt\u00fal", "Nyugat-Dun\u00e1nt\u00fal"
  ),
  regio_7 = c(
    "D\u00e9l-Alf\u00f6ld", "D\u00e9l-Dun\u00e1nt\u00fal", "D\u00e9l-Alf\u00f6ld", "\u00c9szak-Magyarorsz\u00e1g", "K\u00f6z\u00e9p-Magyarorsz\u00e1g",
    "D\u00e9l-Alf\u00f6ld", "K\u00f6z\u00e9p-Dun\u00e1nt\u00fal", "Nyugat-Dun\u00e1nt\u00fal", "\u00c9szak-Alf\u00f6ld", "\u00c9szak-Magyarorsz\u00e1g",
    "\u00c9szak-Alf\u00f6ld", "K\u00f6z\u00e9p-Dun\u00e1nt\u00fal", "\u00c9szak-Magyarorsz\u00e1g", "K\u00f6z\u00e9p-Magyarorsz\u00e1g", "D\u00e9l-Dun\u00e1nt\u00fal",
    "\u00c9szak-Alf\u00f6ld", "D\u00e9l-Dun\u00e1nt\u00fal", "Nyugat-Dun\u00e1nt\u00fal", "K\u00f6z\u00e9p-Dun\u00e1nt\u00fal", "Nyugat-Dun\u00e1nt\u00fal"
  ),
  nagyr_3 = c(
    "Alf\u00f6ld \u00e9s \u00c9szak", "Dun\u00e1nt\u00fal", "Alf\u00f6ld \u00e9s \u00c9szak", "Alf\u00f6ld \u00e9s \u00c9szak", "K\u00f6z\u00e9p-Magyarorsz\u00e1g",
    "Alf\u00f6ld \u00e9s \u00c9szak", "Dun\u00e1nt\u00fal", "Dun\u00e1nt\u00fal", "Alf\u00f6ld \u00e9s \u00c9szak", "Alf\u00f6ld \u00e9s \u00c9szak",
    "Alf\u00f6ld \u00e9s \u00c9szak", "Dun\u00e1nt\u00fal", "Alf\u00f6ld \u00e9s \u00c9szak", "K\u00f6z\u00e9p-Magyarorsz\u00e1g", "Dun\u00e1nt\u00fal",
    "Alf\u00f6ld \u00e9s \u00c9szak", "Dun\u00e1nt\u00fal", "Dun\u00e1nt\u00fal", "Dun\u00e1nt\u00fal", "Dun\u00e1nt\u00fal"
  ),
  stringsAsFactors = FALSE
)

simplify_valid <- function(x, tol = 0.0025) {
  x <- st_transform(x, 4326)
  x <- st_simplify(x, dTolerance = tol, preserveTopology = TRUE)
  st_make_valid(x)
}

# 1. Országhatár
hun_orszaghatar <- shp0 %>%
  transmute(orszag = "Magyarorsz\u00e1g", geometry) %>%
  simplify_valid(tol = 0.0025)
saveRDS(hun_orszaghatar, file.path(out_dir, "hun_orszaghatar.rds"))

# 2. Vármegyék (20 egység)
hun_megyek <- shp1 %>%
  left_join(megye_lookup, by = c("adm1_name" = "adm1_raw")) %>%
  mutate(clean_name = clean_hun_name(megye_nev)) %>%
  select(adm1_pcode, megye_nev, regio_8, regio_7, nagyr_3, clean_name, geometry) %>%
  simplify_valid(tol = 0.0025)
stopifnot(nrow(hun_megyek) == 20, !any(is.na(hun_megyek$megye_nev)))
saveRDS(hun_megyek, file.path(out_dir, "hun_megyek.rds"))

# 3. 8 NUTS-2 régió
hun_regiok_8 <- hun_megyek %>%
  group_by(regio_8, nagyr_3) %>%
  summarise(.groups = "drop") %>%
  mutate(clean_name = clean_hun_name(regio_8)) %>%
  st_make_valid()
stopifnot(nrow(hun_regiok_8) == 8)
saveRDS(hun_regiok_8, file.path(out_dir, "hun_regiok_8.rds"))

# 4. 7 klasszikus régió
hun_regiok_7 <- hun_megyek %>%
  group_by(regio_7, nagyr_3) %>%
  summarise(.groups = "drop") %>%
  mutate(clean_name = clean_hun_name(regio_7)) %>%
  st_make_valid()
stopifnot(nrow(hun_regiok_7) == 7)
saveRDS(hun_regiok_7, file.path(out_dir, "hun_regiok_7.rds"))

# 5. Járások (174 vidéki járás + 1 összevont Budapest = 175 sor)
shp2_clean <- shp2 %>%
  left_join(megye_lookup, by = c("adm1_name" = "adm1_raw"))

bp_geom <- shp2_clean %>%
  filter(adm1_name == "Budapest") %>%
  st_union()

bp_sf <- st_sf(
  adm2_pcode  = "HU005000",
  jaras_nev   = "Budapest",
  megye_nev   = "Budapest",
  regio_8     = "Budapest",
  regio_7     = "K\u00f6z\u00e9p-Magyarorsz\u00e1g",
  nagyr_3     = "K\u00f6z\u00e9p-Magyarorsz\u00e1g",
  is_budapest = TRUE,
  clean_name  = "budapest",
  geometry    = st_sfc(bp_geom, crs = st_crs(shp2_clean))
)

jarasok_videk <- shp2_clean %>%
  filter(adm1_name != "Budapest") %>%
  mutate(
    jaras_nev = gsub(" jaras$", "", adm2_name, ignore.case = TRUE),
    jaras_nev = ifelse(jaras_nev == "Godollo Regional Unit", "G\u00f6d\u00f6ll\u0151i", jaras_nev),
    jaras_nev = ifelse(jaras_nev == "Nyiregyhazi", "Ny\u00edregyh\u00e1zi", jaras_nev),
    is_budapest = FALSE,
    clean_name = clean_hun_name(jaras_nev)
  ) %>%
  select(adm2_pcode, jaras_nev, megye_nev, regio_8, regio_7, nagyr_3, is_budapest, clean_name, geometry)

hun_jarasok <- bind_rows(jarasok_videk, bp_sf) %>%
  simplify_valid(tol = 0.0025)
stopifnot(nrow(hun_jarasok) == 175)
saveRDS(hun_jarasok, file.path(out_dir, "hun_jarasok.rds"))

# Ellenőrzés: méretek és 174/174 járás illesztés az Adatok.csv-vel
cat("\n=== MENTETT .RDS FÁJLOK ===\n")
rds_files <- list.files(out_dir, pattern = "\\.rds$", full.names = TRUE)
for (f in rds_files) {
  obj <- readRDS(f)
  cat(sprintf("  %-22s | %3d sor | %6.1f KB\n", basename(f), nrow(obj), file.size(f) / 1024))
}

if (file.exists(adat_csv)) {
  df_test <- read.csv(adat_csv, sep = ";", dec = ",", fileEncoding = "UTF-8", check.names = FALSE)
  jaras_joined <- safe_join_geo(filter(hun_jarasok, !is_budapest), df_test, df_key_col = "J\u00e1r\u00e1s")
  matched_cnt <- sum(!is.na(jaras_joined$Megye))
  cat(sprintf("Ellenőrzés Adatok.csv ellen: %d / 174 vidéki járás illesztve.\n", matched_cnt))
  stopifnot(matched_cnt == 174)
}
