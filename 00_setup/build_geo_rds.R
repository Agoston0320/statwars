# ==============================================================================
# 00_setup/build_geo_rds.R - Magyar térképek egyszeri előkészítése .rds-be
# ==============================================================================
library(tidyverse); library(sf)
source("00_setup/00_theme_helpers.R")
sf_use_s2(FALSE)

shp_dir <- "../../Adat/hun_geo"
out_dir <- "00_setup/geo_rds"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

megye_lookup <- tibble(
  adm1_raw = c("Bacs Kiskun", "Baranya", "Bekes", "Borsod Abauj Zemplen", "Budapest",
               "Csongrad", "Fejer", "Gyor Moson Sopron", "Hajdu Bihar", "Heves",
               "Jasz Nagykun Szolnok", "Komarom Esztergom", "Nograd", "Pest megye", "Somogy",
               "Szabolcs Szatmar Bereg", "Tolna", "Vas", "Veszprem", "Zala"),
  megye_nev = c("Bács-Kiskun", "Baranya", "Békés", "Borsod-Abaúj-Zemplén", "Budapest",
                "Csongrád-Csanád", "Fejér", "Győr-Moson-Sopron", "Hajdú-Bihar", "Heves",
                "Jász-Nagykun-Szolnok", "Komárom-Esztergom", "Nógrád", "Pest", "Somogy",
                "Szabolcs-Szatmár-Bereg", "Tolna", "Vas", "Veszprém", "Zala"),
  regio_8 = c("Dél-Alföld", "Dél-Dunántúl", "Dél-Alföld", "Észak-Magyarország", "Budapest",
              "Dél-Alföld", "Közép-Dunántúl", "Nyugat-Dunántúl", "Észak-Alföld", "Észak-Magyarország",
              "Észak-Alföld", "Közép-Dunántúl", "Észak-Magyarország", "Pest", "Dél-Dunántúl",
              "Észak-Alföld", "Dél-Dunántúl", "Nyugat-Dunántúl", "Közép-Dunántúl", "Nyugat-Dunántúl"),
  regio_7 = c("Dél-Alföld", "Dél-Dunántúl", "Dél-Alföld", "Észak-Magyarország", "Közép-Magyarország",
              "Dél-Alföld", "Közép-Dunántúl", "Nyugat-Dunántúl", "Észak-Alföld", "Észak-Magyarország",
              "Észak-Alföld", "Közép-Dunántúl", "Észak-Magyarország", "Közép-Magyarország", "Dél-Dunántúl",
              "Észak-Alföld", "Dél-Dunántúl", "Nyugat-Dunántúl", "Közép-Dunántúl", "Nyugat-Dunántúl"),
  nagyr_3 = c("Alföld és Észak", "Dunántúl", "Alföld és Észak", "Alföld és Észak", "Közép-Magyarország",
              "Alföld és Észak", "Dunántúl", "Dunántúl", "Alföld és Észak", "Alföld és Észak",
              "Alföld és Észak", "Dunántúl", "Alföld és Észak", "Közép-Magyarország", "Dunántúl",
              "Alföld és Észak", "Dunántúl", "Dunántúl", "Dunántúl", "Dunántúl")
)

clean_sf <- function(x) st_make_valid(st_simplify(st_transform(x, 4326), dTolerance = 0.0025, preserveTopology = TRUE))

shp0 <- st_read(file.path(shp_dir, "hun_admin0.shp"), quiet = TRUE)
shp1 <- st_read(file.path(shp_dir, "hun_admin1.shp"), quiet = TRUE)
shp2 <- st_read(file.path(shp_dir, "hun_admin2.shp"), quiet = TRUE)

hun_orszaghatar <- shp0 |> transmute(orszag = "Magyarország", geometry) |> clean_sf()
saveRDS(hun_orszaghatar, file.path(out_dir, "hun_orszaghatar.rds"))

hun_megyek <- shp1 |>
  left_join(megye_lookup, by = c("adm1_name" = "adm1_raw")) |>
  mutate(clean_name = clean_hun_name(megye_nev)) |>
  select(adm1_pcode, megye_nev, regio_8, regio_7, nagyr_3, clean_name, geometry) |>
  clean_sf()
saveRDS(hun_megyek, file.path(out_dir, "hun_megyek.rds"))

hun_regiok_8 <- hun_megyek |> group_by(regio_8, nagyr_3) |> summarise(.groups = "drop") |>
  mutate(clean_name = clean_hun_name(regio_8)) |> st_make_valid()
saveRDS(hun_regiok_8, file.path(out_dir, "hun_regiok_8.rds"))

hun_regiok_7 <- hun_megyek |> group_by(regio_7, nagyr_3) |> summarise(.groups = "drop") |>
  mutate(clean_name = clean_hun_name(regio_7)) |> st_make_valid()
saveRDS(hun_regiok_7, file.path(out_dir, "hun_regiok_7.rds"))

shp2_clean <- shp2 |> left_join(megye_lookup, by = c("adm1_name" = "adm1_raw"))
bp_sf <- st_sf(
  adm2_pcode = "HU005000", jaras_nev = "Budapest", megye_nev = "Budapest",
  regio_8 = "Budapest", regio_7 = "Közép-Magyarország", nagyr_3 = "Közép-Magyarország",
  is_budapest = TRUE, clean_name = "budapest",
  geometry = st_sfc(st_union(filter(shp2_clean, adm1_name == "Budapest")), crs = st_crs(shp2_clean))
)
jarasok <- shp2_clean |>
  filter(adm1_name != "Budapest") |>
  mutate(
    jaras_nev = str_remove(adm2_name, regex(" jaras$", ignore_case = TRUE)),
    jaras_nev = case_match(jaras_nev, "Godollo Regional Unit" ~ "Gödöllői",
                           "Nyiregyhazi" ~ "Nyíregyházai", .default = jaras_nev),
    is_budapest = FALSE, clean_name = clean_hun_name(jaras_nev)
  ) |>
  select(adm2_pcode, jaras_nev, megye_nev, regio_8, regio_7, nagyr_3, is_budapest, clean_name, geometry)

hun_jarasok <- bind_rows(jarasok, bp_sf) |> clean_sf()
saveRDS(hun_jarasok, file.path(out_dir, "hun_jarasok.rds"))
cat("Kész 5 .rds fájl!\n")
