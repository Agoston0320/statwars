# ==============================================================================
# 00_setup/00_packages.R
# KSH STAT WARS UNI 2026 - Csomagbetöltő és biztonságos telepítő (Windows-barát)
# ==============================================================================
# Mikor használd? Minden elemzés elején hívd meg: source("00_setup/00_packages.R")
# Mit ad ki? Betölti a szükséges csomagokat; a hiányzókat Windows binary-ként
#   próbálja telepíteni (így nem kell Rtools), és ha egy opcionális csomag nem
#   telepíthető, nem állítja le a szkriptet.
# ==============================================================================

CORE_PKGS <- c(
  "dplyr", "tidyr", "readr", "stringr", "forcats", "ggplot2",
  "readxl", "writexl", "scales", "ggrepel", "broom"
)

EXTRA_PKGS <- c(
  "sf", "spdep", "spatialreg", "fixest", "mgcv", "quantreg",
  "car", "lmtest", "sandwich", "forecast", "strucchange", "vars",
  "glmnet", "marginaleffects", "modelsummary", "corrplot", "ranger",
  "gt", "patchwork", "janitor"
)

ensure_packages <- function(pkgs = CORE_PKGS, install_missing = TRUE, quiet = FALSE) {
  if (length(pkgs) == 0) return(invisible(list(loaded = character(0), failed = character(0))))

  # CRAN tükör beállítása nem-interaktív vagy friss RStudio munkamenethez
  repos <- getOption("repos")
  if (is.null(repos) || is.na(repos["CRAN"]) || repos["CRAN"] == "@CRAN@") {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }

  pkg_type <- if (.Platform$OS.type == "windows") "binary" else getOption("pkgType")
  installed <- rownames(installed.packages())

  missing_pkgs <- setdiff(pkgs, installed)
  if (length(missing_pkgs) > 0 && isTRUE(install_missing)) {
    if (!quiet) {
      message("Hiányzó csomagok telepítése (", pkg_type, "): ", paste(missing_pkgs, collapse = ", "))
    }
    for (p in missing_pkgs) {
      tryCatch(
        install.packages(p, type = pkg_type, dependencies = TRUE, quiet = TRUE),
        error = function(e) {
          message("  [FIGYELEM] Nem sikerült telepíteni: ", p, " (", conditionMessage(e), ")")
        },
        warning = function(w) {
          # Binary nem elérhető figyelmeztetés elkapása összeomlás nélkül
        }
      )
    }
  }

  loaded <- character(0)
  failed <- character(0)

  for (p in pkgs) {
    ok <- suppressPackageStartupMessages(
      tryCatch(require(p, character.only = TRUE, quietly = TRUE), error = function(e) FALSE)
    )
    if (isTRUE(ok)) {
      loaded <- c(loaded, p)
    } else {
      failed <- c(failed, p)
    }
  }

  if (!quiet) {
    cat("=== CSOMAG ELLENŐRZÉS ===\n")
    cat("Betöltve (", length(loaded), "): ", paste(loaded, collapse = ", "), "\n", sep = "")
    if (length(failed) > 0) {
      cat("Nem elérhető (", length(failed), "): ", paste(failed, collapse = ", "), "\n", sep = "")
    }
  }

  invisible(list(loaded = loaded, failed = failed))
}

# Ha közvetlenül futtatják ezt a fájlt, ellenőrizze a CORE_PKGS csomagokat
if (sys.nframe() == 0) {
  ensure_packages(CORE_PKGS, install_missing = FALSE)
}
