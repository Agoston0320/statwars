# ==============================================================================
# 02_cross_section_spatial/04_decompositions_shapley_oaxaca.R
# KSH STAT WARS UNI 2026 - Shapley-Owen R2 felbontás & Oaxaca-Blinder dekompozíció
# ==============================================================================
# Mikor használd?
#   1) Shapley-Owen R2: pontosan megadja, hogy a regresszió R2-éből hány %-ot
#      magyaráz az egyes háttérváltozó (multikollinearitás mellett is igazságos).
#   2) Oaxaca-Blinder: ha két csoportot (pl. Kelet vs. Nyugat, nagyváros vs. falu,
#      nők vs. férfiak) hasonlítasz össze -> szétbontja a különbséget
#      "Adottság-hatásra" (Explained) és "Strukturális / meg nem magyarázott"
#      (Unexplained) részre! Teljesen alap-R implementáció -> 0 csomag-kockázat!
# Mit ad ki? abrak/shapley_owen_r2.png, abrak/oaxaca_blinder_felbontas.png
# Csomagigény: dplyr, ggplot2 (CORE_PKGS)
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "ggplot2"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO  <- TRUE
Y_VAR     <- "ber_ezer"
X_VARS    <- c("diploma_pct", "vallalkozas_1000", "tapasztalat_ev")
GROUP_VAR <- "regio_csoport"   # Két csoportos változó Oaxaca-Blinderhez
REF_GROUP <- "Nyugat"          # Magasabb / referencia csoport neve
CMP_GROUP <- "Kelet"           # Összehasonlított csoport neve
SAVE_DIR  <- "abrak"
# ==============================================================================

# 1. Általános egzakt Shapley-Owen R2 (bármennyi változóra <= 10) ---------------
calc_shapley_r2 <- function(df, y_var, x_vars) {
  p <- length(x_vars)
  if (p > 10) stop("Túl sok változó (>10) az egzakt Shapley-hez; előbb szűkíts LASSO-val!")
  df_cc <- df[stats::complete.cases(df[, c(y_var, x_vars)]), ]

  # Összes részhalmaz R2-jének előzetes kiszámítása bitmaszkkal
  n_sub <- 2^p
  r2_cache <- numeric(n_sub)
  r2_cache[1] <- 0 # üres halmaz (index 1 -> maszk 0)

  for (mask in 1:(n_sub - 1)) {
    bits <- which(as.logical(intToBits(mask)[1:p]))
    fmla <- stats::as.formula(paste(y_var, "~", paste(x_vars[bits], collapse = " + ")))
    r2_cache[mask + 1] <- summary(stats::lm(fmla, data = df_cc))$r.squared
  }

  shap <- stats::setNames(numeric(p), x_vars)
  fact_p <- factorial(p)
  for (j in seq_len(p)) {
    bit_j <- bitwShiftL(1L, j - 1L)
    for (mask in 0:(n_sub - 1)) {
      if (bitwAnd(mask, bit_j) == 0L) {
        s_size <- sum(as.integer(intToBits(mask)[1:p]))
        w <- factorial(s_size) * factorial(p - s_size - 1L) / fact_p
        mask_with_j <- bitwOr(mask, bit_j)
        shap[j] <- shap[j] + w * (r2_cache[mask_with_j + 1] - r2_cache[mask + 1])
      }
    }
  }

  data.frame(
    valtozo      = names(shap),
    r2_hozzajar  = as.numeric(shap),
    relativ_pct  = 100 * as.numeric(shap) / sum(shap),
    teljes_r2    = r2_cache[n_sub],
    stringsAsFactors = FALSE
  ) %>% dplyr::arrange(dplyr::desc(relativ_pct))
}

# 2. Oaxaca-Blinder Kéttagú (Twofold) Dekompozíció -----------------------------
# Y_A - Y_B = (X_A - X_B)' * beta_A  +  X_B' * (beta_A - beta_B)
#             [Adottság / Explained]    [Strukturális / Unexplained]
oaxaca_blinder <- function(df, y_var, x_vars, group_var, ref_group, cmp_group) {
  dA <- df[df[[group_var]] == ref_group, c(y_var, x_vars)]
  dB <- df[df[[group_var]] == cmp_group, c(y_var, x_vars)]
  dA <- dA[stats::complete.cases(dA), ]
  dB <- dB[stats::complete.cases(dB), ]

  fmla <- stats::as.formula(paste(y_var, "~", paste(x_vars, collapse = " + ")))
  mA <- stats::lm(fmla, data = dA)
  mB <- stats::lm(fmla, data = dB)

  bA <- stats::coef(mA)
  bB <- stats::coef(mB)
  xA <- c(1, colMeans(dA[, x_vars, drop = FALSE]))
  xB <- c(1, colMeans(dB[, x_vars, drop = FALSE]))
  names(xA) <- names(bA)
  names(xB) <- names(bB)

  mean_A <- mean(dA[[y_var]])
  mean_B <- mean(dB[[y_var]])
  gap <- mean_A - mean_B

  explained_vec   <- (xA - xB) * bA
  unexplained_vec <- xB * (bA - bB)

  detail <- data.frame(
    komponens   = names(bA),
    adottsag    = as.numeric(explained_vec),
    strukturalis = as.numeric(unexplained_vec),
    ossz_hatas  = as.numeric(explained_vec + unexplained_vec),
    stringsAsFactors = FALSE
  )

  list(
    mean_ref     = mean_A,
    mean_cmp     = mean_B,
    total_gap    = gap,
    explained    = sum(explained_vec),
    unexplained  = sum(unexplained_vec),
    explained_pct = 100 * sum(explained_vec) / gap,
    unexplained_pct = 100 * sum(unexplained_vec) / gap,
    detail       = detail
  )
}

# === 3. FUTTATÁS ==============================================================
if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  n <- 240
  grp <- rep(c("Nyugat", "Kelet"), each = n / 2)
  df <- data.frame(
    regio_csoport    = grp,
    diploma_pct      = ifelse(grp == "Nyugat", rnorm(n/2, 26, 5), rnorm(n/2, 18, 4.5)),
    vallalkozas_1000 = ifelse(grp == "Nyugat", rnorm(n/2, 72, 14), rnorm(n/2, 54, 13)),
    tapasztalat_ev   = rnorm(n, 14, 4)
  )
  # Strukturális prémium is van Nyugaton (nagyobb diploma-hozam + magasabb alap)
  df$ber_ezer <- ifelse(
    df$regio_csoport == "Nyugat",
    220 + 9.5 * df$diploma_pct + 1.8 * df$vallalkozas_1000 + 4.5 * df$tapasztalat_ev + rnorm(n, 0, 28),
    190 + 7.2 * df$diploma_pct + 1.4 * df$vallalkozas_1000 + 4.2 * df$tapasztalat_ev + rnorm(n, 0, 28)
  )
}

# Shapley-Owen futtatása
shap_df <- calc_shapley_r2(df, Y_VAR, X_VARS)
cat("\n=== 1. SHAPLEY-OWEN R2 DEKOMPOZÍCIÓ ===\n")
cat(sprintf("Teljes modell R2 = %s\n", fmt_pct(shap_df$teljes_r2[1], 1)))
print(shap_df %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3))))

p_shap <- ggplot(shap_df, aes(x = reorder(valtozo, relativ_pct), y = relativ_pct)) +
  geom_col(fill = SW_COLORS["navy"], width = 0.62) +
  geom_text(aes(label = sprintf("%.1f%%", relativ_pct)),
            hjust = -0.15, fontface = "bold", size = 4.2, color = SW_COLORS["ink"]) +
  coord_flip() +
  ylim(0, max(shap_df$relativ_pct) * 1.18) +
  theme_statwars(base_size = 13) +
  labs(
    title = "Magyar\u00e1z\u00f3er\u0151 megoszl\u00e1sa (Shapley-Owen R\u00b2 felbont\u00e1s)",
    subtitle = sprintf("A modell %s-os R\u00b2-\u00e9nek egzakt feloszt\u00e1sa a magyar\u00e1z\u00f3 v\u00e1ltoz\u00f3k k\u00f6z\u00f6tt",
                       fmt_pct(shap_df$teljes_r2[1], 1)),
    x = NULL, y = "Relat\u00edv hozz\u00e1j\u00e1rul\u00e1s az R\u00b2-hez (%)"
  )
save_plot(p_shap, "shapley_owen_r2.png", layout = "half", dir = SAVE_DIR)

# Oaxaca-Blinder futtatása
oax <- oaxaca_blinder(df, Y_VAR, X_VARS, GROUP_VAR, REF_GROUP, CMP_GROUP)
cat("\n=== 2. OAXACA-BLINDER CSOPORTKÜLÖNBSÉG-FELBONTÁS ===\n")
cat(sprintf("%s átlag = %.2f | %s átlag = %.2f | Teljes rés = %.2f\n",
            REF_GROUP, oax$mean_ref, CMP_GROUP, oax$mean_cmp, oax$total_gap))
cat(sprintf("  - Adottság-különbség (Explained):      %.2f (%.1f%%)\n", oax$explained, oax$explained_pct))
cat(sprintf("  - Strukturális / hozam (Unexplained):  %.2f (%.1f%%)\n", oax$unexplained, oax$unexplained_pct))
cat("\nVáltozónkénti bontás:\n")
print(oax$detail %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 2))))

oax_plot_df <- oax$detail %>%
  dplyr::filter(komponens != "(Intercept)") %>%
  tidyr::pivot_longer(cols = c("adottsag", "strukturalis"), names_to = "tipus", values_to = "ertek") %>%
  dplyr::mutate(tipus = ifelse(tipus == "adottsag",
                               "Adotts\u00e1g-hat\u00e1s (Explained)",
                               "Struktur\u00e1lis / hozam-hat\u00e1s (Unexplained)"))

p_oax <- ggplot(oax_plot_df, aes(x = reorder(komponens, abs(ertek)), y = ertek, fill = tipus)) +
  geom_hline(yintercept = 0, color = SW_COLORS["ink"], linewidth = 0.5) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  coord_flip() +
  scale_fill_manual(
    values = c("Adotts\u00e1g-hat\u00e1s (Explained)" = unname(SW_COLORS["navy"]),
               "Struktur\u00e1lis / hozam-hat\u00e1s (Unexplained)" = unname(SW_COLORS["terracotta"])),
    name = "K\u00fcl\u00f6nbs\u00e9g forr\u00e1sa"
  ) +
  theme_statwars(base_size = 13) +
  labs(
    title = sprintf("Oaxaca-Blinder dekompoz\u00edci\u00f3: %s vs. %s k\u00fcl\u00f6nbs\u00e9g", REF_GROUP, CMP_GROUP),
    subtitle = sprintf("Teljes r\u00e9s: %.1f | Adotts\u00e1g: %.1f%% vs. Struktur\u00e1lis: %.1f%%",
                       oax$total_gap, oax$explained_pct, oax$unexplained_pct),
    x = NULL,
    y = paste("Hozz\u00e1j\u00e1rul\u00e1s a", Y_VAR, "k\u00fcl\u00f6nbs\u00e9g\u00e9hez")
  )
save_plot(p_oax, "oaxaca_blinder_felbontas.png", layout = "half", dir = SAVE_DIR)
