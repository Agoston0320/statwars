# ==============================================================================
# 02_cross_section_spatial/01_ols_diagnostics_robust.R
# KSH STAT WARS UNI 2026 - OLS regresszió, teljes diagnosztika & 3-modell robusztusság
# ==============================================================================
# Mikor használd? Folytonos célváltozó magyarázatára keresztmetszeti adatokon.
#   Ez a "Q&A pajzs": lefuttatja a klasszikus diagnosztikákat (HC3 robusztus SE,
#   VIF, Breusch-Pagan, Ramsey RESET, Shapiro-Wilk, Cook's D) és egy Forest
#   Ploton összehasonlítja a teljes mintát az outlier/Budapest nélküli és a
#   robusztus (MASS::rlm) becsléssel!
# Mit ad ki? Konzolos diagnosztika + abrak/ols_forest_robusztus.png,
#   abrak/ols_reziduum_tulteljesitok.png
# Csomagigény: dplyr, ggplot2, ggrepel, car, lmtest, sandwich, MASS, broom
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "ggplot2", "ggrepel", "car", "lmtest", "sandwich", "broom", "MASS"),
                install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO <- TRUE
ID_COL   <- "jaras"
Y_VAR    <- "fejlettseg"
X_VARS   <- c("diploma_pct", "vallalkozas_1000", "tavolsag_bp_km")
SAVE_DIR <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  n <- 120
  df <- data.frame(
    jaras = c("Budapest_aggl", paste0("Jaras_", 2:n)),
    diploma_pct = rnorm(n, 20, 6),
    vallalkozas_1000 = rnorm(n, 65, 18),
    tavolsag_bp_km = runif(n, 15, 260)
  )
  df$diploma_pct[1] <- 48
  df$fejlettseg <- 25 + 1.15 * df$diploma_pct + 0.22 * df$vallalkozas_1000 -
    0.045 * df$tavolsag_bp_km + rnorm(n, 0, 5.5)
  df$fejlettseg[1] <- df$fejlettseg[1] + 18 # Szándékos fővárosi/aggl. kiugró
}

fmla <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + ")))
m_ols <- stats::lm(fmla, data = df)

cat("\n=== 1. ALAP OLS ÉS HC3 ROBUSZTUS STANDARD HIBÁK ===\n")
cat(sprintf("N = %d | R2 = %.4f | Korrigált R2 = %.4f\n",
            stats::nobs(m_ols), summary(m_ols)$r.squared, summary(m_ols)$adj.r.squared))

hc3_res <- lmtest::coeftest(m_ols, vcov. = sandwich::vcovHC(m_ols, type = "HC3"))
print(hc3_res)

# Standardizált béták
df_std <- df %>%
  dplyr::select(dplyr::all_of(c(Y_VAR, X_VARS))) %>%
  dplyr::mutate(dplyr::across(dplyr::everything(), ~ as.numeric(scale(.x))))
m_std <- stats::lm(stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + "), "- 1")), data = df_std)
cat("\n--- Standardizált béta együtthatók (összehasonlítható hatásnagyság) ---\n")
print(round(stats::coef(m_std), 3))

cat("\n=== 2. DIAGNOSZTIKAI TESZTEK ===\n")
if (length(X_VARS) >= 2) {
  cat("VIF (multikollinearitás, jó ha < 5):\n")
  print(round(car::vif(m_ols), 2))
}
bp <- lmtest::bptest(m_ols)
reset <- lmtest::resettest(m_ols, power = 2:3, type = "fitted")
shap <- stats::shapiro.test(stats::residuals(m_ols))
cat(sprintf("Breusch-Pagan (homoszkedaszticitás): p = %.4f %s\n",
            bp$p.value, ifelse(bp$p.value < 0.05, "(-> HC3 javasolt!)", "(OK)")))
cat(sprintf("Ramsey RESET (specifikáció / nemlinearitás): p = %.4f %s\n",
            reset$p.value, ifelse(reset$p.value < 0.05, "(-> Nézz GAM-ot / logot!)", "(OK)")))
cat(sprintf("Shapiro-Wilk (reziduum normalitás): p = %.4f\n", shap$p.value))

# Cook-távolság és outlierek
df_diag <- df %>%
  dplyr::mutate(
    fitted_val = stats::fitted(m_ols),
    resid_val  = stats::residuals(m_ols),
    cooks_d    = stats::cooks.distance(m_ols)
  )
cook_thr <- 4 / nrow(df_diag)
df_no_out <- df_diag %>% dplyr::filter(cooks_d <= cook_thr)
cat(sprintf("Cook's D küszöb (4/n = %.4f) feletti megfigyelések: %d db\n",
            cook_thr, sum(df_diag$cooks_d > cook_thr)))

# === 3. ROBUSZTUSSÁG ÖSSZEHASONLÍTÁS (3 MODELL EGY FOREST PLOTON) ================
m_no_out <- stats::lm(fmla, data = df_no_out)
m_rlm    <- MASS::rlm(fmla, data = df)

extract_ci <- function(mod, label, use_hc3 = TRUE) {
  if (use_hc3) {
    vc <- sandwich::vcovHC(mod, type = "HC3")
    ct <- lmtest::coeftest(mod, vcov. = vc)
    est <- ct[, 1]
    se  <- ct[, 2]
  } else {
    s <- summary(mod)$coefficients
    est <- s[, 1]
    se  <- s[, 2]
  }
  data.frame(
    term      = names(est),
    estimate  = as.numeric(est),
    conf_low  = as.numeric(est - 1.96 * se),
    conf_high = as.numeric(est + 1.96 * se),
    modell    = label,
    stringsAsFactors = FALSE
  ) %>% dplyr::filter(term != "(Intercept)")
}

# Összehasonlítható skála érdekében standardizált változókkal is vagy nyers együtthatókkal
forest_df <- dplyr::bind_rows(
  extract_ci(m_ols,    "1. Teljes minta (OLS, HC3)", use_hc3 = TRUE),
  extract_ci(m_no_out, "2. Cook-outlierek n\u00e9lk\u00fcl (HC3)", use_hc3 = TRUE),
  extract_ci(m_rlm,    "3. Robusztus M-becsl\u00e9s (RLM)", use_hc3 = FALSE)
)

p_forest <- ggplot(forest_df, aes(x = estimate, y = term, color = modell)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"], linewidth = 0.8) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high),
                orientation = "y", width = 0.22, position = position_dodge(width = 0.55), linewidth = 0.9) +
  geom_point(position = position_dodge(width = 0.55), size = 3.2) +
  scale_color_sw(name = "Modell specifik\u00e1ci\u00f3") +
  theme_statwars(base_size = 13) +
  labs(
    title = "Robusztuss\u00e1gi teszt: Egy\u00fctthat\u00f3k stabilit\u00e1sa (95% CI)",
    subtitle = "Teljes minta vs. kiugr\u00f3 \u00e9rt\u00e9kek n\u00e9lk\u00fcl vs. robusztus M-becsl\u00e9s",
    x = "Becs\u00fclt hat\u00e1s (95%-os konfidencia-intervallum)",
    y = NULL,
    caption = sprintf("Teljes minta N=%d | Outlier-sz\u0171rt N=%d | HC3 robusztus standard hib\u00e1k",
                      nrow(df_diag), nrow(df_no_out))
  )
save_plot(p_forest, "ols_forest_robusztus.png", layout = "wide", dir = SAVE_DIR)

# === 4. TÚL- ÉS ALULTELJESÍTŐK (TÉNYLEGES VS BECSÜLT) =========================
top_pos <- df_diag %>% dplyr::arrange(dplyr::desc(resid_val)) %>% head(5)
top_neg <- df_diag %>% dplyr::arrange(resid_val) %>% head(5)
lbl_df  <- dplyr::bind_rows(head(top_pos, 4), head(top_neg, 4))

cat("\n--- TOP 5 Túlteljesítő (pozitív reziduum) ---\n")
print(top_pos %>% dplyr::select(dplyr::all_of(c(ID_COL, Y_VAR, "fitted_val", "resid_val"))))
cat("\n--- TOP 5 Alulteljesítő (negatív reziduum) ---\n")
print(top_neg %>% dplyr::select(dplyr::all_of(c(ID_COL, Y_VAR, "fitted_val", "resid_val"))))

p_resid <- ggplot(df_diag, aes(x = fitted_val, y = .data[[Y_VAR]])) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = SW_COLORS["taupe"], linewidth = 0.9) +
  geom_point(aes(color = resid_val), size = 3, alpha = 0.88) +
  scale_color_gradient2(low = SW_COLORS["terracotta"], mid = "#D9D0C3", high = SW_COLORS["navy"],
                        midpoint = 0, name = "Reziduum") +
  ggrepel::geom_text_repel(
    data = lbl_df,
    aes(label = .data[[ID_COL]]),
    size = 3.5, fontface = "bold", color = SW_COLORS["ink"], max.overlaps = 15
  ) +
  theme_statwars(base_size = 13) +
  labs(
    title = "T\u00e9nyleges vs. modell \u00e1ltal becs\u00fclt \u00e9rt\u00e9k (T\u00fal- \u00e9s alulteljes\u00edt\u0151k)",
    subtitle = sprintf("R\u00b2 = %s | K\u00e9k = adotts\u00e1gain\u00e1l jobban teljes\u00edt\u0151, Terrakotta = elmarad\u00f3 egys\u00e9gek",
                       fmt_pct(summary(m_ols)$r.squared, 1)),
    x = paste("Becs\u00fclt", Y_VAR),
    y = paste("T\u00e9nyleges", Y_VAR)
  )
save_plot(p_resid, "ols_reziduum_tulteljesitok.png", layout = "half", dir = SAVE_DIR)
