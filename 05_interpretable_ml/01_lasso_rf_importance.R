# ==============================================================================
# 05_interpretable_ml/01_lasso_rf_importance.R
# KSH STAT WARS UNI 2026 - Értelmezhető ML (LASSO/Elastic Net + Random Forest PDP)
# ==============================================================================
# Mikor használd?
#   1) Ha sok (>10) erősen korrelált magyarázó változó van és kis a elemszám
#      (pl. 19 megye, 27 EU tagállam) -> LASSO / Elastic Net (glmnet) változószelekció!
#   2) Ha nemlineáris interakciókat keresel, de a zsűrinek is érthetőnek kell
#      maradnia -> Random Forest (ranger) permutációs fontosság + PDP görbe!
# Mit ad ki? abrak/ml_lasso_szelekcio.png, abrak/ml_rf_fontossag.png,
#   abrak/ml_rf_pdp.png
# Csomagigény: glmnet, ranger, dplyr, ggplot2
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("glmnet", "ranger", "dplyr", "ggplot2"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
Y_VAR      <- "celvaltozo"
X_VARS     <- NULL      # NULL = automatikusan minden numerikus oszlop Y_VAR kivételével
ALPHA_NET  <- 1         # 1 = LASSO (ritka szelekció), 0.5 = Elastic Net
FOCUS_PDP  <- "x1_diploma" # Melyik változóhoz rajzoljunk Partial Dependence görbét?
SAVE_DIR   <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  n <- 160
  df <- data.frame(
    x1_diploma      = runif(n, 10, 45),
    x2_vallalkozas  = rnorm(n, 60, 15),
    x3_beruhazas    = rnorm(n, 300, 80),
    x4_korrelalt    = NA_real_, # x1-gyel erősen korreláló zajváltozó
    x5_zaj1         = rnorm(n, 0, 1),
    x6_zaj2         = rnorm(n, 0, 1),
    x7_zaj3         = rnorm(n, 0, 1),
    x8_mobil_net    = runif(n, 50, 98)
  )
  df$x4_korrelalt <- 0.9 * df$x1_diploma + rnorm(n, 0, 2.5)
  # Nemlineáris + küszöbös adatgeneráló folyamat
  df$celvaltozo <- 20 + 18 * log(df$x1_diploma / 10) + 0.25 * df$x2_vallalkozas +
    ifelse(df$x8_mobil_net > 75, 8, 0) + rnorm(n, 0, 4.5)
}

if (is.null(X_VARS)) {
  X_VARS <- setdiff(names(df)[sapply(df, is.numeric)], Y_VAR)
}

df_cc <- df[stats::complete.cases(df[, c(Y_VAR, X_VARS)]), ]
X_mat <- as.matrix(scale(df_cc[, X_VARS])) # Standardizált X, így a LASSO béták összehasonlíthatók!
y_vec <- df_cc[[Y_VAR]]

# === 1. LASSO / ELASTIC NET KERESZTVALIDÁCIÓVAL ===============================
set.seed(2026)
cv_fit <- glmnet::cv.glmnet(X_mat, y_vec, alpha = ALPHA_NET, nfolds = min(10L, nrow(df_cc)))
coef_min <- as.matrix(stats::coef(cv_fit, s = "lambda.min"))
coef_1se <- as.matrix(stats::coef(cv_fit, s = "lambda.1se"))

lasso_df <- data.frame(
  valtozo  = rownames(coef_min)[-1],
  beta_min = as.numeric(coef_min[-1, 1]),
  beta_1se = as.numeric(coef_1se[-1, 1]),
  stringsAsFactors = FALSE
) %>% dplyr::arrange(dplyr::desc(abs(beta_min)))

cat("\n=== 1. LASSO / ELASTIC NET VÁLTOZÓSZELEKCIÓ (STANDARDIZÁLT BÉTÁK) ===\n")
cat(sprintf("lambda.min = %.4f | lambda.1se = %.4f\n", cv_fit$lambda.min, cv_fit$lambda.1se))
print(lasso_df %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)

lasso_nz <- lasso_df %>% dplyr::filter(abs(beta_min) > 1e-6)
if (nrow(lasso_nz) > 0) {
  p_lasso <- ggplot(lasso_nz, aes(x = reorder(valtozo, abs(beta_min)), y = beta_min, fill = beta_min > 0)) +
    geom_col(width = 0.62, show.legend = FALSE) +
    geom_hline(yintercept = 0, color = SW_COLORS["ink"], linewidth = 0.5) +
    coord_flip() +
    scale_fill_manual(values = c("TRUE" = unname(SW_COLORS["navy"]), "FALSE" = unname(SW_COLORS["terracotta"]))) +
    theme_statwars(base_size = 13) +
    labs(
      title = sprintf("LASSO v\u00e1ltoz\u00f3szelekci\u00f3 (CV lambda.min, alpha = %.1f)", ALPHA_NET),
      subtitle = sprintf("%d/%d magyar\u00e1z\u00f3 v\u00e1ltoz\u00f3 maradt nem-nulla | Standardiz\u00e1lt hat\u00e1sok",
                         nrow(lasso_nz), nrow(lasso_df)),
      x = NULL, y = "Standardiz\u00e1lt LASSO egy\u00fctthat\u00f3 (+1 SD hat\u00e1sa)"
    )
  save_plot(p_lasso, "ml_lasso_szelekcio.png", layout = "half", dir = SAVE_DIR)
}

# === 2. RANDOM FOREST + PERMUTÁCIÓS FONTOSSÁG + PDP ===========================
rf_fmla <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + ")))
rf_fit <- ranger::ranger(
  formula = rf_fmla,
  data = df_cc,
  num.trees = 500,
  importance = "permutation",
  seed = 2026
)

oob_rmse <- sqrt(rf_fit$prediction.error)
cat("\n=== 2. RANDOM FOREST (OOB VALIDÁCIÓ) ===\n")
cat(sprintf("OOB R2 = %.3f | OOB RMSE = %.3f\n", rf_fit$r.squared, oob_rmse))

imp_df <- data.frame(
  valtozo   = names(rf_fit$variable.importance),
  fontossag = as.numeric(rf_fit$variable.importance),
  stringsAsFactors = FALSE
) %>% dplyr::arrange(dplyr::desc(fontossag))
print(imp_df %>% dplyr::mutate(fontossag = round(fontossag, 3)), row.names = FALSE)

p_rf <- ggplot(imp_df, aes(x = reorder(valtozo, fontossag), y = fontossag)) +
  geom_col(fill = SW_COLORS["teal"], width = 0.62) +
  coord_flip() +
  theme_statwars(base_size = 13) +
  labs(
    title = "Random Forest permut\u00e1ci\u00f3s v\u00e1ltoz\u00f3fontoss\u00e1g",
    subtitle = sprintf("OOB R\u00b2 = %.3f | OOB RMSE = %.2f | Mekkora pontoss\u00e1gveszt\u00e9st okoz a v\u00e1ltoz\u00f3 összekever\u00e9se?",
                       rf_fit$r.squared, oob_rmse),
    x = NULL, y = "Permut\u00e1ci\u00f3s fontoss\u00e1g (MSE n\u00f6veked\u00e9s)"
  )
save_plot(p_rf, "ml_rf_fontossag.png", layout = "half", dir = SAVE_DIR)

# Függőségmentes Partial Dependence Plot (PDP)
if (FOCUS_PDP %in% X_VARS) {
  grid_vals <- seq(min(df_cc[[FOCUS_PDP]]), max(df_cc[[FOCUS_PDP]]), length.out = 40)
  pdp_vals <- sapply(grid_vals, function(gv) {
    tmp <- df_cc
    tmp[[FOCUS_PDP]] <- gv
    mean(stats::predict(rf_fit, data = tmp)$predictions)
  })
  pdp_df <- data.frame(x = grid_vals, yhat = pdp_vals)

  p_pdp <- ggplot(pdp_df, aes(x = x, y = yhat)) +
    geom_line(color = SW_COLORS["navy"], linewidth = 1.4) +
    geom_rug(data = df_cc, aes(x = .data[[FOCUS_PDP]], y = NULL), sides = "b", alpha = 0.35, color = SW_COLORS["ink"]) +
    theme_statwars(base_size = 13) +
    labs(
      title = sprintf("Partial Dependence Plot (PDP): %s \u00e1tlagos hat\u00e1sa", FOCUS_PDP),
      subtitle = "Random Forest nemline\u00e1ris v\u00e1laszg\u00f6rb\u00e9je a t\u00f6bbi t\u00e9nyez\u0151n \u00e1tlagolva",
      x = FOCUS_PDP, y = paste("V\u00e1rhat\u00f3", Y_VAR)
    )
  save_plot(p_pdp, "ml_rf_pdp.png", layout = "half", dir = SAVE_DIR)
}
