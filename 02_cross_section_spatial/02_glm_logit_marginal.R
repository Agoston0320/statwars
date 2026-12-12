# ==============================================================================
# 02_cross_section_spatial/02_glm_logit_marginal.R
# KSH STAT WARS UNI 2026 - Logit / Fractional Logit / Számlálási GLM + Marginális hatások
# ==============================================================================
# Mikor használd?
#   1) Bináris (0/1) célváltozónál: Logit + Average Marginal Effects (AME) + ROC/AUC
#   2) 0-1 vagy 0-100 közé korlátos mutatónál (arány, index): Fractional Logit
#   3) Darabszám célváltozónál (0, 1, 2...): Poisson + túlterjedés-teszt -> NegBin
# Mit ad ki? AME táblázat (százalékpontos hatás!), ROC/AUC + abrak/glm_ame_hatasok.png,
#   abrak/glm_prediktalt_gorbe.png
# Csomagigény: dplyr, ggplot2, marginaleffects, MASS
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "ggplot2", "marginaleffects", "MASS"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
MODEL_TYPE <- "logit"   # "logit" | "fractional" | "count"
Y_BIN      <- "sikeres_01"
Y_FRAC     <- "fejlettseg_01"   # 0 és 1 közötti arány!
Y_COUNT    <- "uj_ceg_db"
X_VARS     <- c("diploma_pct", "tamogatas_m", "bevasarlo_kozpont")
FOCUS_X    <- "diploma_pct"     # Ennek mentén rajzoljuk a valószínűségi görbét
SAVE_DIR   <- "abrak"
# ==============================================================================

# Saját függőségmentes AUC számító (Mann-Whitney U statisztika alapján)
calc_auc <- function(y_true, y_prob) {
  y_true <- as.numeric(y_true)
  pos <- y_prob[y_true == 1]
  neg <- y_prob[y_true == 0]
  if (length(pos) == 0 || length(neg) == 0) return(NA_real_)
  r <- rank(c(pos, neg))
  n1 <- length(pos)
  n0 <- length(neg)
  (sum(r[1:n1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  n <- 350
  df <- data.frame(
    diploma_pct       = runif(n, 10, 45),
    tamogatas_m       = rexp(n, rate = 0.08),
    bevasarlo_kozpont = rbinom(n, 1, 0.35)
  )
  lin_pred <- -3.2 + 0.11 * df$diploma_pct + 0.05 * df$tamogatas_m + 0.75 * df$bevasarlo_kozpont
  p_true <- stats::plogis(lin_pred)
  df$sikeres_01    <- stats::rbinom(n, 1, p_true)
  df$fejlettseg_01 <- pmin(0.99, pmax(0.01, stats::plogis(lin_pred * 0.6 + rnorm(n, 0, 0.35))))
  df$uj_ceg_db     <- stats::rnbinom(n, mu = exp(1.2 + 0.04 * df$diploma_pct + 0.3 * df$bevasarlo_kozpont), size = 3)
}

if (MODEL_TYPE == "logit") {
  cat("\n=== 1. BINÁRIS LOGIT + ÁTLAGOS MARGINÁLIS HATÁSOK (AME) ===\n")
  fmla <- stats::as.formula(paste(Y_BIN, "~", paste(X_VARS, collapse = " + ")))
  m_logit <- stats::glm(fmla, data = df, family = stats::binomial(link = "logit"))
  print(summary(m_logit))

  # Átlagos marginális hatások (százalékpontos változás a valószínűségben!)
  ame <- marginaleffects::avg_slopes(m_logit)
  ame_df <- as.data.frame(ame)
  cat("\n--- Average Marginal Effects (AME: +1 egység X -> dP valószínűség) ---\n")
  print(ame_df[, intersect(c("term", "contrast", "estimate", "std.error", "p.value", "conf.low", "conf.high"), names(ame_df))])

  # Predikciós pontosság: AUC és McFadden pszeudo-R2
  probs <- stats::predict(m_logit, type = "response")
  auc_val <- calc_auc(df[[Y_BIN]], probs)
  mcfadden_r2 <- 1 - (m_logit$deviance / m_logit$null.deviance)
  pred_cls <- ifelse(probs >= 0.5, 1, 0)
  acc_val <- mean(pred_cls == df[[Y_BIN]], na.rm = TRUE)
  cat(sprintf("\nMcFadden R2 = %.3f | ROC AUC = %.3f | Pontosság (0.5 küszöb) = %s\n",
              mcfadden_r2, auc_val, fmt_pct(acc_val, 1)))

  # Ábra 1: AME Forest Plot (százalékpontban!)
  p_ame <- ggplot(ame_df, aes(x = estimate * 100, y = reorder(term, estimate))) +
    geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"], linewidth = 0.8) +
    geom_errorbar(aes(xmin = conf.low * 100, xmax = conf.high * 100),
                  orientation = "y", width = 0.2, color = SW_COLORS["navy"], linewidth = 1.1) +
    geom_point(size = 3.5, color = SW_COLORS["terracotta"]) +
    geom_text(aes(label = sprintf("%+.2f pp", estimate * 100)),
              vjust = -1.1, fontface = "bold", size = 3.8, color = SW_COLORS["ink"]) +
    theme_statwars(base_size = 13) +
    labs(
      title = "\u00c1tlagos margin\u00e1lis hat\u00e1sok (AME - Logit modell)",
      subtitle = sprintf("1 egys\u00e9gnyi v\u00e1ltoz\u00e1s hat\u00e1sa a siker val\u00f3sz\u00edn\u0171s\u00e9g\u00e9re (sz\u00e1zal\u00e9kpont) | AUC = %.3f", auc_val),
      x = "Val\u00f3sz\u00edn\u0171s\u00e9g-v\u00e1ltoz\u00e1s (sz\u00e1zal\u00e9kpont, 95% CI)",
      y = NULL
    )
  save_plot(p_ame, "glm_ame_hatasok.png", layout = "half", dir = SAVE_DIR)

  # Ábra 2: Prediktált valószínűségi görbe egy kulcsváltozó mentén
  grid_vals <- seq(min(df[[FOCUS_X]], na.rm = TRUE), max(df[[FOCUS_X]], na.rm = TRUE), length.out = 80)
  med_row <- df[1, X_VARS, drop = FALSE]
  for (v in X_VARS) {
    med_row[[v]] <- if (is.numeric(df[[v]])) stats::median(df[[v]], na.rm = TRUE) else names(sort(table(df[[v]]), decreasing = TRUE))[1]
  }
  pred_grid <- med_row[rep(1, length(grid_vals)), , drop = FALSE]
  pred_grid[[FOCUS_X]] <- grid_vals
  pr <- stats::predict(m_logit, newdata = pred_grid, type = "link", se.fit = TRUE)
  pred_grid$prob <- stats::plogis(pr$fit)
  pred_grid$low  <- stats::plogis(pr$fit - 1.96 * pr$se.fit)
  pred_grid$high <- stats::plogis(pr$fit + 1.96 * pr$se.fit)

  p_curve <- ggplot(pred_grid, aes(x = .data[[FOCUS_X]], y = prob * 100)) +
    geom_ribbon(aes(ymin = low * 100, ymax = high * 100), fill = SW_COLORS["navy"], alpha = 0.18) +
    geom_line(color = SW_COLORS["navy"], linewidth = 1.4) +
    theme_statwars(base_size = 13) +
    labs(
      title = paste("Predikt\u00e1lt val\u00f3sz\u00edn\u0171s\u00e9g alakul\u00e1sa:", FOCUS_X),
      subtitle = "T\u00f6bbi magyar\u00e1z\u00f3 v\u00e1ltoz\u00f3 a medi\u00e1n \u00e9rt\u00e9ken r\u00f6gz\u00edtve (95% CI)",
      x = FOCUS_X, y = "Becs\u00fclt val\u00f3sz\u00edn\u0171s\u00e9g (%)"
    )
  save_plot(p_curve, "glm_prediktalt_gorbe.png", layout = "half", dir = SAVE_DIR)

} else if (MODEL_TYPE == "fractional") {
  cat("\n=== 2. FRACTIONAL LOGIT (0-1 KORLÁTOS ARÁNY / INDEX ROBUSZTUSSÁG) ===\n")
  fmla <- stats::as.formula(paste(Y_FRAC, "~", paste(X_VARS, collapse = " + ")))
  m_frac <- stats::glm(fmla, data = df, family = stats::quasibinomial(link = "logit"))
  m_ols  <- stats::lm(fmla, data = df)
  cat("Fractional Logit AME:\n")
  print(marginaleffects::avg_slopes(m_frac))
  cat(sprintf("Fractional Logit vs OLS becsült értékek korrelációja: r = %.4f\n",
              stats::cor(stats::fitted(m_frac), stats::fitted(m_ols))))

} else if (MODEL_TYPE == "count") {
  cat("\n=== 3. SZÁMLÁLÁSI MODELLEK: POISSON vs. NEGATÍV BINOMIÁLIS ===\n")
  fmla <- stats::as.formula(paste(Y_COUNT, "~", paste(X_VARS, collapse = " + ")))
  m_pois <- stats::glm(fmla, data = df, family = stats::poisson())
  disp_ratio <- sum(stats::residuals(m_pois, type = "pearson")^2) / m_pois$df.residual
  cat(sprintf("Poisson túlterjedési (dispersion) arány = %.2f (ha > 1.5, NegBin kell!)\n", disp_ratio))
  m_nb <- MASS::glm.nb(fmla, data = df)
  print(summary(m_nb))
  cat("IRR (Incidence Rate Ratios, exp(beta)):\n")
  print(round(exp(stats::coef(m_nb)), 3))
}
