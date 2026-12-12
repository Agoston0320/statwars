# ==============================================================================
# 02_cross_section_spatial/03_quantile_gam_nonlinear.R
# KSH STAT WARS UNI 2026 - Kvantilis regresszió & GAM (Nemlinearitás / Küszöbértékek)
# ==============================================================================
# Mikor használd?
#   1) Ha az átlag (OLS) elfedi, hogy a szegény/lemaradó és a fejlett régiókban
#      eltérőek a hatások -> Kvantilis regresszió (tau = 0.10..0.90)
#   2) Ha csökkenő hozadékra, U-alakra vagy küszöbértékre gyanakszol ->
#      GAM (Generalized Additive Model, mgcv) + lineáris OLS elleni F-teszt!
# Mit ad ki? abrak/kvantilis_palya.png, abrak/gam_nemlinearis_hatas.png
# Csomagigény: dplyr, tidyr, ggplot2, quantreg, mgcv
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "tidyr", "ggplot2", "quantreg", "mgcv"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
Y_VAR      <- "fejlettseg"
X_VARS     <- c("diploma_pct", "auto_per_1000", "atlag_meret")
GAM_SMOOTH <- "diploma_pct"   # Melyik változó nemlinearitását vizsgáljuk spline-nal?
TAUS       <- c(0.10, 0.25, 0.50, 0.75, 0.90)
SAVE_DIR   <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  n <- 180
  df <- data.frame(
    diploma_pct   = runif(n, 8, 45),
    auto_per_1000 = runif(n, 220, 520),
    atlag_meret   = runif(n, 0.5, 18)
  )
  # Nemlineáris (konkáv/küszöbös) diplomás hatás + heteroszkedasztikus eltérés kvantiliseknél
  noise <- rnorm(n, 0, 4) * (1 + 0.03 * df$diploma_pct)
  df$fejlettseg <- 18 + 26 * log(df$diploma_pct / 8) + 0.06 * df$auto_per_1000 +
    0.25 * df$atlag_meret + noise
}

# === 1. KVANTILIS REGRESSZIÓ (CUSTOM GGPLOT2) =================================
fmla <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + ")))
m_ols <- stats::lm(fmla, data = df)
ols_ci <- as.data.frame(stats::confint(m_ols))
ols_df <- data.frame(
  term = rownames(ols_ci),
  ols_est = stats::coef(m_ols),
  ols_low = ols_ci[, 1],
  ols_high = ols_ci[, 2],
  stringsAsFactors = FALSE
) %>% dplyr::filter(term != "(Intercept)")

rq_rows <- list()
for (tau_val in TAUS) {
  m_rq <- quantreg::rq(fmla, tau = tau_val, data = df)
  s_rq <- summary(m_rq, se = "nid")
  cf <- s_rq$coefficients
  rq_rows[[as.character(tau_val)]] <- data.frame(
    tau      = tau_val,
    term     = rownames(cf),
    estimate = cf[, 1],
    se       = cf[, 2],
    p_value  = cf[, 4],
    conf_low = cf[, 1] - 1.96 * cf[, 2],
    conf_high = cf[, 1] + 1.96 * cf[, 2],
    stringsAsFactors = FALSE
  )
}
rq_df <- dplyr::bind_rows(rq_rows) %>%
  dplyr::filter(term != "(Intercept)") %>%
  dplyr::left_join(ols_df, by = "term")

cat("\n=== 1. KVANTILIS REGRESSZIÓS EGYÜTTHATÓK (TAU = 0.10 .. 0.90) ===\n")
print(rq_df %>% dplyr::select(term, tau, estimate, se, p_value) %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 4))))

p_qr <- ggplot(rq_df, aes(x = tau, y = estimate)) +
  geom_hline(aes(yintercept = ols_est), linetype = "dashed", color = SW_COLORS["terracotta"], linewidth = 0.9) +
  geom_ribbon(aes(ymin = conf_low, ymax = conf_high), fill = SW_COLORS["navy"], alpha = 0.18) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.2) +
  geom_point(color = SW_COLORS["navy"], size = 2.6) +
  facet_wrap(~term, scales = "free_y") +
  scale_x_continuous(breaks = TAUS, labels = paste0(TAUS * 100, "%")) +
  theme_statwars(base_size = 12) +
  labs(
    title = "Kvantilis regresszi\u00f3: Elt\u00e9r\u0151 hat\u00e1sok az eloszl\u00e1s alj\u00e1n \u00e9s tetej\u00e9n",
    subtitle = "K\u00e9k s\u00e1v = kvantilis hat\u00e1s (95% CI) | Terrakotta szaggatott = OLS \u00e1tlagos hat\u00e1s",
    x = "C\u00e9lv\u00e1ltoz\u00f3 kvantilise (percentilis)",
    y = "Becs\u00fclt parci\u00e1lis hat\u00e1s"
  )
save_plot(p_qr, "kvantilis_palya.png", layout = "full", dir = SAVE_DIR)

# === 2. GAM (GENERALIZED ADDITIVE MODEL) - NEMLINEARITÁS TESZT ================
other_x <- setdiff(X_VARS, GAM_SMOOTH)
gam_rhs <- paste(c(sprintf("s(%s, k = 5)", GAM_SMOOTH), other_x), collapse = " + ")
gam_fmla <- stats::as.formula(paste(Y_VAR, "~", gam_rhs))

m_gam <- mgcv::gam(gam_fmla, data = df, method = "REML")
cat("\n=== 2. GAM ÖSSZEFOGLALÓ & LINEÁRIS OLS ELLENI F-TESZT ===\n")
print(summary(m_gam))

# Statisztikai bizonyíték arra, hogy jobb-e a nemlineáris görbe a sima egyenesnél
cmp_anova <- stats::anova(m_ols, m_gam, test = "F")
print(cmp_anova)
gam_p <- cmp_anova$`Pr(>F)`[2]
cat(sprintf("\nGAM vs. Lineáris OLS F-teszt p = %.4g %s\n",
            gam_p, ifelse(!is.na(gam_p) && gam_p < 0.05,
                          "(-> SZIGNIFIKÁNS NEMLINEARITÁS!)", "(-> Lineáris közelítés elég)")))

# Parciális hatásgörbe kinyerése ggplot2-hez
grid_x <- seq(min(df[[GAM_SMOOTH]], na.rm = TRUE), max(df[[GAM_SMOOTH]], na.rm = TRUE), length.out = 100)
newd <- df[rep(1, length(grid_x)), X_VARS, drop = FALSE]
for (v in other_x) {
  newd[[v]] <- stats::median(df[[v]], na.rm = TRUE)
}
newd[[GAM_SMOOTH]] <- grid_x
pr_gam <- stats::predict(m_gam, newdata = newd, se.fit = TRUE)
pr_lin <- stats::predict(m_ols, newdata = newd)

gam_plot_df <- data.frame(
  x        = grid_x,
  gam_fit  = pr_gam$fit,
  gam_low  = pr_gam$fit - 1.96 * pr_gam$se.fit,
  gam_high = pr_gam$fit + 1.96 * pr_gam$se.fit,
  ols_fit  = pr_lin
)

p_gam <- ggplot(gam_plot_df, aes(x = x)) +
  geom_ribbon(aes(ymin = gam_low, ymax = gam_high), fill = SW_COLORS["teal"], alpha = 0.2) +
  geom_line(aes(y = ols_fit, color = "Line\u00e1ris OLS"), linetype = "dashed", linewidth = 1.0) +
  geom_line(aes(y = gam_fit, color = "GAM spline (REML)"), linewidth = 1.4) +
  geom_rug(data = df, aes(x = .data[[GAM_SMOOTH]]), sides = "b", alpha = 0.35, color = SW_COLORS["ink"]) +
  scale_color_manual(
    values = c("GAM spline (REML)" = unname(SW_COLORS["teal"]), "Line\u00e1ris OLS" = unname(SW_COLORS["terracotta"])),
    name = "Modell"
  ) +
  theme_statwars(base_size = 13) +
  labs(
    title = paste("Nemline\u00e1ris \u00f6sszef\u00fcgg\u00e9s \u00e9s k\u00fcsz\u00f6b\u00e9rt\u00e9k (GAM):", GAM_SMOOTH),
    subtitle = sprintf("Adj. R\u00b2: OLS = %.3f vs. GAM = %.3f | Nemlinearit\u00e1s F-teszt p = %.4g",
                       summary(m_ols)$adj.r.squared, summary(m_gam)$r.sq, gam_p),
    x = GAM_SMOOTH,
    y = paste("Becs\u00fclt", Y_VAR, "(95% CI)")
  )
save_plot(p_gam, "gam_nemlinearis_hatas.png", layout = "half", dir = SAVE_DIR)
