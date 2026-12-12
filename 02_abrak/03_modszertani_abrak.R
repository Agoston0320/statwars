# ==============================================================================
# 02_abrak/03_modszertani_abrak.R - Minden módszertan Canva-kész ggplot2 ábrája
# ==============================================================================
library(tidyverse); library(broom)
source("00_setup/00_theme_helpers.R")

# --- 1. Koncentráció: Lorenz-görbe (ineq::Lc után) ---
lc <- ineq::Lc(y_ok)
tibble(p = lc$p, L = lc$L) |> ggplot(aes(p, L)) +
  geom_abline(linetype = "dashed", color = SW_COLORS[["taupe"]]) +
  geom_line(color = SW_COLORS[["navy"]], linewidth = 1.2) +
  labs(title = "Lorenz-görbe", x = "Egységek kumulált aránya", y = "Érték kumulált aránya") + theme_statwars()

# --- 2. Korrelációs mátrix hőtérkép ---
df |> select(y, x1, x2, x3) |> cor(use = "pairwise.complete.obs") |>
  as_tibble(rownames = "v1") |> pivot_longer(-v1, names_to = "v2", values_to = "r") |>
  ggplot(aes(v1, v2, fill = r)) + geom_tile(color = "white") + geom_text(aes(label = round(r, 2)), size = 3.5) +
  scale_fill_gradient2(low = SW_COLORS[["terracotta"]], mid = SW_COLORS[["bg"]], high = SW_COLORS[["navy"]], limits = c(-1, 1)) +
  labs(x = NULL, y = NULL) + theme_statwars()

# --- 3. Regresszió (OLS): egyenes + diagnosztika + HC3 Forest plot ---
ggplot(df, aes(x1, y)) + geom_point(alpha = 0.7, color = SW_COLORS[["navy"]]) +
  geom_smooth(method = "lm", se = TRUE, color = SW_COLORS[["terracotta"]]) + theme_statwars()

aug <- broom::augment(m)
ggplot(aug, aes(.fitted, y)) + geom_point(alpha = 0.7) + geom_abline(linetype = "dashed", color = SW_COLORS[["terracotta"]]) + theme_statwars()
ggplot(aug, aes(.fitted, .resid)) + geom_point(alpha = 0.7) + geom_hline(yintercept = 0, linetype = "dashed") + geom_smooth(se = FALSE) + theme_statwars()
ggplot(aug, aes(sample = .std.resid)) + stat_qq() + stat_qq_line(color = SW_COLORS[["terracotta"]]) + theme_statwars()

lmtest::coeftest(m, vcov. = sandwich::vcovHC(m, type = "HC3")) |>
  broom::tidy(conf.int = TRUE) |> filter(term != "(Intercept)") |>
  ggplot(aes(estimate, fct_reorder(term, estimate))) + geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), orientation = "y", width = 0.2) +
  geom_point(size = 3, color = SW_COLORS[["navy"]]) + theme_statwars()

# --- 4. Szplájn / LOWESS & PCA Scree plot ---
ggplot(df, aes(x1, y)) + geom_point(alpha = 0.6) + geom_smooth(method = "loess", color = SW_COLORS[["navy"]]) +
  geom_vline(xintercept = kuszob, linetype = "dashed", color = SW_COLORS[["terracotta"]]) + theme_statwars()
tibble(pc = paste0("PC", seq_along(pca$sdev)), var_pct = (pca$sdev^2 / sum(pca$sdev^2)) * 100) |>
  ggplot(aes(fct_inorder(pc), var_pct)) + geom_col(fill = SW_COLORS[["navy"]]) + theme_statwars()

# --- 5. Logit S-görbe, Kalibrációs görbe, ROC-görbe & Konfúziós mátrix ---
ggplot(df, aes(x1, y_01)) + geom_jitter(height = 0.04, alpha = 0.4) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), color = SW_COLORS[["navy"]]) + theme_statwars()
tibble(y = y, p = p, bin = ntile(p, 10)) |> summarise(pred = mean(p), teny = mean(y), .by = bin) |>
  ggplot(aes(pred, teny)) + geom_abline(linetype = "dashed") + geom_line(color = SW_COLORS[["navy"]]) + geom_point(size = 2.5) + theme_statwars()
tibble(fpr = 1 - r$specificities, tpr = r$sensitivities) |> arrange(fpr, tpr) |>
  ggplot(aes(fpr, tpr)) + geom_abline(linetype = "dashed", color = SW_COLORS[["taupe"]]) +
  geom_line(color = SW_COLORS[["navy"]], linewidth = 1.2) + labs(subtitle = paste("AUC =", round(pROC::auc(r), 3))) + theme_statwars()
tibble(Teny = factor(y), Pred = factor(pred)) |> count(Teny, Pred) |>
  ggplot(aes(Pred, Teny, fill = n)) + geom_tile(color = "white") + geom_text(aes(label = n), size = 5, fontface = "bold", color = SW_COLORS[["ink"]]) +
  scale_fill_gradient(low = "#EFE9DE", high = "#6A94B8") + theme_statwars()

# --- 6. Oksági & Panel: DiD trendek, Event Study, RDD töréspont ---
df |> summarise(atlag = mean(y, na.rm = TRUE), .by = c(ev, kezelt)) |>
  ggplot(aes(ev, atlag, color = factor(kezelt))) + geom_line(linewidth = 1.2) + geom_point() +
  geom_vline(xintercept = beav_ev - 0.5, linetype = "dashed") + theme_statwars()
broom::tidy(m_es, conf.int = TRUE) |> filter(str_starts(term, "rel_ev::")) |> mutate(t = parse_number(term)) |>
  bind_rows(tibble(t = -1, estimate = 0, conf.low = 0, conf.high = 0)) |>
  ggplot(aes(t, estimate)) + geom_hline(yintercept = 0, linetype = "dashed") + geom_vline(xintercept = -0.5, linetype = "dotted") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) + geom_point(size = 3, color = SW_COLORS[["navy"]]) + theme_statwars()
ggplot(df, aes(futovalt, y, color = futovalt >= kuszob)) + geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) + geom_vline(xintercept = kuszob, linetype = "dashed") + theme_statwars()

# --- 7. LASSO nem-nulla együtthatók ---
coef(m_lasso, s = "lambda.1se") |> as.matrix() |> as_tibble(rownames = "valtozo") |>
  rename(beta = 2) |> filter(valtozo != "(Intercept)", beta != 0) |>
  ggplot(aes(beta, fct_reorder(valtozo, beta), fill = beta > 0)) + geom_col(show.legend = FALSE) + theme_statwars()

# --- 8. Idősor: Nyers vs. Szez. igazított, ARIMA/ETS előrejelzés, VAR IRF ---
df |> select(datum, Nyers = ertek, Szez_igazitott = sa) |> pivot_longer(-datum) |>
  ggplot(aes(datum, value, color = name)) + geom_line(linewidth = 1) + theme_statwars()
forecast::autoplot(fc) + theme_statwars()
tibble(h = 0:(nrow(irf_res$irf[[1]]) - 1), irf = irf_res$irf[[1]][, 1], lo = irf_res$Lower[[1]][, 1], hi = irf_res$Upper[[1]][, 1]) |>
  ggplot(aes(h, irf)) + geom_hline(yintercept = 0, linetype = "dashed") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = SW_COLORS[["navy"]], alpha = 0.2) +
  geom_line(color = SW_COLORS[["navy"]], linewidth = 1.2) + theme_statwars()

# --- 9. Területi statisztika: Moran scatterplot, LISA térkép, GWR béta-térkép ---
tibble(z = z_y, lag_z = lag_z) |> ggplot(aes(z, lag_z)) + geom_point(color = SW_COLORS[["navy"]], size = 2.5) +
  geom_hline(yintercept = 0, linetype = "dashed") + geom_vline(xintercept = 0, linetype = "dashed") +
  geom_smooth(method = "lm", se = FALSE, color = SW_COLORS[["terracotta"]]) + theme_statwars()
ggplot(map_df) + geom_sf(aes(fill = lisa_kat), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = c("High-High" = "#B23A2B", "Low-Low" = "#1F4E79", "High-Low" = "#E8A598", "Low-High" = "#8EB4D6", "Nem szign." = "#E5DDD0")) + theme_void()
ggplot(map_cc) + geom_sf(aes(fill = gwr_b1), color = "white", linewidth = 0.2) +
  scale_fill_gradient2(low = SW_COLORS[["terracotta"]], mid = "#FAF7F0", high = SW_COLORS[["navy"]]) + theme_void()

# --- 10. Klaszterezés (Silhouette + PCA) & Kvantilis regresszió ---
ggplot(k_eval, aes(k, sil)) + geom_line(color = SW_COLORS[["navy"]], linewidth = 1.2) + geom_point(size = 3) + theme_statwars()
pca_k <- prcomp(X)
df_cc |> mutate(PC1 = pca_k$x[, 1], PC2 = pca_k$x[, 2]) |>
  ggplot(aes(PC1, PC2, color = klaszter)) + geom_point(size = 3) + stat_ellipse(level = 0.68) + theme_statwars()
qr_df |> filter(term == "x1") |> ggplot(aes(tau, estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = SW_COLORS[["navy"]], alpha = 0.2) +
  geom_line(color = SW_COLORS[["navy"]], linewidth = 1.2) +
  geom_hline(yintercept = coef(lm(y ~ x1 + x2, df))[["x1"]], linetype = "dashed", color = SW_COLORS[["terracotta"]]) + theme_statwars()
