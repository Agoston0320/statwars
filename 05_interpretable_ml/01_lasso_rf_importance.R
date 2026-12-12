# ==============================================================================
# 05_interpretable_ml/01_lasso_rf_importance.R - LASSO szelekció & Random Forest PDP
# ==============================================================================
library(glmnet); library(ranger); library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 160
df <- data.frame(
  diploma = runif(n, 10, 45), vallalkozas = rnorm(n, 60, 15), beruhazas = rnorm(n, 300, 80),
  zaj1 = rnorm(n), zaj2 = rnorm(n), mobilnet = runif(n, 50, 98)
) |> mutate(korrelalt = 0.9 * diploma + rnorm(n, 0, 2.5),
            y = 20 + 18 * log(diploma / 10) + 0.25 * vallalkozas + ifelse(mobilnet > 75, 8, 0) + rnorm(n, 0, 4.5))

x_vars <- setdiff(names(df), "y")
X_mat  <- scale(as.matrix(df[, x_vars]))

# 1. Keresztvalidált LASSO (alpha = 1; Elastic Net-hez: alpha = 0.5)
set.seed(2026)
cv <- cv.glmnet(X_mat, df$y, alpha = 1)
b_df <- data.frame(valtozo = x_vars, beta = as.numeric(coef(cv, s = "lambda.min"))[-1]) |>
  filter(abs(beta) > 1e-6)

p_lasso <- ggplot(b_df, aes(reorder(valtozo, abs(beta)), beta, fill = beta > 0)) +
  geom_col(show.legend = FALSE, width = 0.6) + coord_flip() +
  scale_fill_manual(values = c("TRUE" = unname(SW_COLORS["navy"]), "FALSE" = unname(SW_COLORS["terracotta"]))) +
  theme_statwars(13) + labs(title = "LASSO változószelekció (standardizált béták)", x = NULL, y = "Hatás (+1 SD)")
save_plot(p_lasso, "ml_lasso_szelekcio.png", "half")

# 2. Random Forest + Permutációs fontosság + Partial Dependence Plot (PDP)
rf <- ranger(y ~ ., data = df, num.trees = 500, importance = "permutation", seed = 2026)
cat(sprintf("RF OOB R2 = %.3f | RMSE = %.2f\n", rf$r.squared, sqrt(rf$prediction.error)))

imp_df <- data.frame(valtozo = names(rf$variable.importance), fontossag = rf$variable.importance)
p_rf <- ggplot(imp_df, aes(reorder(valtozo, fontossag), fontossag)) +
  geom_col(fill = SW_COLORS["teal"], width = 0.6) + coord_flip() + theme_statwars(13) +
  labs(title = sprintf("Random Forest fontosság (OOB R² = %.2f)", rf$r.squared), x = NULL, y = "MSE növekedés")
save_plot(p_rf, "ml_rf_fontossag.png", "half")

# PDP görbe a "diploma" változóra
grid_x <- seq(min(df$diploma), max(df$diploma), length.out = 35)
pdp_y  <- sapply(grid_x, function(g) { d_tmp <- df; d_tmp$diploma <- g; mean(predict(rf, d_tmp)$predictions) })
p_pdp <- ggplot(data.frame(diploma = grid_x, y_hat = pdp_y), aes(diploma, y_hat)) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.3) + theme_statwars(13) +
  labs(title = "Random Forest PDP: diploma nemlineáris hatása", x = "Diplomások (%)", y = "Várható y")
save_plot(p_pdp, "ml_rf_pdp.png", "half")
