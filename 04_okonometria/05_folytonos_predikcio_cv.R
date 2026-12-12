# ==============================================================================
# 04_okonometria/05_folytonos_predikcio_cv.R - Veszteségfv, Bias-Var, AIC/BIC, CV-k, Lasso/Ridge
# ==============================================================================
library(dplyr); library(glmnet)

set.seed(2026)
n <- 150
df <- data.frame(id = rep(1:15, each = 10), ev = rep(2015:2024, 15),
                 lon = rep(runif(15, 16, 22), each = 10), lat = rep(runif(15, 46, 48.5), each = 10),
                 x1 = runif(n, 0, 10), x2 = rnorm(n), x3 = rnorm(n)) |>
  mutate(y = 3 + 2 * sin(x1 / 2) + 0.5 * x2 + rnorm(n, 0, 0.7))

# 1. Veszteségfüggvények (MSE, RMSE, MAE, Huber) & Indirekt kritériumok (Adj. R2, AIC, BIC)
m1 <- lm(y ~ x1 + x2, df); m2 <- lm(y ~ poly(x1, 3) + x2, df)
huber <- function(e, d = 1) mean(ifelse(abs(e) <= d, 0.5 * e^2, d * (abs(e) - 0.5 * d)))
cat(sprintf("MSE=%.3f | RMSE=%.3f | MAE=%.3f | Huber=%.3f | Adj.R2=%.3f | AIC=%.1f | BIC=%.1f\n",
            mean(resid(m2)^2), sqrt(mean(resid(m2)^2)), mean(abs(resid(m2))), huber(resid(m2)),
            summary(m2)$adj.r.squared, AIC(m2), BIC(m2)))

# 2. Torzítás-variancia felbontás (1., 3., 10. fokú polinom MC-szimulációval)
grid <- seq(0, 10, length.out = 50); f_true <- 3 + 2 * sin(grid / 2)
bv <- sapply(c(1, 3, 10), function(deg) {
  preds <- replicate(100, { x_s <- runif(60, 0, 10); y_s <- 3 + 2*sin(x_s/2) + rnorm(60, 0, 0.7)
                            predict(lm(y_s ~ poly(x_s, deg, raw = TRUE)), data.frame(x_s = grid)) })
  c(Bias2 = mean((rowMeans(preds) - f_true)^2), Var = mean(apply(preds, 1, var)))
})
colnames(bv) <- paste0("Fok_", c(1, 3, 10)); print(round(bv, 3))

# 3. Direkt validáció: 80/20 Holdout, k-szoros CV, GroupKFold, TimeSeriesSplit, Spatial CV
cv_rmse <- function(folds) mean(sapply(unique(folds), function(k) {
  m <- lm(y ~ poly(x1, 3) + x2, df[folds != k, ])
  sqrt(mean((df$y[folds == k] - predict(m, df[folds == k, ]))^2))
}))
tr <- sample(n, 0.8 * n)
rmse_hold <- sqrt(mean((df$y[-tr] - predict(lm(y ~ poly(x1, 3) + x2, df[tr, ]), df[-tr, ]))^2))
rmse_k5   <- cv_rmse(sample(rep(1:5, length.out = n)))
rmse_grp  <- cv_rmse(as.integer(factor(df$id)))                                # GroupKFold
rmse_spat <- cv_rmse(kmeans(df[, c("lon", "lat")], centers = 4)$cluster)       # Spatial CV
rmse_ts   <- mean(sapply(2021:2024, function(t_ev) {                            # TimeSeriesSplit
  m <- lm(y ~ poly(x1, 3) + x2, df[df$ev < t_ev, ])
  sqrt(mean((df$y[df$ev == t_ev] - predict(m, df[df$ev == t_ev, ]))^2))
}))
cat(sprintf("RMSE: Holdout=%.3f | 5-fold=%.3f | GroupCV=%.3f | SpatialCV=%.3f | TimeSplit=%.3f\n",
            rmse_hold, rmse_k5, rmse_grp, rmse_spat, rmse_ts))

# 4. Regularizáció: Lasso (alpha=1), Ridge (alpha=0), Elastic Net (alpha=0.5)
X <- scale(as.matrix(df[, c("x1", "x2", "x3")]))
for (a in c(1, 0, 0.5)) {
  cv <- cv.glmnet(X, df$y, alpha = a)
  cat(sprintf("alpha=%.1f min CV-MSE=%.3f | béták: %s\n", a, min(cv$cvm),
              paste(round(as.numeric(coef(cv, s = "lambda.min"))[-1], 3), collapse = ", ")))
}
