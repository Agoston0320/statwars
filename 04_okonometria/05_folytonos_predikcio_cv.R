# ==============================================================================
# 04_okonometria/05_folytonos_predikcio_cv.R - Veszteségfv, kritériumok, CV-k, Regularizáció
# ==============================================================================
library(tidyverse); library(tidymodels); library(glmnet)

# --- 1. Veszteségfüggvények, MSE/RMSE & Indirekt modellszelekció ---
# Torzítás-variancia felbontás: MSE = Bias^2 + Variance + Irreducible Error
m <- lm(y ~ x1 + x2, data = train)
pred <- predict(m, newdata = test)
sqrt(mean((test$y - pred)^2))                                  # RMSE (MSE gyöke)
mean(abs(test$y - pred))                                       # MAE (L1 veszteség)
summary(m)$adj.r.squared; AIC(m); BIC(m)                       # Indirekt kritériumok

# --- 2. Direkt validáció & Cross-Validation típusok (tidymodels / rsample) ---
split_80   <- initial_split(df, prop = 0.8)                    # 80/20 holdout
folds_k    <- vfold_cv(train, v = 5)                           # k-szoros CV
folds_ts   <- rolling_origin(df, initial = 60, assess = 12, cumulative = TRUE) # TimeSeriesSplit
folds_grp  <- group_vfold_cv(df, group = megye, v = 5)         # GroupKFold
# Spatial CV: spatialsample::spatial_clustering_cv(sf_df, v = 5)

# fit_resamples(linear_reg(), y ~ x1 + x2, resamples = folds_k) |> collect_metrics()

# --- 3. Regularizációs modellek: Lasso, Ridge, Elastic Net ---
X <- df |> select(x1, x2, x3, x4) |> as.matrix() |> scale()
m_lasso   <- cv.glmnet(X, df$y, alpha = 1)                     # Lasso (változószelekció)
m_ridge   <- cv.glmnet(X, df$y, alpha = 0)                     # Ridge
m_elastic <- cv.glmnet(X, df$y, alpha = 0.5)                   # Elastic Net
coef(m_lasso, s = "lambda.min")
