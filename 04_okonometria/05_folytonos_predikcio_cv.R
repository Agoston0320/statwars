# ==============================================================================
# 04_okonometria/05_folytonos_predikcio_cv.R - Veszteségfv, kritériumok, CV-k, Regularizáció
# ==============================================================================
library(tidyverse); library(tidymodels); library(glmnet)
# ADAT: 1 sor = 1 megfigyelés; idősoros CV-hez előtte arrange(datum)!

# --- 1. Train/Test felosztás, veszteségfüggvények & indirekt kritériumok ---
# Torzítás-variancia felbontás: MSE = Bias^2 + Variance + Irreducible Error
split_80 <- initial_split(df, prop = 0.8)                      # 80/20 holdout
train <- training(split_80); test <- testing(split_80)

m <- lm(y ~ x1 + x2, data = train)
pred <- predict(m, newdata = test)
sqrt(mean((test$y - pred)^2, na.rm = TRUE))                    # RMSE (MSE gyöke)
mean(abs(test$y - pred), na.rm = TRUE)                         # MAE (L1 veszteség)
summary(m)$adj.r.squared; AIC(m); BIC(m)                       # Indirekt kritériumok (csak azonos mintán és y skálán!)

# --- 2. Direkt Cross-Validation típusok (tidymodels / rsample) ---
folds_k   <- vfold_cv(train, v = 5)                            # k-szoros CV
folds_ts  <- rolling_origin(df, initial = 60, assess = 12, cumulative = TRUE) # bővülő (FALSE = gördülő)
folds_grp <- group_vfold_cv(df, group = megye, v = 5)          # GroupKFold
# Spatial CV: spatialsample::spatial_clustering_cv(sf_df, v = 5)

# fit_resamples(linear_reg(), y ~ x1 + x2, resamples = folds_k) |> collect_metrics()

# --- 3. Regularizációs modellek: Lasso, Ridge, Elastic Net ---
# cv.glmnet automatikusan skáláz CV-n belül (nincs data leakage!), model.matrix a faktorokat is kezeli!
train_cc <- train |> drop_na(y, x1, x2, x3, x4)
X_train <- model.matrix(y ~ x1 + x2 + x3 + x4, data = train_cc)[, -1]
m_lasso   <- cv.glmnet(X_train, train_cc$y, alpha = 1)         # Lasso (változószelekció)
m_ridge   <- cv.glmnet(X_train, train_cc$y, alpha = 0)         # Ridge
m_elastic <- cv.glmnet(X_train, train_cc$y, alpha = 0.5)       # Elastic Net
coef(m_lasso, s = "lambda.min"); coef(m_lasso, s = "lambda.1se")
# X_test <- model.matrix(y ~ x1 + x2 + x3 + x4, data = drop_na(test, y, x1, x2, x3, x4))[, -1]
# pred_lasso <- predict(m_lasso, newx = X_test, s = "lambda.1se")
