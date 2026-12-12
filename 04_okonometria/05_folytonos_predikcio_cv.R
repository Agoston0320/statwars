# ==============================================================================
# 04_okonometria/05_folytonos_predikcio_cv.R - Veszteségfv, kritériumok, CV-k, Regularizáció
# ==============================================================================
library(tidyverse); library(tidymodels); library(glmnet)

# --- 1. Train/Test felosztás, veszteségfüggvények & indirekt kritériumok ---
# Torzítás-variancia felbontás: MSE = Bias^2 + Variance + Irreducible Error
split_80 <- initial_split(df, prop = 0.8)                      # 80/20 holdout
train <- training(split_80); test <- testing(split_80)

m <- lm(y ~ x1 + x2, data = train)
pred <- predict(m, newdata = test)
sqrt(mean((test$y - pred)^2, na.rm = TRUE))                    # RMSE (MSE gyöke)
mean(abs(test$y - pred), na.rm = TRUE)                         # MAE (L1 veszteség)
summary(m)$adj.r.squared; AIC(m); BIC(m)                       # Indirekt kritériumok

# --- 2. Direkt Cross-Validation típusok (tidymodels / rsample) ---
folds_k   <- vfold_cv(train, v = 5)                            # k-szoros CV
folds_ts  <- rolling_origin(df, initial = 60, assess = 12, cumulative = TRUE) # bővülő (FALSE = gördülő)
folds_grp <- group_vfold_cv(df, group = megye, v = 5)          # GroupKFold
# Spatial CV: spatialsample::spatial_clustering_cv(sf_df, v = 5)

# fit_resamples(linear_reg(), y ~ x1 + x2, resamples = folds_k) |> collect_metrics()

# --- 3. Regularizációs modellek: Lasso, Ridge, Elastic Net ---
df_cc <- df |> drop_na(y, x1, x2, x3, x4)
X <- df_cc |> select(x1, x2, x3, x4) |> as.matrix() |> scale()
m_lasso   <- cv.glmnet(X, df_cc$y, alpha = 1)                  # Lasso (változószelekció)
m_ridge   <- cv.glmnet(X, df_cc$y, alpha = 0)                  # Ridge
m_elastic <- cv.glmnet(X, df_cc$y, alpha = 0.5)                # Elastic Net
coef(m_lasso, s = "lambda.min")
