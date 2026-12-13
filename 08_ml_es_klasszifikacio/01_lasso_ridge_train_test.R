# Train/Test vágás, Lasso, Ridge és Elastic Net (cv.glmnet)

library(tidyverse)
library(rsample)
library(glmnet)

df_reg <- df %>% drop_na(cel_valtozo, x1, x2, x3, x4)
set.seed(123)
felosztas <- initial_split(df_reg, prop = 0.80)
train_df  <- training(felosztas); test_df <- testing(felosztas)

X_tr <- model.matrix(cel_valtozo ~ x1 + x2 + x3 + x4, data = train_df)[, -1]
X_te <- model.matrix(cel_valtozo ~ x1 + x2 + x3 + x4, data = test_df)[, -1]

set.seed(123)
cv_ridge <- cv.glmnet(X_tr, train_df$cel_valtozo, alpha = 0,   standardize = TRUE)
cv_lasso <- cv.glmnet(X_tr, train_df$cel_valtozo, alpha = 1,   standardize = TRUE)
cv_enet  <- cv.glmnet(X_tr, train_df$cel_valtozo, alpha = 0.5, standardize = TRUE)

coef(cv_lasso, s = "lambda.1se")
c(
  RMSE_Ridge = sqrt(mean((test_df$cel_valtozo - as.numeric(predict(cv_ridge, X_te, s = "lambda.min")))^2)),
  RMSE_Lasso = sqrt(mean((test_df$cel_valtozo - as.numeric(predict(cv_lasso, X_te, s = "lambda.min")))^2)),
  RMSE_ENet  = sqrt(mean((test_df$cel_valtozo - as.numeric(predict(cv_enet,  X_te, s = "lambda.min")))^2))
)
