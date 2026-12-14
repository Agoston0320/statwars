# Train/Test vágás, rögzített CV foldid, egységes dummy-mátrix, OLS vs Ridge/Lasso/Elastic Net (lambda.min & 1se)

library(tidyverse)
library(rsample)
library(glmnet)
source("00_setup/00_stilus.R")

df_reg <- df %>% drop_na(cel_valtozo, x1, x2, x3, x4)
set.seed(123)
felosztas <- initial_split(df_reg, prop = 0.80)
train_df  <- training(felosztas); test_df <- testing(felosztas)

# 1. Egységes tervezőmátrix + nulla szórású oszlopok törlése + közös CV foldid
X_mind <- model.matrix(cel_valtozo ~ x1 + x2 + x3 + x4, data = df_reg)[, -1, drop = FALSE]
X_tr   <- X_mind[felosztas$in_id, , drop = FALSE]; X_te <- X_mind[-felosztas$in_id, , drop = FALSE]
nem0   <- apply(X_tr, 2, sd) > 0
X_tr   <- X_tr[, nem0, drop = FALSE]; X_te <- X_te[, nem0, drop = FALSE]

set.seed(123)
foldid   <- sample(rep(1:10, length.out = nrow(X_tr)))
cv_ridge <- cv.glmnet(X_tr, train_df$cel_valtozo, alpha = 0,   foldid = foldid, standardize = TRUE)
cv_lasso <- cv.glmnet(X_tr, train_df$cel_valtozo, alpha = 1,   foldid = foldid, standardize = TRUE)
cv_enet  <- cv.glmnet(X_tr, train_df$cel_valtozo, alpha = 0.5, foldid = foldid, standardize = TRUE)

# 2. OLS alapmodell & teljes tesztmintás összehasonlítás (Lambda, nemnulla változók, Test RMSE, Test R2)
ols_mod <- lm(train_df$cel_valtozo ~ ., data = as.data.frame(X_tr))
y_te    <- test_df$cel_valtozo
ert <- function(nev, pred, lam = 0, k = ncol(X_tr)) tibble(
  Modell = nev, Lambda = lam, Nemnulla = k,
  Test_RMSE = sqrt(mean((y_te - pred)^2)), Test_R2 = 1 - sum((y_te - pred)^2) / sum((y_te - mean(y_te))^2)
)
bind_rows(
  ert("OLS (teljes)",           predict(ols_mod, newdata = as.data.frame(X_te))),
  ert("Ridge (alpha=0, min)",   as.numeric(predict(cv_ridge, X_te, s = "lambda.min")), cv_ridge$lambda.min, sum(as.numeric(coef(cv_ridge, s = "lambda.min"))[-1] != 0)),
  ert("Elastic Net (0.5, min)", as.numeric(predict(cv_enet,  X_te, s = "lambda.min")), cv_enet$lambda.min,  sum(as.numeric(coef(cv_enet,  s = "lambda.min"))[-1] != 0)),
  ert("Lasso (alpha=1, min)",   as.numeric(predict(cv_lasso, X_te, s = "lambda.min")), cv_lasso$lambda.min, sum(as.numeric(coef(cv_lasso, s = "lambda.min"))[-1] != 0)),
  ert("Lasso (alpha=1, 1se)",   as.numeric(predict(cv_lasso, X_te, s = "lambda.1se")), cv_lasso$lambda.1se, sum(as.numeric(coef(cv_lasso, s = "lambda.1se"))[-1] != 0))
)

# 3. Együtthatók összehasonlítása + standardizált |beta| rangsor + CV/zsugorodási ábra
tibble(Valtozo = colnames(X_tr), OLS = coef(ols_mod)[-1],
       Ridge_min = as.numeric(coef(cv_ridge, s = "lambda.min"))[-1],
       Enet_min  = as.numeric(coef(cv_enet,  s = "lambda.min"))[-1],
       Lasso_1se = as.numeric(coef(cv_lasso, s = "lambda.1se"))[-1])

cv_lasso_std <- cv.glmnet(scale(X_tr), train_df$cel_valtozo, alpha = 1, foldid = foldid, standardize = FALSE)
tibble(Valtozo = colnames(X_tr), Std_Beta_1se = as.numeric(coef(cv_lasso_std, s = "lambda.1se"))[-1]) %>% arrange(desc(abs(Std_Beta_1se)))

png("output/01_lasso_regularizacio.png", width = 12, height = 5.5, units = "in", res = 300, bg = szin_hatter)
par(mfrow = c(1, 2))
plot(cv_lasso, main = "Lasso 10-szeres CV-MSE görbe")
plot(cv_lasso$glmnet.fit, xvar = "lambda", label = TRUE, main = "Együtthatók zsugorodási pályája")
abline(v = log(c(cv_lasso$lambda.min, cv_lasso$lambda.1se)), lty = 2, col = c(szin_szoveg, szin_fo))
dev.off()
