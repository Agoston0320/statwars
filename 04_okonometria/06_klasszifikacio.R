# ==============================================================================
# 04_okonometria/06_klasszifikacio.R - Mutatók, ROC/AUC, Youden, Költség, SMOTE
# ==============================================================================
library(tidyverse); library(tidymodels); library(pROC); library(themis)
# ADAT: y_01 numerikus 0/1 (glm/ROC-hoz); y_fac = as_factor(y_01) (SMOTE/down/upsample-hoz).

split <- initial_split(df, prop = 0.8, strata = y_01)
train <- training(split); test <- testing(split) |> drop_na(y_01, x1, x2)

m <- glm(y_01 ~ x1 + x2, data = train, family = binomial())
y <- test$y_01; p <- predict(m, newdata = test, type = "response"); pred <- as.integer(p >= 0.5)

# --- 1. Accuracy, TPR, TNR, Precision, F1 & ROC + AUC (out-of-sample) ---
acc  <- mean(pred == y)                                        # Accuracy
tpr  <- sum(pred == 1 & y == 1) / sum(y == 1)                  # Sensitivity (TPR / Recall)
tnr  <- sum(pred == 0 & y == 0) / sum(y == 0)                  # Specificity (TNR)
prec <- sum(pred == 1 & y == 1) / sum(pred == 1)               # Precision (PPV)
f1   <- 2 * prec * tpr / (prec + tpr)                          # F1-score

r <- roc(y, p, levels = c(0, 1), direction = "<", quiet = TRUE)
auc(r); plot(r)                                                # ROC görbe + AUC

# --- 2. Optimális küszöbérték (Youden-index & veszteségfüggvény képlet) ---
coords(r, "best", best.method = "youden")                      # Youden-index (max TPR + TNR - 1)
p_opt <- c_FP / (c_FP + c_FN)                                  # Költségalapú optimális küszöb

# --- 3. Kiegyensúlyozatlan osztályok (CSAK train-en! step_smote: NA-mentes, numerikus X!) ---
train_down  <- recipe(y_fac ~ ., data = train) |> step_downsample(y_fac) |> prep() |> juice()
train_up    <- recipe(y_fac ~ ., data = train) |> step_upsample(y_fac)   |> prep() |> juice()
train_smote <- recipe(y_fac ~ ., data = train) |> step_smote(y_fac)      |> prep() |> juice()
