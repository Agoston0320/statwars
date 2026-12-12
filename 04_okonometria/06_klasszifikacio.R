# ==============================================================================
# 04_okonometria/06_klasszifikacio.R - Mutatók, ROC/AUC, Youden, Költség, SMOTE
# ==============================================================================
library(tidyverse); library(tidymodels); library(pROC); library(themis)

m <- glm(y_01 ~ x1 + x2, data = df, family = binomial())
y <- m$y; p <- fitted(m); pred <- as.integer(p >= 0.5)

# --- 1. Accuracy, Sensitivity (TPR), Specificity (TNR) & ROC + AUC ---
mean(pred == y)                                                # Accuracy
sum(pred == 1 & y == 1) / sum(y == 1)                          # Sensitivity (TPR)
sum(pred == 0 & y == 0) / sum(y == 0)                          # Specificity (TNR)

r <- roc(y, p); auc(r); plot(r)                                # ROC görbe + AUC

# --- 2. Optimális küszöbérték (Youden-index & veszteségfüggvény képlet) ---
coords(r, "best", best.method = "youden")                      # Youden-index (max TPR + TNR - 1)
p_opt <- c_FP / (c_FP + c_FN)                                  # Költségalapú optimális küszöb

# --- 3. Kiegyensúlyozatlan osztályok: Downsampling, Oversampling & SMOTE ---
recipe(y_fac ~ ., data = df) |> step_downsample(y_fac)         # Downsampling
recipe(y_fac ~ ., data = df) |> step_upsample(y_fac)           # Oversampling
recipe(y_fac ~ ., data = df) |> step_smote(y_fac) |> prep() |> juice() # SMOTE
