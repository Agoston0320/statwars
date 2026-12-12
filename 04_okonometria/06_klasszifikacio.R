# ==============================================================================
# 04_okonometria/06_klasszifikacio.R - Accuracy/TPR/TNR, ROC/AUC, Youden, Költség, SMOTE
# ==============================================================================
library(dplyr); library(ggplot2)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (kiegyensúlyozatlan bináris osztályozás, döntőben cseréld!) ---
set.seed(2026)
n <- 350
df <- data.frame(x1 = rnorm(n), x2 = rnorm(n)) |>
  mutate(y = rbinom(n, 1, plogis(-1.8 + 1.4 * x1 + 0.7 * x2)))

m <- glm(y ~ x1 + x2, data = df, family = binomial())
p <- fitted(m); y <- df$y

# 1. Accuracy, Sensitivity (TPR), Specificity (TNR) & ROC + AUC
th_grid <- seq(0, 1, by = 0.01)
roc_df <- bind_rows(lapply(th_grid, function(th) {
  pred <- as.integer(p >= th)
  tpr <- sum(pred == 1 & y == 1) / sum(y == 1)
  tnr <- sum(pred == 0 & y == 0) / sum(y == 0)
  data.frame(th = th, tpr = tpr, tnr = tnr, fpr = 1 - tnr, acc = mean(pred == y))
}))
auc <- sum((roc_df$tpr[-1] + head(roc_df$tpr, -1)) / 2 * abs(diff(roc_df$fpr)))
cat(sprintf("AUC = %.3f | 0.5 küszöbnél Accuracy = %.1f%%\n", auc, 100 * mean((p >= 0.5) == y)))

# 2. Optimális küszöbérték: Youden-index & veszteségfüggvény-alapú (c_FP = 1, c_FN = 4)
th_youden <- roc_df$th[which.max(roc_df$tpr + roc_df$tnr - 1)]
c_fp <- 1; c_fn <- 4
th_bayes  <- c_fp / (c_fp + c_fn) # Elméleti képlet: c_FP / (c_FP + c_FN)
cost_vec  <- sapply(th_grid, function(th) { pred <- as.integer(p >= th); c_fp*sum(pred==1 & y==0) + c_fn*sum(pred==0 & y==1) })
cat(sprintf("Optimális küszöb: Youden = %.2f | Veszteség képlet = %.2f | Empirikus min költség = %.2f\n",
            th_youden, th_bayes, th_grid[which.min(cost_vec)]))

p_roc <- ggplot(roc_df, aes(fpr, tpr)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_line(color = SW_COLORS["navy"], linewidth = 1.3) + theme_statwars(13) +
  labs(title = sprintf("ROC-görbe (AUC = %.3f)", auc), x = "1 - Specificitás (FPR)", y = "Szenzitivitás (TPR)")
save_plot(p_roc, "klasszifikacio_roc.png", "square")

# 3. Osztály-kiegyensúlyozás: Downsampling, Oversampling & SMOTE (minoritás k-NN interpoláció)
maj <- filter(df, y == 0); min_df <- filter(df, y == 1)
df_down <- bind_rows(sample_n(maj, nrow(min_df)), min_df)
df_over <- bind_rows(maj, sample_n(min_df, nrow(maj), replace = TRUE))

# Egyszerű SMOTE: szintetikus minoritás sorok az 5 legközelebbi minoritás szomszéd között
M_s <- as.matrix(min_df[, c("x1", "x2")]); n_syn <- nrow(maj) - nrow(min_df)
syn <- bind_rows(lapply(1:n_syn, function(i) {
  a <- sample(nrow(M_s), 1)
  dists <- rowSums((M_s - matrix(M_s[a, ], nrow(M_s), ncol(M_s), byrow = TRUE))^2)
  b <- sample(order(dists)[2:min(6, nrow(M_s))], 1)
  pt <- M_s[a, ] + runif(1) * (M_s[b, ] - M_s[a, ])
  data.frame(x1 = pt[1], x2 = pt[2], y = 1L)
}))
df_smote <- bind_rows(df, syn)
cat("SMOTE osztályarány:", table(df_smote$y), "\n")
