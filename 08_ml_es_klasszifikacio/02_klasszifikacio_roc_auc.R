# Klasszifikáció: szivárgásmentes OOF CV Youden-hangolás, konfúziós metrikák, DeLong ROC-AUC CI & PR-AUC

library(tidyverse)
library(rsample)
library(pROC)
library(PRROC)
source("00_setup/00_stilus.R")

df_kl <- df %>% drop_na(cel_binaris, x1, x2, x3)
set.seed(123)
felosztas <- initial_split(df_kl, prop = 0.80, strata = cel_binaris)
train_df  <- training(felosztas); test_df <- testing(felosztas)

# 1. Szivárgásmentes K-szoros OOF CV valószínűségek a train mintán a Youden-küszöb hangolásához
cv_redok <- vfold_cv(train_df, v = 5, strata = cel_binaris)
oof_df <- map_dfr(cv_redok$splits, \(sp) {
  m_f <- glm(cel_binaris ~ x1 + x2 + x3, data = analysis(sp), family = binomial)
  tibble(cel_binaris = assessment(sp)$cel_binaris, p_oof = predict(m_f, assessment(sp), type = "response"))
})
roc_cv   <- roc(oof_df$cel_binaris, oof_df$p_oof, levels = c(0, 1), direction = "<", quiet = TRUE)
k_youden <- as.numeric(coords(roc_cv, "best", best.method = "youden", ret = "threshold", transpose = FALSE)$threshold[1])
koltseg_fn_fp <- 10; k_koltseg <- 1 / (1 + koltseg_fn_fp) # pl. FN 10x drágább, mint FP

# 2. Végső modell + független tesztkiértékelés (DeLong 95% AUC CI, küszöb-tábla: 0.50 vs Youden vs Költség)
mod    <- glm(cel_binaris ~ x1 + x2 + x3, data = train_df, family = binomial)
p_test <- predict(mod, test_df, type = "response")
roc_te <- roc(test_df$cel_binaris, p_test, levels = c(0, 1), direction = "<", quiet = TRUE)
preval <- mean(test_df$cel_binaris == 1)
c(prevalencia = preval, AUC = as.numeric(auc(roc_te)), DeLong_CI_lo = as.numeric(ci.auc(roc_te)[1]), DeLong_CI_hi = as.numeric(ci.auc(roc_te)[3]))

klassz_mut <- function(y_valos, p_hat, kuszob) {
  y_pred <- as.integer(p_hat >= kuszob)
  TP <- sum(y_valos == 1 & y_pred == 1); FP <- sum(y_valos == 0 & y_pred == 1)
  FN <- sum(y_valos == 1 & y_pred == 0); TN <- sum(y_valos == 0 & y_pred == 0)
  Sens <- TP / (TP + FN); Spec <- TN / (TN + FP)
  Prec <- if_else(TP + FP > 0, TP / (TP + FP), NA_real_); F1 <- if_else(!is.na(Prec) & (Prec + Sens) > 0, 2 * Prec * Sens / (Prec + Sens), NA_real_)
  tibble(Kuszob = kuszob, TP = TP, FP = FP, FN = FN, TN = TN, Sens = Sens, Spec = Spec, Prec = Prec, F1 = F1, Acc = (TP + TN) / length(y_valos), BalAcc = (Sens + Spec) / 2)
}
bind_rows(klassz_mut(test_df$cel_binaris, p_test, 0.50), klassz_mut(test_df$cel_binaris, p_test, k_youden), klassz_mut(test_df$cel_binaris, p_test, k_koltseg))

# 3. PR-AUC (PRROC: scores.class0 = pozitív osztály!) + ROC és PR görbék küszöbpontokkal
pr_te <- pr.curve(scores.class0 = p_test[test_df$cel_binaris == 1], scores.class1 = p_test[test_df$cel_binaris == 0], curve = TRUE)
pontok_roc <- bind_rows(klassz_mut(test_df$cel_binaris, p_test, 0.50) %>% mutate(Cimke = "c = 0,50"),
                        klassz_mut(test_df$cel_binaris, p_test, k_youden) %>% mutate(Cimke = paste0("Youden (", formaz_hu(k_youden, 2), ")")))

ggroc(roc_te, legacy.axes = TRUE, color = szin_fo, linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_point(data = pontok_roc, aes(x = 1 - Spec, y = Sens, shape = Cimke), size = 3.2, inherit.aes = FALSE) +
  labs(title = "ROC-görbe küszöbpontokkal", subtitle = paste0("Test AUC = ", formaz_hu(as.numeric(auc(roc_te)), 3)), x = "1 - Specificity (FPR)", y = "Sensitivity (TPR)", shape = NULL)
ggsave("output/02_roc_gorbe.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

ggplot(tibble(Recall = pr_te$curve[, 1], Precision = pr_te$curve[, 2]), aes(x = Recall, y = Precision)) +
  geom_line(color = szin_fo, linewidth = 1.2) + geom_hline(yintercept = preval, linetype = "dashed", color = szin_taupe) +
  labs(title = "Precision–Recall görbe", subtitle = paste0("PR-AUC = ", formaz_hu(pr_te$auc.integral, 3), " | Prevalencia = ", formaz_hu(preval * 100, 1), "%"), x = "Recall", y = "Precision")
ggsave("output/02_pr_gorbe.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
