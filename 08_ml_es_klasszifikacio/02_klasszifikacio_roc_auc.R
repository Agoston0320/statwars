# Klasszifikáció: Konfúziós mátrix, ROC/AUC és Youden/költség-küszöb

library(tidyverse)
library(rsample)
library(pROC)
source("00_setup/00_stilus.R")

df_kl <- df %>% drop_na(cel_binaris, x1, x2, x3)
set.seed(123)
felosztas <- initial_split(df_kl, prop = 0.80, strata = cel_binaris)
train_df  <- training(felosztas); test_df <- testing(felosztas)

mod     <- glm(cel_binaris ~ x1 + x2 + x3, data = train_df, family = binomial)
p_train <- predict(mod, train_df, type = "response")
p_test  <- predict(mod, test_df,  type = "response")

k_youden  <- as.numeric(coords(roc(train_df$cel_binaris, p_train, quiet = TRUE), "best", best.method = "youden", ret = "threshold")$threshold[1])
k_koltseg <- 1 / (1 + 5)

roc_te <- roc(test_df$cel_binaris, p_test, quiet = TRUE)
auc(roc_te)
table(Valos = test_df$cel_binaris, Elorejelzett = if_else(p_test >= k_youden, 1, 0))

ggroc(roc_te, legacy.axes = TRUE, color = szin_fo, linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = szin_taupe) +
  labs(title = "ROC-görbe", subtitle = paste0("Test AUC = ", formaz_hu(as.numeric(auc(roc_te)), 3)), x = "1 - Specificity", y = "Sensitivity")
ggsave("output/02_roc_gorbe.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
