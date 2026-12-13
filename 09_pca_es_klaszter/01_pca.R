# PCA (főkomponens-elemzés) és kompozit index készítése

library(tidyverse)

df_pca  <- df %>% drop_na(x1, x2, x3, x4)
pca_mod <- prcomp(select(df_pca, x1, x2, x3, x4), center = TRUE, scale. = TRUE)

summary(pca_mod)
round(pca_mod$rotation, 3)
df_pca$PC1 <- pca_mod$x[, 1]
