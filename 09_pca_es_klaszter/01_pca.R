# PCA: mintaméret, KMO/MSA & Bartlett-teszt, Kaiser (> 1), korrelációs töltések (h2), előjel-igazítás, Scree & Biplot

library(tidyverse)
library(psych)
library(factoextra)
source("00_setup/00_stilus.R")

df_pca <- df %>% drop_na(x1, x2, x3, x4)
X_pca  <- df_pca %>% select(x1, x2, x3, x4)

# 1. Alkalmassági ellenőrzés (n >= 5*p és n >= 100), korrelációs mátrix, KMO/MSA & Bartlett-teszt
cat("n =", nrow(X_pca), "| 5*p =", 5 * ncol(X_pca), "| n >= 100:", nrow(X_pca) >= 100, "\n")
R_mat <- cor(X_pca); round(R_mat, 3)
KMO(R_mat)                                # összesített MSA (>= 0.60 jó) és egyéni MSA
cortest.bartlett(R_mat, n = nrow(X_pca))  # p < 0.05 elvárt

# 2. PCA becslés, Kaiser-kritérium (eigenvalue > 1) & kumulatív variancia (>= 70%)
pca_mod <- prcomp(X_pca, center = TRUE, scale. = TRUE)
eig_tbl <- get_eigenvalue(pca_mod); print(eig_tbl)
m_opt   <- max(1L, sum(eig_tbl$eigenvalue > 1))

# 3. Korrelációs töltések (v_jk * sqrt(lambda_k)) és kommunalitások (h2) — NE keverd a rotation-nel!
loadings_mat <- sweep(pca_mod$rotation, 2, pca_mod$sdev, "*")
h2 <- rowSums(loadings_mat[, 1:m_opt, drop = FALSE]^2)
tibble(Valtozo = rownames(loadings_mat)) %>% bind_cols(as_tibble(round(loadings_mat[, 1:m_opt, drop = FALSE], 3))) %>% mutate(h2 = round(h2, 3))

# Előjel-ellenőrzés (ha fő mutató negatívan tölt -> * -1!) és Kaiser-komponensek elmentése
irany  <- ifelse(loadings_mat["x1", 1] < 0, -1, 1)
df_pca <- df_pca %>% mutate(PC1 = irany * pca_mod$x[, 1], PC2 = pca_mod$x[, 2])

# 4. Scree plot (Kaiser = 1 vonallal) és PC1-PC2 korrelációs biplot
fviz_eig(pca_mod, choice = "eigenvalue", addlabels = TRUE, barfill = szin_fo, barcolor = szin_fo) +
  geom_hline(yintercept = 1, linetype = "dashed", color = szin_szoveg) + theme_verseny() +
  labs(title = "PCA sajátérték-könyökábra (Kaiser > 1)", x = "Főkomponens", y = "Sajátérték")
ggsave("output/01_pca_scree.png", width = 9, height = 5, dpi = 300, bg = szin_hatter)

fviz_pca_biplot(pca_mod, geom.ind = "point", repel = TRUE, col.var = szin_szoveg, col.ind = szin_fo) + theme_verseny() +
  labs(title = "PCA korrelációs biplot (PC1–PC2)")
ggsave("output/01_pca_biplot.png", width = 9, height = 5.6, dpi = 300, bg = szin_hatter)
