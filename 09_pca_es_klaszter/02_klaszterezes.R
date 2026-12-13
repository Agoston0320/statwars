# Klaszterezés (K-means, PAM, Hierarchikus) és klaszter-profilozás

library(tidyverse)
library(cluster)
library(factoextra)
source("00_setup/00_stilus.R")

df_kl <- df %>% drop_na(x1, x2, x3, x4)
X_sc  <- scale(select(df_kl, x1, x2, x3, x4))

fviz_nbclust(X_sc, kmeans, method = "silhouette")
set.seed(123)
km_mod <- kmeans(X_sc, centers = 4, nstart = 25)
pam_m  <- pam(X_sc, k = 4)
hc_mod <- hclust(dist(X_sc), method = "ward.D2")

fviz_cluster(km_mod, data = X_sc, geom = "point", palette = paletta_verseny[1:4]) +
  theme_verseny() +
  labs(title = "K-means klasztertérkép (k = 4)", subtitle = "PCA vetületen", color = NULL, fill = NULL)
ggsave("output/02_klaszter_terkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

df_kl %>% mutate(klaszter = km_mod$cluster) %>% group_by(klaszter) %>% summarise(n = n(), across(c(x1, x2, x3, x4), mean), .groups = "drop")
