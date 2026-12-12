# ==============================================================================
# 07_sajat_extrak/01_klaszterezes.R - K-means, Hierarchikus klaszterezés & Silhouette
# ==============================================================================
library(tidyverse); library(cluster)

df_cc <- df |> drop_na(x1, x2, x3)
X <- df_cc |> select(x1, x2, x3) |> scale()

# Optimális klaszterszám (Silhouette)
map_dbl(2:6, \(k) mean(silhouette(kmeans(X, k, nstart = 25)$cluster, dist(X))[, 3]))

# K-means & Hierarchikus (Ward.D2)
km <- kmeans(X, centers = 4, nstart = 25)
hc <- hclust(dist(X), method = "ward.D2")

df_cc <- df_cc |> mutate(klaszter = as_factor(km$cluster), klaszter_hc = as_factor(cutree(hc, k = 4)))
df_cc |> summarise(elemszam = n(), across(c(x1, x2, x3), mean), .by = klaszter)
