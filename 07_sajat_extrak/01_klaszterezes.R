# ==============================================================================
# 07_sajat_extrak/01_klaszterezes.R - K-means, Hierarchikus klaszterezés & Silhouette
# ==============================================================================
library(tidyverse); library(cluster)
# ADAT: 1 sor = 1 megfigyelés; CSAK numerikus, NA-mentes, kötelezően skálázott (scale) változók!

df_cc <- df |> drop_na(x1, x2, x3)
X <- df_cc |> select(x1, x2, x3) |> scale()

# Optimális klaszterszám (Elbow WSS & Silhouette)
set.seed(42)
k_eval <- tibble(k = 2:6) |> mutate(
  km  = map(k, ~ kmeans(X, .x, nstart = 25)),
  wss = map_dbl(km, "tot.withinss"),
  sil = map_dbl(km, ~ mean(silhouette(.x$cluster, dist(X))[, 3]))
)
k_eval |> select(k, wss, sil)

# K-means & Hierarchikus (Ward.D2)
km <- kmeans(X, centers = 4, nstart = 25)
hc <- hclust(dist(X), method = "ward.D2")

df_cc <- df_cc |> mutate(klaszter = as_factor(km$cluster), klaszter_hc = as_factor(cutree(hc, k = 4)))
df_cc |> summarise(elemszam = n(), across(c(x1, x2, x3), mean), .by = klaszter)
