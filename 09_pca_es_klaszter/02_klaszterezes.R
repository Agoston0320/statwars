# Klaszterezés (kollinearitás szűrés, k=2..6 WSS/Silhouette/PAM tábla, K-means, PAM medoidok, Ward dendrogram & egyezés)

library(tidyverse)
library(cluster)
library(factoextra)
source("00_setup/00_stilus.R")

df_kl <- df %>% drop_na(x1, x2, x3, x4)
X_num <- select(df_kl, x1, x2, x3, x4)
which(abs(cor(X_num)) > 0.9 & lower.tri(cor(X_num)), arr.ind = TRUE) # |r| > 0.9 szűrése!
X_sc <- scale(X_num); d_mat <- dist(X_sc)

# 1. Optimális klaszterszám (k = 2..6): könyök (WSS) + Silhouette (nstart = 25 & seed!) + PAM összevetés
set.seed(123)
fviz_nbclust(X_sc, kmeans, method = "wss", nstart = 25) + theme_verseny() + labs(title = "Könyök-módszer (WSS)")
ggsave("output/02_klaszter_konyok.png", width = 8, height = 5, dpi = 300, bg = szin_hatter)
fviz_nbclust(X_sc, kmeans, method = "silhouette", nstart = 25) + theme_verseny() + labs(title = "Átlagos sziluett k szerint")

map_dfr(2:6, \(k_val) {
  set.seed(123); km_k <- kmeans(X_sc, centers = k_val, nstart = 25); pam_k <- pam(X_sc, k = k_val)
  tibble(k = k_val, WSS = round(km_k$tot.withinss, 2), Sil_Kmeans = round(mean(silhouette(km_k$cluster, d_mat)[, 3]), 3), Sil_PAM = round(pam_k$silinfo$avg.width, 3))
})

# 2. K-means (BSS/TSS > 60%), PAM (medoidok) & Hierarchikus Ward.D2 + algoritmus-egyezés (> 85%!)
set.seed(123)
km_mod <- kmeans(X_sc, centers = 4, nstart = 25)
pam_m  <- pam(X_sc, k = 4)
hc_mod <- hclust(d_mat, method = "ward.D2"); hc_kl <- cutree(hc_mod, k = 4)

cat("WSS:", round(km_mod$tot.withinss, 2), "| BSS/TSS:", scales::percent(km_mod$betweenss / km_mod$totss, 0.1), "| PAM sil:", round(pam_m$silinfo$avg.width, 3), "\n")
df_kl %>% slice(pam_m$id.med)                              # reprezentatív medoidok
tab_egyezes <- table(Kmeans = km_mod$cluster, Ward = hc_kl); tab_egyezes
sum(apply(tab_egyezes, 1, max)) / nrow(df_kl)              # > 0.85 kívánatos!

# 3. Ábrák (sziluett-profil, PCA klasztertérkép, dendrogram) & klaszter-profilozás
sil_km <- silhouette(km_mod$cluster, d_mat); summary(sil_km)
fviz_silhouette(sil_km, palette = paletta_verseny[1:4]) + theme_verseny() + labs(title = "Sziluett-profil (K-means)")
ggsave("output/02_klaszter_sziluett.png", width = 8, height = 5, dpi = 300, bg = szin_hatter)

fviz_cluster(km_mod, data = X_sc, geom = "point", palette = paletta_verseny[1:4]) + theme_verseny() +
  labs(title = "K-means klasztertérkép (k = 4)", subtitle = "PCA vetületen", color = NULL, fill = NULL)
ggsave("output/02_klaszter_terkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

fviz_dend(hc_mod, k = 4, rect = TRUE, show_labels = FALSE, palette = paletta_verseny[1:4]) + theme_verseny() + labs(title = "Ward dendrogram")
ggsave("output/02_klaszter_dendrogram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

df_kl %>% mutate(klaszter = km_mod$cluster) %>% group_by(klaszter) %>% summarise(n = n(), across(c(x1, x2, x3, x4), mean), .groups = "drop")
