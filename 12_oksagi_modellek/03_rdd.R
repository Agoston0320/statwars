# Regressziós diszkontinuitási modell (Sharp & Fuzzy RDD, sávszélesség-érzékenység, placebo & manipuláció-tesztek)

library(tidyverse)
library(fixest)
library(rdrobust)
library(rddensity)
source("00_setup/00_stilus.R")

kuszob <- 5000
df_rdd <- df %>% drop_na(cel_valtozo, futo_valtozo) %>% mutate(rel_x = futo_valtozo - kuszob, above = if_else(rel_x >= 0, 1, 0))

# 1. Sharp RDD (lokális lineáris p = 1, háromszög-kernel!) & kötelező lokális lineáris rdplot (NE globális p=4!)
rd_res <- rdrobust(y = df_rdd$cel_valtozo, x = df_rdd$futo_valtozo, c = kuszob, p = 1, kernel = "triangular")
summary(rd_res)
rdplot(y = df_rdd$cel_valtozo, x = df_rdd$futo_valtozo, c = kuszob, p = 1, kernel = "triangular")

# 2. Sávszélesség-érzékenységi táblázat (0.5x, 0.75x, 1x, 1.5x h_opt, háromszög-kernellel és HC1 SE-vel)
h_opt  <- rd_res$bws[1, 1]
h_racs <- round(h_opt * c(0.5, 0.75, 1, 1.5), 2)
map_dfr(h_racs, \(h_akt) {
  d_sub <- df_rdd %>% filter(abs(rel_x) <= h_akt) %>% mutate(w_tri = pmax(0, 1 - abs(rel_x) / h_akt))
  mod_h <- feols(cel_valtozo ~ above * rel_x, data = d_sub, weights = ~ w_tri, vcov = "HC1")
  ct    <- coeftable(mod_h)["above", ]
  tibble(h = h_akt, n_eff = nrow(d_sub), tau = ct["Estimate"], se = ct["Std. Error"], p = ct["Pr(>|t|)"])
})

# 3. Manipulációs próba (McCrary/rddensity + binomiális ablak-próba) & kovariáns-folytonossági placebo (elvárás p > 0.05!)
summary(rddensity(X = df_rdd$futo_valtozo, c = kuszob))
ablak <- h_opt * 0.5
binom.test(sum(df_rdd$rel_x >= 0 & df_rdd$rel_x <= ablak), sum(abs(df_rdd$rel_x) <= ablak), p = 0.5)
summary(rdrobust(y = df$kovarians_x, x = df$futo_valtozo, c = kuszob, p = 1, kernel = "triangular"))

# 4. Elmosódott (Fuzzy) RDD + 1. lépcsős F > 10 próba
summary(rdrobust(y = df$cel_valtozo, x = df$futo_valtozo, c = kuszob, fuzzy = df$kezelt_tenyleges, p = 1, kernel = "triangular"))
d_fuz <- df %>% drop_na(cel_valtozo, futo_valtozo, kezelt_tenyleges) %>%
  mutate(rel_x = futo_valtozo - kuszob, above = if_else(rel_x >= 0, 1, 0), w_tri = pmax(0, 1 - abs(rel_x) / h_opt)) %>% filter(abs(rel_x) <= h_opt)
mod_fuzzy <- feols(cel_valtozo ~ rel_x * above - above | 0 | kezelt_tenyleges ~ above, data = d_fuz, weights = ~ w_tri, vcov = "HC1")
summary(mod_fuzzy, stage = 1); summary(mod_fuzzy); fitstat(mod_fuzzy, ~ ivf1) # ivf1 > 10 kívánatos!
