# Regressziós diszkontinuitási modell (RDD) és manipulációs teszt

library(tidyverse)
library(rdrobust)
library(rddensity)

kuszob <- 5000
summary(rdrobust(y = df$cel_valtozo, x = df$futo_valtozo, c = kuszob))
rdplot(y = df$cel_valtozo, x = df$futo_valtozo, c = kuszob)
summary(rddensity(X = df$futo_valtozo, c = kuszob))
