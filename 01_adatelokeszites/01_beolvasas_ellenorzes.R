# Adatok beolvasása (CSV, magyar CSV2, Excel, RDS) és gyors ellenőrzés

library(tidyverse)
library(readxl)

# Beolvasás (használd a megfelelő sort)
df <- read_csv("fajlnev.csv")
df <- read_csv2("fajlnev.csv")
df <- read_excel("fajlnev.xlsx", sheet = "munkalap_neve")
df <- readRDS("fajlnev.rds")

# Gyors ellenőrzés
glimpse(df)
summary(df)
