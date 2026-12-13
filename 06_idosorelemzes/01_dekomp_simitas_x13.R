# Idősor-dekompozíció (STL/decompose), mozgóátlag, Holt-Winters, szezonális index, X-13ARIMA-SEATS

library(tidyverse)
library(zoo)
library(forecast)
library(seasonal)
source("00_setup/00_stilus.R")

df_ido <- df %>% arrange(datum_valtozo) %>% filter(!is.na(valtozonev))
y_ts   <- ts(df_ido$valtozonev, start = c(year(min(df_ido$datum_valtozo)), month(min(df_ido$datum_valtozo))), frequency = 12)

# Dekompozíciók, mozgóátlag, Holt-Winters és X-13ARIMA-SEATS
stl_mod <- stl(y_ts, s.window = "periodic", robust = TRUE)
x13_mod <- seas(y_ts)
hw_mod  <- hw(y_ts, seasonal = "multiplicative", h = 12)

decompose(y_ts, type = "multiplicative")$figure # Havi szezonális indexek

df_ido <- df_ido %>%
  mutate(ma_12 = rollmean(valtozonev, 12, fill = NA, align = "right"), sa_stl = as.numeric(seasadj(stl_mod)), sa_x13 = as.numeric(final(x13_mod)))

ggplot(df_ido, aes(x = datum_valtozo)) +
  geom_line(aes(y = valtozonev, color = "Nyers"), linewidth = 0.8) +
  geom_line(aes(y = sa_x13, color = "Szezonálisan kiigazított (X-13)"), linewidth = 1.2) +
  scale_color_manual(values = c("Nyers" = szin_taupe, "Szezonálisan kiigazított (X-13)" = szin_fo)) +
  labs(title = "Szezonális kiigazítás (X-13ARIMA-SEATS)", subtitle = "Nyers és kiigazított idősor", x = "Dátum", y = "Érték", color = NULL)
ggsave("output/01_szezonalis_kiigazitas.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
