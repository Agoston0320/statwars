# Idősor-dekompozíció (STL/decompose/mstl, naptárhatás, multiplikatív STL, variancia-arányok, X-13ARIMA-SEATS)

library(tidyverse)
library(zoo)
library(forecast)
library(seasonal)
source("00_setup/00_stilus.R")

# 1. Hézagmentes naptári rács (by = "month" ill. negyedéveshez: "quarter" és frequency = 4!) & interpoláció
df_ido <- df %>%
  arrange(datum_valtozo) %>%
  complete(datum_valtozo = seq.Date(min(datum_valtozo), max(datum_valtozo), by = "month")) %>%
  mutate(valtozonev = na.approx(valtozonev, na.rm = FALSE)) %>%
  filter(!is.na(valtozonev))
# Legalább 3 teljes év (>= 36 hó vagy >= 12 negyedév) szükséges!
y_ts <- ts(df_ido$valtozonev, start = c(year(min(df_ido$datum_valtozo)), month(min(df_ido$datum_valtozo))), frequency = 12)

# (Opcionális) Naptárhatás előszűrése STL előtt (ha van munkanap_dev és husvet_apr oszlop):
# naptar_mod <- lm(valtozonev ~ munkanap_dev + husvet_apr, data = df_ido)
# df_ido$naptar_kiig <- df_ido$valtozonev - fitted(naptar_mod) + coef(naptar_mod)[1]

# 2. Robusztus STL (időben rugalmas s.window = 13!), multiplikatív log-STL, Holt-Winters & X-13ARIMA-SEATS
stl_mod  <- stl(y_ts, s.window = 13, robust = TRUE)
stl_log  <- stl(log(pmax(y_ts, 1e-6)), s.window = 13, robust = TRUE) # ha szezonális kilengés nő a trenddel!
x13_mod  <- seas(y_ts); summary(x13_mod); qs(x13_mod)
hw_mod   <- hw(y_ts, seasonal = "multiplicative", h = 12)
decompose(y_ts, type = "multiplicative")$figure                      # havi szezonális indexek
# Magas frekvenciájú (heti/napi) többes szezonalitáshoz: mstl(msts(df_ido$valtozonev, seasonal.periods = c(7, 365.25)), robust = TRUE)

# 3. STL diagnosztika: variancia-arányok (maradék < 10%!), amplitúdó, Ljung-Box & utolsó 6 hónap
comp_stl <- stl_mod$time.series
round(100 * apply(comp_stl, 2, var) / sum(apply(comp_stl, 2, var)), 1)
range(comp_stl[, "seasonal"])
Box.test(comp_stl[, "remainder"], lag = 12, type = "Ljung-Box")

df_ido <- df_ido %>%
  mutate(
    ma_12       = rollmean(valtozonev, 12, fill = NA, align = "right"),
    trend_stl   = as.numeric(comp_stl[, "trend"]),
    szezon_stl  = as.numeric(comp_stl[, "seasonal"]),
    maradek_stl = as.numeric(comp_stl[, "remainder"]),
    sa_stl      = as.numeric(seasadj(stl_mod)),
    sa_stl_mult = exp(as.numeric(seasadj(stl_log))),
    sa_x13      = as.numeric(final(x13_mod))
  )
df_ido %>% select(datum_valtozo, valtozonev, szezon_stl, sa_stl, sa_x13) %>% tail(6)

# 4. Ábrák: X-13 szezonális kiigazítás + 4-paneles STL dekompozíció
ggplot(df_ido, aes(x = datum_valtozo)) +
  geom_line(aes(y = valtozonev, color = "Nyers"), linewidth = 0.8) +
  geom_line(aes(y = sa_x13, color = "Szezonálisan kiigazított (X-13)"), linewidth = 1.2) +
  scale_color_manual(values = c("Nyers" = szin_taupe, "Szezonálisan kiigazított (X-13)" = szin_fo)) +
  labs(title = "Szezonális kiigazítás (X-13ARIMA-SEATS)", x = "Dátum", y = "Érték", color = NULL)
ggsave("output/01_szezonalis_kiigazitas.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

df_ido %>%
  select(datum_valtozo, Eredeti = valtozonev, `Trend-ciklus` = trend_stl, Szezonális = szezon_stl, Maradék = maradek_stl) %>%
  pivot_longer(-datum_valtozo, names_to = "komp", values_to = "ertek") %>%
  mutate(komp = factor(komp, levels = c("Eredeti", "Trend-ciklus", "Szezonális", "Maradék"))) %>%
  ggplot(aes(x = datum_valtozo, y = ertek)) + geom_line(color = szin_fo, linewidth = 0.9) +
  facet_wrap(~ komp, ncol = 1, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Négypaneles robusztus STL-dekompozíció", x = "Dátum", y = "Érték")
ggsave("output/01_stl_negypanel.png", width = 10, height = 8, dpi = 300, bg = szin_hatter)
