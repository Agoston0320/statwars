# Növekedési ráták (MoM, QoQ, YoY, bázishatás), 4 trendmodell, Chow és Bai-Perron törések

library(tidyverse)
library(strucchange)
source("00_setup/00_stilus.R")

df_ido <- df %>%
  arrange(datum_valtozo) %>%
  filter(!is.na(valtozonev)) %>%
  mutate(
    t              = row_number(),
    mom_pct        = (valtozonev / lag(valtozonev, 1) - 1) * 100,
    qoq_pct        = (valtozonev / lag(valtozonev, 1) - 1) * 100,
    yoy_pct        = (valtozonev / lag(valtozonev, 12) - 1) * 100,
    bazishatas_szp = -lag(mom_pct, 12)
  )

# 4 trendmodell
summary(lm(valtozonev ~ t, data = df_ido))
summary(lm(log(pmax(valtozonev, 1e-6)) ~ t, data = df_ido))
summary(lm(valtozonev ~ log(t), data = df_ido))
summary(lm(valtozonev ~ poly(t, 2, raw = TRUE), data = df_ido))

# Bai-Perron és Chow strukturális töréspontok
bp_mod <- breakpoints(valtozonev ~ t, data = df_ido)
summary(bp_mod)
sctest(valtozonev ~ t, data = df_ido, type = "Chow", point = bp_mod$breakpoints[1])

ggplot(df_ido, aes(x = datum_valtozo, y = valtozonev)) +
  geom_line(color = szin_szoveg, linewidth = 1) +
  geom_vline(xintercept = df_ido$datum_valtozo[bp_mod$breakpoints], color = szin_fo, linetype = "dashed", linewidth = 1) +
  labs(title = "Idősor és Bai–Perron strukturális töréspontok", subtitle = "Piros szaggatott: becsült töréspontok", x = "Dátum", y = "Érték")
ggsave("output/02_strukturalis_toresek.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
