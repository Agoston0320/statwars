# Növekedési ráták (MoM/QoQ/YoY, YTD, CAGR, bázishatás), HP-szűrő, 4 trend, Chow (t0), Quandt-Andrews sup-F & Bai-Perron

library(tidyverse)
library(zoo)
library(lmtest)
library(strucchange)
source("00_setup/00_stilus.R")

freq_s <- 12 # 12 = havi adat (MoM), 4 = negyedéves adat (QoQ)!

# 1. Hézagmentes rács + SA soron számolt rövid ütem (rovid_pct) + YoY + YTD + CAGR + bázishatás
df_ido <- df %>%
  arrange(datum_valtozo) %>%
  complete(datum_valtozo = seq.Date(min(datum_valtozo), max(datum_valtozo), by = ifelse(freq_s == 12, "month", "quarter"))) %>%
  mutate(
    valtozonev       = na.approx(valtozonev, na.rm = FALSE),
    sa_sor           = na.approx(sa_sor, na.rm = FALSE), # 01-ből (X-13 / STL szezonálisan kiigazított sor)
    t                = row_number(),
    rovid_pct        = (sa_sor / lag(sa_sor, 1) - 1) * 100,       # szezonkorrigált MoM / QoQ!
    yoy_pct          = (valtozonev / lag(valtozonev, freq_s) - 1) * 100,
    yoy_valtozas_szp = yoy_pct - lag(yoy_pct, 1),
    bazishatas_szp   = -lag(rovid_pct, freq_s),
    bazis_dominans   = abs(bazishatas_szp) > abs(rovid_pct)
  ) %>%
  filter(!is.na(valtozonev)) %>%
  mutate(ev = year(datum_valtozo)) %>%
  group_by(ev) %>% mutate(ytd_osszeg = cumsum(valtozonev)) %>% ungroup() %>%
  mutate(ytd_pct = (ytd_osszeg / lag(ytd_osszeg, freq_s) - 1) * 100)

N_ev <- as.numeric(difftime(max(df_ido$datum_valtozo), min(df_ido$datum_valtozo), units = "days")) / 365.25
c(cagr_pct = ((last(df_ido$valtozonev) / first(df_ido$valtozonev))^(1 / N_ev) - 1) * 100)

# 2. Mátrixos Hodrick-Prescott (HP) szűrő (lambda: 100 éves, 1600 negyedéves, 14400 havi)
lambda_hp <- case_when(freq_s == 1 ~ 100, freq_s == 4 ~ 1600, TRUE ~ 14400)
T_len <- nrow(df_ido); D_mat <- diff(diag(T_len), differences = 2)
df_ido <- df_ido %>% mutate(
  hp_trend   = as.numeric(solve(diag(T_len) + lambda_hp * crossprod(D_mat), valtozonev)),
  ciklus_pct = 100 * (valtozonev - hp_trend) / hp_trend
)

# 3. 4 trendmodell & strukturális törések (SA soron! autokorreláció check -> exogén Chow -> Quandt-Andrews sup-F -> Bai-Perron)
m_lin <- lm(sa_sor ~ t, data = df_ido); bgtest(m_lin, order = 4)
summary(m_lin); summary(lm(log(pmax(sa_sor, 1e-6)) ~ t, df_ido)); summary(lm(sa_sor ~ log(t), df_ido)); summary(lm(sa_sor ~ poly(t, 2, raw = TRUE), df_ido))

t0_exogen <- 24 # CSAK előzetesen kijelölt eseményre (nem adatból választott pontra!)
sctest(sa_sor ~ t, data = df_ido, type = "Chow", point = t0_exogen)
fs_mod <- Fstats(sa_sor ~ t, data = df_ido, from = 0.15, to = 0.85); sctest(fs_mod, type = "supF")

bp_mod <- breakpoints(sa_sor ~ t, data = df_ido, h = 0.15); summary(bp_mod)
tores_idx <- bp_mod$breakpoints[!is.na(bp_mod$breakpoints)]
df_ido$bp_illesztett <- if (length(tores_idx) > 0) fitted(lm(sa_sor ~ breakfactor(bp_mod) / t, df_ido)) else fitted(m_lin)

# 4. Ábrák: bázishatás, HP-trend & Bai-Perron szegmentált trendek
df_ido %>% slice_tail(n = 12) %>% select(datum_valtozo, `Aktuális` = rovid_pct, `Bázishatás` = bazishatas_szp) %>%
  pivot_longer(-datum_valtozo, names_to = "komp", values_to = "szp") %>%
  ggplot(aes(x = datum_valtozo, y = szp, fill = komp)) + geom_col() + geom_hline(yintercept = 0, color = szin_szoveg) +
  scale_fill_manual(values = c("Aktuális" = szin_fo, "Bázishatás" = szin_taupe)) +
  labs(title = "YoY változás bázishatás-felbontása", x = "Dátum", y = "Százalékpont", fill = NULL)
ggsave("output/02_bazishatas_felbontas.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

ggplot(df_ido, aes(x = datum_valtozo)) + geom_line(aes(y = sa_sor, color = "Szezonkorrigált sor"), linewidth = 0.9) +
  geom_line(aes(y = bp_illesztett, color = "Bai–Perron trend"), linewidth = 1.1) +
  geom_vline(xintercept = df_ido$datum_valtozo[tores_idx], color = szin_fo, linetype = "dashed") +
  scale_color_manual(values = c("Szezonkorrigált sor" = szin_szoveg, "Bai–Perron trend" = szin_fo)) +
  scale_y_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Bai–Perron strukturális töréspontok", x = "Dátum", y = "Érték", color = NULL)
ggsave("output/02_strukturalis_toresek.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
