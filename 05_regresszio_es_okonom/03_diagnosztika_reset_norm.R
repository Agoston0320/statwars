# Regressziós diagnosztika: DW/BG/Newey-West, RESET, normalitás (n<=500/JB/Q-Q), Cook-távolság, DFBETAS & érzékenység

library(tidyverse)
library(lmtest)
library(sandwich)
library(tseries)
library(moments)
source("00_setup/00_stilus.R")

df_ido <- df %>% arrange(ev_valtozo) %>% drop_na(cel_valtozo, x1, x2, x3)
mod    <- lm(cel_valtozo ~ x1 + x2 + x3, data = df_ido)

# 1. Autokorreláció, specifikáció (RESET) és normalitás + ferdeség/csúcsosság
dwtest(mod)
bgtest(mod, order = 2)                                     # magasabb rendű / szezonálisnál order = 4
coeftest(mod, vcov = NeweyWest(mod))
resettest(mod, power = 2:3, type = "fitted")
e <- residuals(mod); jarque.bera.test(e)
c(ferdeseg = skewness(e), csucsossag = kurtosis(e), tobblet = kurtosis(e) - 3)
if (nobs(mod) <= 500) shapiro.test(e)                      # n > 500 felett Shapiro túlérzékeny -> Q-Q diagram + CLT!

# 2. Befolyásos pontok: Cook-távolság (4/n), DFBETAS (2/sqrt(n)), leverage, rstandard, rstudent
n_m <- nobs(mod)
befolyas_tbl <- tibble(obs = seq_len(n_m), leverage = hatvalues(mod), r_std = rstandard(mod), r_stud = rstudent(mod), cook_d = cooks.distance(mod)) %>%
  bind_cols(as_tibble(dfbetas(mod), .name_repair = ~ paste0("dfb_", .x))) %>%
  filter(cook_d > 4 / n_m | if_any(starts_with("dfb_"), ~ abs(.x) > 2 / sqrt(n_m))) %>% arrange(desc(cook_d))

# 3. Diagnosztikai ábrák (Q-Q + Cook-távolság 4/n küszöbbel)
tibble(r_std = rstandard(mod)) %>% ggplot(aes(sample = r_std)) +
  stat_qq(color = szin_fo) + stat_qq_line(color = szin_taupe, linetype = "dashed") +
  labs(title = "Standardizált reziduálisok Q–Q diagramja", x = "Elméleti kvantilisek", y = "Standardizált reziduális")
ggsave("output/03_qq_rezidualis.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

tibble(obs = seq_len(n_m), cook_d = cooks.distance(mod)) %>% ggplot(aes(x = obs, y = cook_d)) +
  geom_segment(aes(xend = obs, yend = 0), color = szin_fo) + geom_point(size = 1.5, color = szin_fo) +
  geom_hline(yintercept = 4 / n_m, linetype = "dashed", color = szin_szoveg) +
  labs(title = "Megfigyelésenkénti Cook-távolság (4/n küszöb)", x = "Megfigyelés", y = "Cook-távolság")
ggsave("output/03_cook_tavolsag.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# 4. Érzékenységi újrabecslés (Cook-szűrés és RESET-riasztásnál másodfokú + HAC)
mod_szurt <- lm(cel_valtozo ~ x1 + x2 + x3, data = df_ido %>% filter(cooks.distance(mod) <= 4 / n_m))
mod_kvad  <- lm(cel_valtozo ~ x1 + I(x1^2) + x2 + x3, data = df_ido)
coeftest(mod_kvad, vcov = NeweyWest(mod_kvad))
