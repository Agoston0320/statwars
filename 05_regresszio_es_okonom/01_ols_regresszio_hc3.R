# OLS regresszió HC3 robusztus standard hibával, pozitív súlyozással, VIF/GVIF-fel és diagnosztikai ábrákkal

library(tidyverse)
library(fixest)
library(sandwich)
library(lmtest)
library(car)
library(modelsummary)
source("00_setup/00_stilus.R")

# 0. Előkészítés: pozitív súly (suly_valtozo > 0), báziskategória & ritka szintek összevonása
df_ols <- df %>%
  filter(!is.na(cel_valtozo), !is.na(suly_valtozo), suly_valtozo > 0) %>%
  mutate(kategoria_valtozo = fct_lump_min(as.factor(kategoria_valtozo), min = 10, other_level = "Egyéb") %>% fct_relevel("Alap_kategoria"))

# 1. Gyors 1-soros OLS + HC3 (súlyozatlan és súlyozott)
feols(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df, vcov = "HC3")
feols(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df_ols, weights = ~ suly_valtozo, vcov = "HC3")

# 2. Klasszikus lm() + HC3 + BP + VIF/GVIF^(1/(2*Df))^2 + modelsummary (* < 0.05)
mod   <- lm(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df)
mod_w <- lm(cel_valtozo ~ x1 + x2 + x3 + as.factor(kategoria_valtozo), data = df_ols, weights = suly_valtozo)
coeftest(mod, vcov = vcovHC(mod, type = "HC3"))
bptest(mod)

v_mat <- vif(mod) # többszintű faktornál GVIF^(1/(2*Df))^2 mérendő az 5 / 10 küszöbhöz!
if (is.matrix(v_mat)) as_tibble(v_mat, rownames = "valtozo") %>% mutate(VIF_ekv = `GVIF^(1/(2*Df))`^2) else v_mat

modelsummary(
  list("OLS (klasszikus)" = mod, "OLS (HC3)" = mod, "OLS súlyozott (HC3)" = mod_w),
  vcov = list("classical", "HC3", "HC3"),
  stars = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
  fmt = fmt_decimal(digits = 3, dec_mark = ",", big_mark = " ")
)

# 3. Ábrák: reziduálisok az illesztett értékek mentén + HC3 vs. klasszikus SE eltérés (%)
tibble(illesztett = fitted(mod), rez = residuals(mod)) %>%
  ggplot(aes(x = illesztett, y = rez)) + geom_hline(yintercept = 0, linetype = "dashed", color = szin_taupe) +
  geom_point(alpha = 0.7, color = szin_fo) + geom_smooth(method = "loess", se = FALSE, color = szin_szoveg) +
  labs(title = "Reziduálisok az illesztett értékek mentén", x = "Illesztett érték", y = "Reziduális")
ggsave("output/01_ols_rezidualis.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

tibble(v = names(coef(mod)), se_ols = sqrt(diag(vcov(mod))), se_hc3 = sqrt(diag(vcovHC(mod, type = "HC3")))) %>%
  mutate(elt_pct = (se_hc3 / se_ols - 1) * 100) %>%
  ggplot(aes(x = reorder(v, elt_pct), y = elt_pct)) + geom_hline(yintercept = 0, linetype = "dashed") +
  geom_col(fill = szin_fo) + coord_flip() + labs(title = "HC3 vs. klasszikus SE eltérés (%)", x = NULL, y = "Eltérés (%)")
ggsave("output/01_ols_hc3_se_elteres.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
