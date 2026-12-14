# Oaxaca-Blinder dekompozíció (pooled group.weights = -2, Jann HC3 SE, változószintű tábla & vízszintes ábra)

library(tidyverse)
library(oaxaca)
library(sandwich)
source("00_setup/00_stilus.R")

# 0 = A csoport, 1 = B referencia-csoport (NE ábécére bízzuk: explicit hasonlítsuk B-hez!)
df_oax <- df %>%
  drop_na(cel_valtozo, x1, x2, x3, csoport_binaris) %>%
  mutate(csoport_binaris = droplevels(as.factor(csoport_binaris)), csop_B = as.integer(csoport_binaris == "B"))

df_oax %>% group_by(csoport_binaris) %>% summarise(n = n(), atlag = mean(cel_valtozo), exp_atlag = exp(mean(cel_valtozo)), .groups = "drop")

# 1. Háromszoros és kétszeres összesítő tábla (pooled OLS csoportjelzővel: group.weights = -2)
set.seed(123)
oax_mod <- oaxaca(cel_valtozo ~ x1 + x2 + x3 | csop_B, data = df_oax, group.weights = -2, R = 500)
# Log-kimenetnél százalékos rés: (exp(oax_mod$y$y.diff) - 1) * 100

y_diff   <- oax_mod$y$y.diff
se_ydiff <- sqrt(var(df_oax$cel_valtozo[df_oax$csop_B == 0]) / sum(df_oax$csop_B == 0) +
                 var(df_oax$cel_valtozo[df_oax$csop_B == 1]) / sum(df_oax$csop_B == 1))
tf <- oax_mod$threefold$overall
tw <- oax_mod$twofold$overall[oax_mod$twofold$overall[, "group.weight"] == -2, ]

tibble(
  Komponens = c("Teljes különbség (A - B)", "3-szoros: Összetétel (E)", "3-szoros: Együtthatók (C)", "3-szoros: Interakció (I)", "2-szeres: Magyarázott (Q)", "2-szeres: Nem magyarázott (U)"),
  Becsles = c(y_diff, tf["coef(endowments)"], tf["coef(coefficients)"], tf["coef(interaction)"], tw["coef(explained)"], tw["coef(unexplained)"]),
  SE = c(se_ydiff, tf["se(endowments)"], tf["se(coefficients)"], tf["se(interaction)"], tw["se(explained)"], tw["se(unexplained)"])
) %>% mutate(Arany_pct = 100 * Becsles / y_diff, z = Becsles / SE, p = 2 * pnorm(-abs(z)))

# 2. Jann-féle analitikus delta-módszeres SE HC3 kovarianciamátrixokkal
mA <- lm(cel_valtozo ~ x1 + x2 + x3, filter(df_oax, csop_B == 0)); mB <- lm(cel_valtozo ~ x1 + x2 + x3, filter(df_oax, csop_B == 1))
VA <- vcovHC(mA, "HC3"); VB <- vcovHC(mB, "HC3"); XA <- model.matrix(mA); XB <- model.matrix(mB)
xA <- colMeans(XA); xB <- colMeans(XB); dx <- xA - xB; Vxd <- cov(XA) / nrow(XA) + cov(XB) / nrow(XB); VxB <- cov(XB) / nrow(XB); db <- coef(mA) - coef(mB)
c(
  se_E_hc3 = sqrt(as.numeric(t(coef(mB)) %*% Vxd %*% coef(mB) + t(dx) %*% VB %*% dx + sum(diag(Vxd %*% VB)))),
  se_C_hc3 = sqrt(as.numeric(t(db) %*% VxB %*% db + t(xB) %*% (VA + VB) %*% xB + sum(diag(VxB %*% (VA + VB))))),
  se_I_hc3 = sqrt(as.numeric(t(db) %*% Vxd %*% db + t(dx) %*% (VA + VB) %*% dx + sum(diag(Vxd %*% (VA + VB)))))
)

# 3. Változószintű kétszeres felbontás & vízszintes oszlopdiagram (95% CI)
tw_v <- oax_mod$twofold$variables[[1]]
tibble(Valtozo = rownames(tw_v)[-1], Magyarazott = tw_v[-1, "coef(explained)"], SE_magy = tw_v[-1, "se(explained)"],
       Arany_pct = 100 * Magyarazott / y_diff, Nem_magy = tw_v[-1, "coef(unexplained)"], SE_nem = tw_v[-1, "se(unexplained)"])

tibble(
  Komponens = c("Teljes különbség", "Magyarázott (Q)", "Nem magyarázott (U)", rownames(tw_v)[-1]),
  Becsles   = c(y_diff, tw["coef(explained)"], tw["coef(unexplained)"], tw_v[-1, "coef(explained)"]),
  SE        = c(se_ydiff, tw["se(explained)"], tw["se(unexplained)"], tw_v[-1, "se(explained)"])
) %>% mutate(Komponens = fct_rev(fct_inorder(Komponens))) %>%
  ggplot(aes(x = Becsles, y = Komponens)) +
  geom_col(fill = szin_fo, alpha = 0.85, width = 0.65) +
  geom_errorbar(aes(xmin = Becsles - 1.96 * SE, xmax = Becsles + 1.96 * SE), orientation = "y", width = 0.25, color = szin_szoveg) +
  geom_vline(xintercept = 0, linetype = "dashed", color = szin_taupe) +
  scale_x_continuous(labels = label_number(big.mark = " ", decimal.mark = ",")) +
  labs(title = "Oaxaca–Blinder dekompozíció (95%-os CI)", x = "Különbség / komponens", y = NULL)
ggsave("output/02_oaxaca_blinder.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
