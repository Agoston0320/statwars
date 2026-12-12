# ==============================================================================
# 04_okonometria/01_mindenes.R - PCA, Oaxaca-Blinder, szplájn, LOWESS, bin, MC, winsor
# ==============================================================================
library(tidyverse); library(oaxaca)

# --- 1. Látens változók: PCA & Z-score standardizálás ---
df_cc <- df |> drop_na(x1, x2, x3, x4)
pca   <- df_cc |> select(x1, x2, x3, x4) |> scale() |> prcomp()
summary(pca); pca$rotation                    # sajátértékek & faktor-töltések
df_cc <- df_cc |> mutate(index_pc1 = pca$x[, 1])

# --- 2. Oaxaca-Blinder dekompozíció (csoportkülönbség -> adott vs. strukturális) ---
oax <- oaxaca(y ~ x1 + x2 + x3 | csoport_01, data = df)
plot(oax)

# --- 3. Szakaszonként lineáris szplájn & LOWESS ---
m_spline <- lm(y ~ x1 + I(pmax(0, x1 - kuszob)), data = df)
m_lowess <- loess(y ~ x1, data = df, span = 0.75)
ggplot(df, aes(x1, y)) + geom_point() + geom_smooth(method = "loess")

# --- 4. Kategorizált bin-átlagok (case_when) ---
df |>
  mutate(bin = case_when(x1 < 10 ~ "1. Alacsony", x1 < 25 ~ "2. Közepes", TRUE ~ "3. Magas")) |>
  summarise(n = n(), y_atlag = mean(y, na.rm = TRUE), .by = bin)

# --- 5. Monte Carlo szimuláció & Winsorizálás ---
szimulacio <- map_dbl(1:1000, ~ mean(sample(df$y, size = 30, replace = TRUE)))
quantile(szimulacio, c(0.025, 0.975))

q <- quantile(df$y, c(0.01, 0.99), na.rm = TRUE)
df <- df |> mutate(y_win = pmin(pmax(y, q[1]), q[2]))
