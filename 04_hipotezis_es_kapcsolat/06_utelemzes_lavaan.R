# Útelemzés és mediáció (lavaan BCa/percentilis bootstrap R = 2000, 3-lépéses OLS, Sobel-teszt & útdiagram)

library(tidyverse)
library(lavaan)
source("00_setup/00_stilus.R")

df_ut <- df %>% select(x_valtozo, mediator_valtozo, cel_valtozo) %>% drop_na()

# 1. Lavaan mediáció (cp = közvetlen hatás c', teljes = c, medialt_arany = a*b / c)
ut <- "
  mediator_valtozo ~ a * x_valtozo
  cel_valtozo      ~ b * mediator_valtozo + cp * x_valtozo
  kozvetett        := a * b
  teljes           := cp + (a * b)
  medialt_arany    := (a * b) / (cp + (a * b))
"
set.seed(123)
fit_ut <- sem(ut, data = df_ut, se = "bootstrap", bootstrap = 2000)
summary(fit_ut, standardized = TRUE, rsquare = TRUE)
parameterEstimates(fit_ut, boot.ci.type = "bca.simple", standardized = TRUE)
parameterEstimates(fit_ut, boot.ci.type = "perc", standardized = TRUE)

# 2. Háromlépéses OLS-felbontás (Y~X, M~X, Y~X+M) és klasszikus Sobel-teszt
m_teljes <- lm(cel_valtozo ~ x_valtozo, data = df_ut)
m_med    <- lm(mediator_valtozo ~ x_valtozo, data = df_ut)
m_kozos  <- lm(cel_valtozo ~ x_valtozo + mediator_valtozo, data = df_ut)
a_hat <- coef(m_med)["x_valtozo"]; se_a <- summary(m_med)$coefficients["x_valtozo", "Std. Error"]
b_hat <- coef(m_kozos)["mediator_valtozo"]; se_b <- summary(m_kozos)$coefficients["mediator_valtozo", "Std. Error"]
se_sobel <- sqrt(b_hat^2 * se_a^2 + a_hat^2 * se_b^2); z_sobel <- (a_hat * b_hat) / se_sobel
c(sobel_se = se_sobel, sobel_z = z_sobel, sobel_p = 2 * pnorm(-abs(z_sobel)))

# 3. Mediációs útdiagram (BCa 95% CI-vel)
pe <- parameterEstimates(fit_ut, boot.ci.type = "bca.simple") %>% filter(label != "")
ggplot() +
  annotate("rect", xmin = c(0.6, 1.6, 2.6), xmax = c(1.4, 2.4, 3.4), ymin = c(0.8, 1.8, 0.8), ymax = c(1.2, 2.2, 1.2), fill = szin_vilagos, color = szin_fo) +
  annotate("text", x = c(1, 2, 3), y = c(1, 2, 1), label = c("X", "M", "Y"), fontface = "bold", color = szin_szoveg) +
  annotate("segment", x = c(1.2, 2.2, 1.4), y = c(1.2, 1.8, 1.0), xend = c(1.8, 2.8, 2.6), yend = c(1.8, 1.2, 1.0), arrow = arrow(length = unit(0.2, "cm")), color = szin_szoveg) +
  annotate("text", x = c(1.35, 2.65, 2.0), y = c(1.6, 1.6, 0.85), label = sprintf(c("a = %.2f", "b = %.2f", "c' = %.2f"), pe$est[match(c("a", "b", "cp"), pe$label)])) +
  labs(title = sprintf("Mediáció | Közvetett (a*b) = %.2f [%.2f; %.2f]", pe$est[pe$label == "kozvetett"], pe$ci.lower[pe$label == "kozvetett"], pe$ci.upper[pe$label == "kozvetett"])) +
  theme_void(base_size = 13) + theme(plot.background = element_rect(fill = szin_hatter, color = NA))
ggsave("output/06_mediacios_utdiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
