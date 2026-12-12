# ==============================================================================
# 02_cross_section_spatial/01_ols_diagnostics_robust.R - OLS, diagnosztika & 3-modell robusztusság
# ==============================================================================
library(dplyr); library(ggplot2); library(ggrepel)
library(car); library(lmtest); library(sandwich); library(MASS); library(broom)
source("00_setup/00_theme_helpers.R")

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 120
df <- data.frame(
  jaras = c("Budapest_aggl", paste0("Járás_", 2:n)),
  diploma = c(48, rnorm(n - 1, 20, 6)),
  vallalkozas = rnorm(n, 65, 18),
  tavolsag_bp = runif(n, 15, 260)
) |> mutate(fejlettseg = 25 + 1.15 * diploma + 0.22 * vallalkozas - 0.045 * tavolsag_bp +
              rnorm(n, 0, 5.5) + ifelse(jaras == "Budapest_aggl", 18, 0))

# 1. Alap OLS + HC3 robusztus standard hibák
m_ols <- lm(fejlettseg ~ diploma + vallalkozas + tavolsag_bp, data = df)
print(coeftest(m_ols, vcov. = vcovHC(m_ols, type = "HC3")))

# 2. Diagnosztika: VIF, Breusch-Pagan, Ramsey RESET, Shapiro-Wilk
cat("\nVIF:\n"); print(round(vif(m_ols), 2))
cat(sprintf("BP p = %.4f | RESET p = %.4f | Shapiro p = %.4f\n",
            bptest(m_ols)$p.value, resettest(m_ols)$p.value, shapiro.test(resid(m_ols))$p.value))

# 3. Robusztusság: 1) Teljes minta (HC3), 2) Cook-outlierek nélkül, 3) Robusztus RLM
df_clean <- filter(df, cooks.distance(m_ols) <= 4 / nrow(df))
m_no_out <- lm(fejlettseg ~ diploma + vallalkozas + tavolsag_bp, data = df_clean)
m_rlm    <- rlm(fejlettseg ~ diploma + vallalkozas + tavolsag_bp, data = df)

get_ci <- function(m, nev, hc3 = TRUE) {
  vc <- if (hc3) vcovHC(m, type = "HC3") else vcov(m)
  tidy(coeftest(m, vcov. = vc), conf.int = TRUE) |>
    filter(term != "(Intercept)") |> mutate(modell = nev)
}
forest_df <- bind_rows(
  get_ci(m_ols, "1. Teljes (OLS HC3)"),
  get_ci(m_no_out, "2. Outlier nélkül (HC3)"),
  get_ci(m_rlm, "3. Robusztus RLM", hc3 = FALSE)
)

p_for <- ggplot(forest_df, aes(estimate, term, color = modell)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), orientation = "y",
                width = 0.22, position = position_dodge(0.5), linewidth = 0.9) +
  geom_point(position = position_dodge(0.5), size = 3) +
  scale_color_sw(name = "Modell") + theme_statwars(13) +
  labs(title = "Robusztusság: Együtthatók stabilitása (95% CI)", x = "Hatás", y = NULL)
save_plot(p_for, "ols_forest_robusztus.png", "wide")

# 4. Túl- és alulteljesítők (tényleges vs. becsült)
df$fitted <- fitted(m_ols); df$resid <- resid(m_ols)
cimkek <- bind_rows(slice_max(df, resid, n = 4), slice_min(df, resid, n = 4))

p_res <- ggplot(df, aes(fitted, fejlettseg)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_point(aes(color = resid), size = 2.8) +
  scale_color_gradient2(low = SW_COLORS["terracotta"], mid = SW_COLORS["neutral"], high = SW_COLORS["navy"], midpoint = 0) +
  geom_text_repel(data = cimkek, aes(label = jaras), size = 3.5, fontface = "bold") +
  theme_statwars(13) +
  labs(title = "Tényleges vs. becsült fejlettség", x = "Becsült", y = "Tényleges")
save_plot(p_res, "ols_reziduum_tulteljesitok.png", "half")
