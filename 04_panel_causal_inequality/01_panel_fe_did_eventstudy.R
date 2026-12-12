# ==============================================================================
# 04_panel_causal_inequality/01_panel_fe_did_eventstudy.R - Two-Way FE, DiD & Event Study
# ==============================================================================
library(fixest); library(dplyr); library(ggplot2); library(broom)
source("00_setup/00_theme_helpers.R")

# --- Demo panel adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
evek <- 2016:2024
df <- expand.grid(megye = paste0("Megye_", 1:20), ev = evek) |>
  arrange(megye, ev) |>
  mutate(
    id = as.numeric(factor(megye)),
    u_fe = rep(rnorm(20, 40, 10), each = length(evek)),
    kezelt = ifelse(id <= 8, 1L, 0L),
    utana  = ifelse(ev >= 2021, 1L, 0L),
    rel_ido = ev - 2021L,
    szakkepzett = 20 + 0.3 * u_fe + rnorm(n(), 0, 2.5),
    kamat = runif(n(), 10, 40),
    beruhazas = 50 + u_fe + 1.4 * szakkepzett - 0.35 * kamat +
      ifelse(kezelt == 1 & rel_ido >= 0, 6 + 1.5 * pmin(rel_ido, 2), 0) + rnorm(n(), 0, 2.2)
  )

# 1. Pooled OLS vs. Egység FE vs. Two-Way FE (klaszterezett SE)
m_pool <- feols(beruhazas ~ szakkepzett + kamat, data = df, cluster = ~megye)
m_fe   <- feols(beruhazas ~ szakkepzett + kamat | megye, data = df, cluster = ~megye)
m_twfe <- feols(beruhazas ~ szakkepzett + kamat | megye + ev, data = df, cluster = ~megye)
print(etable(m_pool, m_fe, m_twfe))

# 2. DiD & Dinamikus Event Study (referencia: t = -1)
m_did <- feols(beruhazas ~ i(utana, kezelt, ref = 0) + szakkepzett + kamat | megye + ev, data = df, cluster = ~megye)
print(summary(m_did))

m_es <- feols(beruhazas ~ i(rel_ido, kezelt, ref = -1) + szakkepzett + kamat | megye + ev, data = df, cluster = ~megye)
es_df <- tidy(m_es, conf.int = TRUE) |>
  filter(grepl("^rel_ido::", term)) |>
  mutate(t = as.integer(gsub("rel_ido::(-?\\d+):kezelt", "\\1", term))) |>
  select(t, estimate, conf.low, conf.high) |>
  bind_rows(data.frame(t = -1, estimate = 0, conf.low = 0, conf.high = 0)) |>
  arrange(t)

p_es <- ggplot(es_df, aes(t, estimate)) +
  geom_hline(yintercept = 0, color = SW_COLORS["ink"]) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = SW_COLORS["terracotta"]) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.22, color = SW_COLORS["navy"]) +
  geom_line(color = SW_COLORS["navy"], alpha = 0.6) +
  geom_point(size = 3, color = SW_COLORS["navy"]) +
  scale_x_continuous(breaks = sort(unique(es_df$t))) + theme_statwars(13) +
  labs(title = "Event Study (t < 0: parallel trends | t >= 0: kezelési hatás)", x = "Relatív év (ref = -1)", y = "Hatás (95% CI)")
save_plot(p_es, "did_event_study.png", "wide")
