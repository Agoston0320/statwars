# ==============================================================================
# 04_panel_causal_inequality/01_panel_fe_did_eventstudy.R
# KSH STAT WARS UNI 2026 - Panel Two-Way Fixed Effects, DiD & Event Study
# ==============================================================================
# Mikor használd? Ha ugyanazokat az egységeket (megye/járás/cég/ország) több
#   éven vagy negyedéven át látod!
#   1) Two-Way FE (fixest): kiszűri az állandó térségi eltéréseket ÉS a közös
#      makrosokkokat, klaszterezett standard hibával.
#   2) Difference-in-Differences (DiD) & Dinamikus Event Study: ha volt egy
#      esemény/támogatás/válság (kezelt vs. kontroll), bizonyítja a párhuzamos
#      trendeket (t < 0) és a sokk időbeli lefutását (t >= 0)!
# Mit ad ki? abrak/panel_fe_osszehasonlitas.png, abrak/did_event_study.png
# Csomagigény: fixest, dplyr, ggplot2, broom
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("fixest", "dplyr", "ggplot2", "broom"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO   <- TRUE
ID_COL     <- "megye"
TIME_COL   <- "ev"
Y_VAR      <- "beruhazas"
X_VARS     <- c("szakkepzett_pct", "kamat_kitettseg")
TREAT_COL  <- "kezelt"       # 0/1: kapott-e beavatkozást / sokkot az egység
POST_COL   <- "utana"        # 0/1: esemény utáni időszak-e
REL_COL    <- "rel_ido"      # Eseményhez viszonyított idő (-3, -2, -1, 0, 1, 2...)
REF_PERIOD <- -1             # Referencia év az Event Studyban (ált. -1)
SAVE_DIR   <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  megyek <- paste0("Megye_", 1:20)
  evek   <- 2016:2024
  panel_df <- expand.grid(megye = megyek, ev = evek, stringsAsFactors = FALSE) %>%
    dplyr::arrange(megye, ev) %>%
    dplyr::mutate(
      id_num          = as.numeric(factor(megye)),
      unit_fe         = rep(rnorm(20, 40, 12), each = length(evek)),
      year_fe         = rep(c(-4, -2, 0, 2, -6, -1, 3, 5, 6), times = 20),
      kezelt          = ifelse(id_num <= 8, 1L, 0L),
      utana           = ifelse(ev >= 2021, 1L, 0L),
      rel_ido         = ev - 2021L,
      szakkepzett_pct = 20 + 0.3 * unit_fe + rnorm(dplyr::n(), 0, 2.5),
      kamat_kitettseg = runif(dplyr::n(), 10, 40),
      # Valódi dinamikus kezelési hatás t >= 0-tól (+6, +9, +11, +10)
      true_te = ifelse(kezelt == 1 & rel_ido >= 0, c(6, 9, 11, 10)[pmax(1L, pmin(rel_ido + 1L, 4L))], 0),
      beruhazas = 50 + unit_fe + year_fe + 1.4 * szakkepzett_pct - 0.35 * kamat_kitettseg +
        true_te + rnorm(dplyr::n(), 0, 2.2)
    )
} else {
  panel_df <- df
}

# === 1. POOLED OLS vs. EGYÉNI FE vs. TWO-WAY FE ===============================
f_pool <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + ")))
f_fe1  <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + "), "|", ID_COL))
f_twfe <- stats::as.formula(paste(Y_VAR, "~", paste(X_VARS, collapse = " + "), "|", ID_COL, "+", TIME_COL))
cl_fml <- stats::as.formula(paste("~", ID_COL))

m_pool <- fixest::feols(f_pool, data = panel_df, cluster = cl_fml)
m_fe1  <- fixest::feols(f_fe1,  data = panel_df, cluster = cl_fml)
m_twfe <- fixest::feols(f_twfe, data = panel_df, cluster = cl_fml)

cat("\n=== 1. PANEL MODELLEK ÖSSZEHASONLÍTÁSA (KLASZTEREZETT SE) ===\n")
print(fixest::etable(m_pool, m_fe1, m_twfe, headers = c("Pooled OLS", "Egys\u00e9g FE", "Two-Way FE")))

# Modell összehasonlító ábra
extract_fe <- function(mod, label) {
  tb <- broom::tidy(mod, conf.int = TRUE)
  tb$modell <- label
  tb %>% dplyr::filter(term %in% X_VARS)
}
fe_cmp <- dplyr::bind_rows(
  extract_fe(m_pool, "1. Pooled OLS"),
  extract_fe(m_fe1,  "2. Egys\u00e9g Fix Hat\u00e1s"),
  extract_fe(m_twfe, "3. Two-Way FE (Egys\u00e9g + Id\u0151)")
)

p_fe <- ggplot(fe_cmp, aes(x = estimate, y = term, color = modell)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"]) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                orientation = "y", width = 0.22, position = position_dodge(width = 0.5), linewidth = 0.9) +
  geom_point(position = position_dodge(width = 0.5), size = 3.2) +
  scale_color_sw(name = "Panel specifik\u00e1ci\u00f3") +
  theme_statwars(base_size = 13) +
  labs(
    title = "Panel becsl\u00e9s: Kihagyott v\u00e1ltoz\u00f3 torz\u00edt\u00e1s kisz\u0171r\u00e9se Fix Hat\u00e1sokkal",
    subtitle = "Pooled OLS vs. Two-Way Fixed Effects (egys\u00e9g szinten klaszterezett 95% CI)",
    x = "Becs\u00fclt parci\u00e1lis hat\u00e1s", y = NULL
  )
save_plot(p_fe, "panel_fe_osszehasonlitas.png", layout = "wide", dir = SAVE_DIR)

# === 2. DIFFERENCE-IN-DIFFERENCES (DiD) & DINAMIKUS EVENT STUDY ===============
if (all(c(TREAT_COL, POST_COL, REL_COL) %in% names(panel_df))) {
  did_rhs <- paste(c(sprintf("i(%s, %s, ref = 0)", POST_COL, TREAT_COL), X_VARS), collapse = " + ")
  f_did <- stats::as.formula(paste(Y_VAR, "~", did_rhs, "|", ID_COL, "+", TIME_COL))
  m_did <- fixest::feols(f_did, data = panel_df, cluster = cl_fml)

  cat("\n=== 2. DIFFERENCE-IN-DIFFERENCES (DiD) ÁTLAGOS KEZELÉSI HATÁS ===\n")
  print(summary(m_did))

  es_rhs <- paste(c(sprintf("i(%s, %s, ref = %d)", REL_COL, TREAT_COL, REF_PERIOD), X_VARS), collapse = " + ")
  f_es <- stats::as.formula(paste(Y_VAR, "~", es_rhs, "|", ID_COL, "+", TIME_COL))
  m_es <- fixest::feols(f_es, data = panel_df, cluster = cl_fml)

  es_tidy <- broom::tidy(m_es, conf.int = TRUE) %>%
    dplyr::filter(grepl(paste0("^", REL_COL, "::"), term)) %>%
    dplyr::mutate(rel_t = as.integer(gsub(paste0("^", REL_COL, "::(-?[0-9]+):.*$"), "\\1", term))) %>%
    dplyr::select(rel_t, estimate, std.error, conf.low, conf.high, p.value) %>%
    dplyr::bind_rows(data.frame(rel_t = REF_PERIOD, estimate = 0, std.error = 0,
                                conf.low = 0, conf.high = 0, p.value = 1)) %>%
    dplyr::arrange(rel_t)

  cat("\n=== 3. EVENT STUDY EGYÜTTHATÓK (t < 0 = PARALLEL TRENDS TESZT!) ===\n")
  print(es_tidy %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3))))

  p_es <- ggplot(es_tidy, aes(x = rel_t, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "solid", color = SW_COLORS["ink"], linewidth = 0.5) +
    geom_vline(xintercept = REF_PERIOD + 0.5, linetype = "dashed", color = SW_COLORS["terracotta"], linewidth = 0.9) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.22, color = SW_COLORS["navy"], linewidth = 0.9) +
    geom_line(color = SW_COLORS["navy"], linewidth = 0.8, alpha = 0.6) +
    geom_point(size = 3.3, color = ifelse(es_tidy$rel_t == REF_PERIOD, SW_COLORS["bronze"], SW_COLORS["navy"])) +
    scale_x_continuous(breaks = sort(unique(es_tidy$rel_t))) +
    theme_statwars(base_size = 13) +
    labs(
      title = "Dinamikus Event Study: Beavatkoz\u00e1s el\u0151tti (Parallel Trends) \u00e9s ut\u00e1ni hat\u00e1s",
      subtitle = sprintf("Referencia id\u0151szak: t = %d | t < 0 k\u00f6zel 0 -> p\u00e1rhuzamos trendek teljes\u00fclnek", REF_PERIOD),
      x = "Esem\u00e9nyhez viszony\u00edtott id\u0151szak (t = 0 a beavatkoz\u00e1s kezdete)",
      y = paste("Becs\u00fclt hat\u00e1s (", Y_VAR, ", 95% CI)", sep = "")
    )
  save_plot(p_es, "did_event_study.png", layout = "wide", dir = SAVE_DIR)
}
