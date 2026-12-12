# ==============================================================================
# 03_timeseries/03_ts_var_granger_irf.R
# KSH STAT WARS UNI 2026 - Keresztkorreláció, Granger-okság & IRF (VAR / Jordà LP)
# ==============================================================================
# Mikor használd? Ha két vagy több makró/piaci idősor (pl. energiaár -> infláció,
#   kamat -> beruházás, bérek -> fogyasztás) időbeli átgyűrűzését vizsgálod!
#   Megnézi: ki vezet kit (CCF & Granger-okság), és +1 egységnyi sokk hány
#   hónapig/negyedévig hat a másik változóra (Impulzus-válasz függvény - IRF).
#   Tartalmazza a Jordà Local Projections IRF-et is (alap-R + sandwich SE)!
# Mit ad ki? abrak/ts_ccf_vezetes.png, abrak/ts_irf_atgyuruzes.png
# Csomagigény: dplyr, ggplot2, lmtest, sandwich; opcionális: vars
# ==============================================================================

source("00_setup/00_packages.R")
ensure_packages(c("dplyr", "ggplot2", "lmtest", "sandwich"), install_missing = FALSE)
source("00_setup/00_theme_helpers.R")

# === 0. PARAMÉTEREK (DÖNTŐBEN CSAK EZT ÍRD ÁT!) ===============================
RUN_DEMO  <- TRUE
DATE_COL  <- "datum"
SHOCK_VAR <- "d_energia"     # A sokk forrása (ok) - stacionárius / differenciázott sor!
RESP_VAR  <- "d_inflacio"    # A válaszoló változó (hatás)
MAX_LAG   <- 4               # Késleltetések száma Grangerhez / VAR-hoz
HORIZON   <- 10              # IRF horizont (hány időszakra előre nézzük a hatást)
SAVE_DIR  <- "abrak"
# ==============================================================================

if (isTRUE(RUN_DEMO)) {
  set.seed(2026)
  T_len <- 90
  dates <- seq.Date(as.Date("2018-01-01"), by = "month", length.out = T_len)
  e_sokk <- rnorm(T_len, 0, 1.5)
  e_inf  <- rnorm(T_len, 0, 0.5)
  d_energia  <- numeric(T_len)
  d_inflacio <- numeric(T_len)
  for (t in 3:T_len) {
    d_energia[t]  <- 0.45 * d_energia[t - 1] + e_sokk[t]
    # Az energiaár 1-2 hónap késleltetéssel gyűrűzik át az inflációba!
    d_inflacio[t] <- 0.35 * d_inflacio[t - 1] + 0.42 * d_energia[t - 1] + 0.25 * d_energia[t - 2] + e_inf[t]
  }
  df <- data.frame(datum = dates, d_energia = d_energia, d_inflacio = d_inflacio)
}

df <- df %>% dplyr::arrange(.data[[DATE_COL]])
x_s <- df[[SHOCK_VAR]]
y_r <- df[[RESP_VAR]]

# === 1. KERESZTKORRELÁCIÓ (CCF: KI VEZET KIT?) ================================
ccf_obj <- stats::ccf(x_s, y_r, lag.max = 8, plot = FALSE, na.action = stats::na.pass)
ccf_df <- data.frame(
  lag = as.numeric(ccf_obj$lag),
  acf = as.numeric(ccf_obj$acf)
)
ci_bound <- 1.96 / sqrt(sum(stats::complete.cases(x_s, y_r)))

p_ccf <- ggplot(ccf_df, aes(x = lag, y = acf)) +
  geom_hline(yintercept = c(-ci_bound, ci_bound), linetype = "dashed", color = SW_COLORS["terracotta"]) +
  geom_hline(yintercept = 0, color = SW_COLORS["ink"], linewidth = 0.5) +
  geom_segment(aes(xend = lag, yend = 0), color = SW_COLORS["navy"], linewidth = 1.2) +
  geom_point(color = SW_COLORS["navy"], size = 2.8) +
  theme_statwars(base_size = 13) +
  labs(
    title = sprintf("Keresztkorrel\u00e1ci\u00f3 (CCF): %s vs. %s", SHOCK_VAR, RESP_VAR),
    subtitle = "Negat\u00edv lag = a sokkv\u00e1ltoz\u00f3 id\u0151ben megel\u0151zi (vezeti) a v\u00e1laszv\u00e1ltoz\u00f3t",
    x = "K\u00e9sleltet\u00e9s (lag)", y = "Korrel\u00e1ci\u00f3 (r)"
  )
save_plot(p_ccf, "ts_ccf_vezetes.png", layout = "half", dir = SAVE_DIR)

# === 2. GRANGER-OKSÁG TESZTEK (KÉTIRÁNYÚ) =====================================
cat("\n=== 1. GRANGER-OKSÁG TESZT (LAG =", MAX_LAG, ") ===\n")
g_xy <- lmtest::grangertest(y_r ~ x_s, order = MAX_LAG)
g_yx <- lmtest::grangertest(x_s ~ y_r, order = MAX_LAG)
cat(sprintf("H0: %s NEM Granger-oka %s-nak -> F = %.2f, p = %.4g\n",
            SHOCK_VAR, RESP_VAR, g_xy$F[2], g_xy$`Pr(>F)`[2]))
cat(sprintf("H0: %s NEM Granger-oka %s-nak -> F = %.2f, p = %.4g\n",
            RESP_VAR, SHOCK_VAR, g_yx$F[2], g_yx$`Pr(>F)`[2]))

# === 3. IMPULZUS-VÁLASZ FÜGGVÉNY (IRF: VAR VAGY JORDÀ LOCAL PROJECTIONS) ======
# Jordà (2005) Local Projections IRF: tiszta, robusztus és nem igényel vars csomagot!
lp_irf <- function(df, shock_col, resp_col, lags = 2, horizon = 10) {
  n <- nrow(df)
  res <- vector("list", horizon + 1)
  for (h in 0:horizon) {
    # Célváltozó: y_{t+h}
    y_lead <- c(df[[resp_col]][(1 + h):n], rep(NA, h))
    reg_df <- data.frame(y_target = y_lead, shock_0 = df[[shock_col]])
    for (L in seq_len(lags)) {
      reg_df[[paste0("y_lag", L)]] <- dplyr::lag(df[[resp_col]], L)
      reg_df[[paste0("x_lag", L)]] <- dplyr::lag(df[[shock_col]], L)
    }
    reg_df <- reg_df[stats::complete.cases(reg_df), ]
    mod <- stats::lm(y_target ~ ., data = reg_df)
    vc <- sandwich::NeweyWest(mod, lag = max(1, h), prewhite = FALSE)
    est <- stats::coef(mod)["shock_0"]
    se  <- sqrt(vc["shock_0", "shock_0"])
    res[[h + 1]] <- data.frame(
      horizont = h,
      valasz   = as.numeric(est),
      lo90     = as.numeric(est - 1.645 * se),
      hi90     = as.numeric(est + 1.645 * se)
    )
  }
  dplyr::bind_rows(res)
}

if (requireNamespace("vars", quietly = TRUE)) {
  cat("\n=== 2. VAR & ORTOGONALIZÁLT IRF (vars csomag) ===\n")
  var_df <- df %>% dplyr::select(dplyr::all_of(c(SHOCK_VAR, RESP_VAR))) %>% stats::na.omit()
  sel <- vars::VARselect(var_df, lag.max = min(6, floor(nrow(var_df) / 5)), type = "const")
  p_opt <- max(1L, as.integer(sel$selection["AIC(n)"]))
  m_var <- vars::VAR(var_df, p = p_opt, type = "const")
  irf_obj <- vars::irf(m_var, impulse = SHOCK_VAR, response = RESP_VAR, n.ahead = HORIZON, boot = TRUE, ci = 0.90)
  irf_df <- data.frame(
    horizont = 0:HORIZON,
    valasz   = as.numeric(irf_obj$irf[[1]]),
    lo90     = as.numeric(irf_obj$Lower[[1]]),
    hi90     = as.numeric(irf_obj$Upper[[1]])
  )
  irf_method <- sprintf("VAR(%d) ortogonaliz\u00e1lt IRF", p_opt)
} else {
  cat("\n=== 2. JORD\u00c0 LOCAL PROJECTIONS IRF (Newey-West HAC SE) ===\n")
  irf_df <- lp_irf(df, SHOCK_VAR, RESP_VAR, lags = MAX_LAG, horizon = HORIZON)
  irf_method <- sprintf("Jord\u00e0 Local Projections (%d lag, Newey-West SE)", MAX_LAG)
}

print(irf_df %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3))))

p_irf <- ggplot(irf_df, aes(x = horizont, y = valasz)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = SW_COLORS["taupe"], linewidth = 0.8) +
  geom_ribbon(aes(ymin = lo90, ymax = hi90), fill = SW_COLORS["terracotta"], alpha = 0.22) +
  geom_line(color = SW_COLORS["terracotta"], linewidth = 1.3) +
  geom_point(color = SW_COLORS["terracotta"], size = 2.8) +
  scale_x_continuous(breaks = 0:HORIZON) +
  theme_statwars(base_size = 13) +
  labs(
    title = sprintf("Impulzus-v\u00e1lasz (IRF): +1 egys\u00e9g %s sokk hat\u00e1sa (%s)", SHOCK_VAR, RESP_VAR),
    subtitle = sprintf("M\u00f3dszer: %s | 90%%-os konfidencias\u00e1v", irf_method),
    x = "Eltelt id\u0151szakok sz\u00e1ma a sokk ut\u00e1n (h)",
    y = paste("Dinamikus v\u00e1lasz:", RESP_VAR)
  )
save_plot(p_irf, "ts_irf_atgyuruzes.png", layout = "wide", dir = SAVE_DIR)
