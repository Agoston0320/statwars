# ==============================================================================
# 04_okonometria/04a_oksagi_modellek.R - PSM, IV/2SLS, RDD, DiD, Event Study, Synth
# ==============================================================================
library(dplyr); library(ggplot2); library(AER); library(fixest); library(broom)
source("00_setup/00_theme_helpers.R")

set.seed(2026)

# 1. CIA & Propensity Score Matching (PSM) -> ATT
n <- 300; x <- rnorm(n); treat <- rbinom(n, 1, plogis(0.8 * x))
y <- 10 + 2 * x + 3 * treat + rnorm(n)
ps <- fitted(glm(treat ~ x, family = binomial()))
idx_t <- which(treat == 1); idx_c <- which(treat == 0)
m_c <- sapply(idx_t, function(i) idx_c[which.min(abs(ps[idx_c] - ps[i]))]) # 1:1 nearest match
cat("PSM ATT becslés (CIA mellett):", round(mean(y[idx_t] - y[m_c]), 2), "\n")

# 2. IV / 2SLS (endogén x műszeres becslése z-vel)
z_iv <- rnorm(n); u <- rnorm(n); x_end <- 0.8 * z_iv + 0.7 * u + rnorm(n, 0, 0.5)
y_iv <- 5 + 2.0 * x_end + u
print(coef(ivreg(y_iv ~ x_end | z_iv)))      # vagy: feols(y_iv ~ 1 | 0 | x_end ~ z_iv)

# 3. Regressziós diszkontinuitás (RDD: küszöb c = 0, lokális sáv +/- 1.5)
run_v <- runif(n, -3, 3); D_rdd <- as.integer(run_v >= 0)
y_rdd <- 20 + 2 * run_v + 5 * D_rdd + rnorm(n, 0, 1.5)
m_rdd <- lm(y_rdd ~ D_rdd * run_v, subset = abs(run_v) <= 1.5)
cat("RDD ugrás a küszöbnél:", round(coef(m_rdd)["D_rdd"], 2), "\n")

# 4. DiD & Dinamikus Event Study (Two-Way FE)
p_df <- expand.grid(id = 1:20, ev = 2016:2024) |> arrange(id, ev) |>
  mutate(kezelt = as.integer(id <= 8), utana = as.integer(ev >= 2021), rel = ev - 2021L,
         y = 50 + id + ev - 2016 + ifelse(kezelt == 1 & rel >= 0, 6 + rel, 0) + rnorm(n(), 0, 1.8))
m_did <- feols(y ~ i(utana, kezelt, ref = 0) | id + ev, data = p_df, cluster = ~id)
m_es  <- feols(y ~ i(rel, kezelt, ref = -1) | id + ev, data = p_df, cluster = ~id)
cat("DiD átlagos hatás:", round(coef(m_did), 2), "\n")

es_d <- tidy(m_es, conf.int = TRUE) |>
  mutate(t = as.integer(gsub("rel::(-?\\d+):kezelt", "\\1", term))) |>
  bind_rows(data.frame(t = -1, estimate = 0, conf.low = 0, conf.high = 0))
p_es <- ggplot(es_d, aes(t, estimate)) + geom_hline(yintercept = 0) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = SW_COLORS["terracotta"]) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, color = SW_COLORS["navy"]) +
  geom_point(size = 3, color = SW_COLORS["navy"]) + theme_statwars(13) +
  labs(title = "Event Study (t < 0: parallel trends)", x = "Relatív év", y = "Hatás")
save_plot(p_es, "oksagi_event_study.png", "wide")

# 5. Szintetikus kontroll (optim: nemnegatív, 1-re szummázó donor-súlyok pre-időszakra)
Y_pre <- matrix(c(20, 22, 24, 26, 28,  15, 17, 19, 21, 23,  30, 32, 34, 36, 38), ncol = 3)
y1_pre <- c(22, 24, 26, 28, 30); y1_all <- c(y1_pre, 36, 39, 41)
Y_all  <- rbind(Y_pre, matrix(c(30, 32, 34,  25, 27, 29,  40, 42, 44), nrow = 3, byrow = TRUE))
opt <- optim(rep(0, 3), function(p) { w <- exp(p) / sum(exp(p)); sum((y1_pre - Y_pre %*% w)^2) })
w_synth <- exp(opt$par) / sum(exp(opt$par))
cat("Szintetikus kontroll súlyok:", round(w_synth, 3), "| Post átlagos hatás:", round(mean((y1_all - Y_all %*% w_synth)[6:8]), 2), "\n")
