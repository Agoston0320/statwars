# ==============================================================================
# 04_okonometria/02_regresszio_diagnosztika.R - SE-k, tesztek, VIF, RESET, JB, BH, Shapley
# ==============================================================================
library(tidyverse); library(car); library(lmtest); library(sandwich); library(boot)

# --- Demo adat (döntőben cseréld a saját df-re!) ---
set.seed(2026)
n <- 120
df <- tibble(klaszter = rep(1:20, each = 6), x1 = rnorm(n, 20, 5), x2 = rnorm(n, 50, 12), x3 = rnorm(n, 10, 3)) |>
  mutate(y = 10 + 1.4 * x1 + 0.3 * x2 + 0.05 * x3 + rnorm(n, 0, 1 + 0.2 * x1))

m <- lm(y ~ x1 + x2 + x3, data = df)

# 1. Standard hibák 4 típusa: homoszkedasztikus, HC3, klaszterezett, nemparaméteres bootstrap
se_homo <- sqrt(diag(vcov(m)))
se_hc3  <- sqrt(diag(vcovHC(m, type = "HC3")))
se_cl   <- sqrt(diag(vcovCL(m, cluster = ~klaszter)))
se_boot <- apply(boot(df, \(d, i) coef(lm(y ~ x1 + x2 + x3, d[i, ])), R = 300)$t, 2, sd)
print(round(cbind(Beta = coef(m), SE_Homo = se_homo, SE_HC3 = se_hc3, SE_Cluster = se_cl, SE_Boot = se_boot), 3))

# 2. Globális F-próba, Wald-teszt (HC3), többszörös tesztelés korrekció
print(summary(m)$fstatistic)
print(linearHypothesis(m, c("x2 = 0", "x3 = 0"), vcov = vcovHC(m, "HC3")))
p_nyers <- coeftest(m, vcov. = vcovHC(m, "HC3"))[-1, 4]
print(round(rbind(Nyers = p_nyers, Bonferroni = p.adjust(p_nyers, "bonferroni"), BH_FDR = p.adjust(p_nyers, "BH")), 4))

# 3. Diagnosztika: VIF, Breusch-Pagan, DW, BG, RESET, Jarque-Bera, Shapiro
cat("\nVIF:"); print(round(vif(m), 2))
r <- resid(m); nr <- length(r)
skew <- mean(((r - mean(r)) / sd(r))^3); kurt <- mean(((r - mean(r)) / sd(r))^4)
jb_p <- 1 - pchisq((nr / 6) * (skew^2 + ((kurt - 3)^2) / 4), df = 2)

cat(sprintf("BP p=%.4f | DW p=%.4f | BG p=%.4f | RESET p=%.4f | Shapiro p=%.4f | Jarque-Bera p=%.4f\n",
            bptest(m)$p.value, dwtest(m)$p.value, bgtest(m, order = 2)$p.value,
            resettest(m)$p.value, shapiro.test(r)$p.value, jb_p))

# 4. Shapley-Owen R2 felbontás (purrr::map_dbl)
xs <- c("x1", "x2", "x3"); p <- length(xs)
r2 <- \(s) if (length(s) == 0) 0 else summary(lm(reformulate(s, "y"), df))$r.squared
shap <- map_dbl(xs, \(v) sum(map_dbl(0:(p - 1), \(k) {
  w <- factorial(k) * factorial(p - k - 1) / factorial(p)
  subs <- if (k == 0) list(character(0)) else combn(setdiff(xs, v), k, simplify = FALSE)
  sum(map_dbl(subs, \(s) w * (r2(c(s, v)) - r2(s))))
}))) |> set_names(xs)
cat("Shapley R2 (%):", round(100 * shap / sum(shap), 1), "\n")
