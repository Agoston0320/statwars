# ==============================================================================
# 01_eda_clean/03_feature_engineering.R - Mutatók, növekedés, deflálás, skálázás
# ==============================================================================
library(dplyr)

# Segédfüggvények
minmax_100 <- function(x) 1 + 99 * (x - min(x, na.rm = TRUE)) / diff(range(x, na.rm = TRUE))
winsorize  <- function(x, p = c(0.01, 0.99)) { q <- quantile(x, p, na.rm = TRUE); pmin(pmax(x, q[1]), q[2]) }
calc_cagr  <- function(start_v, end_v, n_ev) ((end_v / start_v)^(1 / n_ev) - 1) * 100

# --- Demo panel adat (döntőben cseréld a saját df-re!) ---
df <- expand.grid(
  megye = c("Budapest", "Győr-Moson-Sopron", "Borsod-Abaúj-Zemplén"),
  ev = 2020:2024
) |>
  arrange(megye, ev) |>
  mutate(
    nominal_ber = c(520, 570, 635, 710, 790, 430, 470, 520, 580, 645, 330, 355, 390, 430, 470),
    cpi_2020_100 = rep(c(100, 105.1, 120.3, 141.5, 146.7), 3)
  )

df <- df |>
  group_by(megye) |>
  arrange(ev) |>
  mutate(
    real_ber    = nominal_ber * (100 / cpi_2020_100),        # Reálérték (2020-as árakon)
    yoy_pct     = (real_ber / lag(real_ber, 1) - 1) * 100,   # Éves változás (%)
    index_100   = (real_ber / first(real_ber)) * 100         # Bázis = 100 index
  ) |>
  ungroup() |>
  mutate(
    ber_pont_100 = minmax_100(real_ber),
    ber_kvartilis = ntile(real_ber, 4)
  )

print(df)
cat("Budapest nominális CAGR (2020-2024):", round(calc_cagr(520, 790, 4), 2), "%/év\n")
