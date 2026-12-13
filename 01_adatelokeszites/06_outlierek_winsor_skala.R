# Outlierek (IQR/MAD), winsorizálás, log1p, Z-score, min-max és binning

library(tidyverse)

q1 <- quantile(df$valtozonev, 0.25, na.rm = TRUE)
q3 <- quantile(df$valtozonev, 0.75, na.rm = TRUE)
p  <- quantile(df$valtozonev, probs = c(0.01, 0.99), na.rm = TRUE)

df <- df %>%
  mutate(
    outlier_iqr       = valtozonev < (q1 - 1.5 * (q3 - q1)) | valtozonev > (q3 + 1.5 * (q3 - q1)),
    outlier_mad       = abs((valtozonev - median(valtozonev, na.rm = TRUE)) / mad(valtozonev, na.rm = TRUE)) > 3,
    valtozonev_win    = case_when(valtozonev < p[1] ~ p[1], valtozonev > p[2] ~ p[2], .default = valtozonev),
    valtozonev_log1p  = log1p(pmax(0, valtozonev)),
    valtozonev_z      = as.numeric(scale(valtozonev)),
    valtozonev_minmax = (valtozonev - min(valtozonev, na.rm = TRUE)) / (max(valtozonev, na.rm = TRUE) - min(valtozonev, na.rm = TRUE)),
    valtozonev_kvint  = ntile(valtozonev, 5)
  )
