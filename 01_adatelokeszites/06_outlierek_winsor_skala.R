# Outlierek (IQR 1.5/3.0, MAD 3.5), winsorizálás (1%/5%, 1-oldali), trimmelés, log1p, Min-Max, Z-score és binning

library(tidyverse)
source("00_setup/00_stilus.R")

q1  <- quantile(df$valtozonev, 0.25, na.rm = TRUE)
q3  <- quantile(df$valtozonev, 0.75, na.rm = TRUE)
iqr_val <- q3 - q1
med_val <- median(df$valtozonev, na.rm = TRUE)
mad_nyers <- median(abs(df$valtozonev - med_val), na.rm = TRUE)
mad_korr  <- 1.4826 * mad_nyers # skálázott MAD (= stats::mad())

p01 <- quantile(df$valtozonev, probs = c(0.01, 0.99), na.rm = TRUE)
p05 <- quantile(df$valtozonev, probs = c(0.05, 0.95), na.rm = TRUE)

# Kiugrók azonosítása, winsorizálás és helyes sorrendű skálázás (Min-Max a winsorizáltra!)
df <- df %>%
  mutate(
    outlier_iqr_enyhe  = valtozonev < (q1 - 1.5 * iqr_val) | valtozonev > (q3 + 1.5 * iqr_val),
    outlier_iqr_extrem = valtozonev < (q1 - 3.0 * iqr_val) | valtozonev > (q3 + 3.0 * iqr_val),
    valtozonev_z_rob   = if (mad_korr > 0) (valtozonev - med_val) / mad_korr else NA_real_,
    outlier_mad        = abs(valtozonev_z_rob) > 3.5, # Iglewicz-Hoaglin küszöb
    valtozonev_win     = case_when(valtozonev < p01[1] ~ p01[1], valtozonev > p01[2] ~ p01[2], .default = valtozonev),
    valtozonev_win5    = case_when(valtozonev < p05[1] ~ p05[1], valtozonev > p05[2] ~ p05[2], .default = valtozonev),
    valtozonev_win_f1  = pmin(valtozonev, p01[2]), # 1%-os egyoldali felső winsorizálás
    valtozonev_log1p   = if_else(valtozonev >= 0, log1p(valtozonev), NA_real_), # CSAK x >= 0-ra!
    valtozonev_z       = as.numeric(scale(valtozonev)),
    valtozonev_minmax  = {
      rng <- range(valtozonev_win, na.rm = TRUE)
      if (diff(rng) > 0) (valtozonev_win - rng[1]) / diff(rng) else NA_real_
    },
    valtozonev_kvint   = ntile(valtozonev, 5)
  )

# Trimmelés (csonkolás: szélső 1% és 5% törlése)
df_trim1 <- df %>% filter(between(valtozonev, p01[1], p01[2]))
df_trim5 <- df %>% filter(between(valtozonev, p05[1], p05[2]))

# Diagnosztikai összehasonlító táblázat
sum_sor <- function(x, nev) tibble(
  Valtozat = nev, n = sum(!is.na(x)),
  atlag = formaz_hu(mean(x, na.rm = TRUE)), sd = formaz_hu(sd(x, na.rm = TRUE)),
  median = formaz_hu(median(x, na.rm = TRUE)), iqr = formaz_hu(IQR(x, na.rm = TRUE)),
  min = formaz_hu(min(x, na.rm = TRUE)), max = formaz_hu(max(x, na.rm = TRUE))
)
bind_rows(
  sum_sor(df$valtozonev, "Nyers"), sum_sor(df$valtozonev_win, "Winsor 1%"),
  sum_sor(df$valtozonev_win5, "Winsor 5%"), sum_sor(df_trim5$valtozonev, "Trimmelt 5%")
)

# Sűrűség-összehasonlítás (nyers vs. 5% winsorizált és log1p)
bind_rows(
  tibble(ertek = df$valtozonev,       panel = "Nyers vs. Winsor 5%", sor = "Nyers"),
  tibble(ertek = df$valtozonev_win5,  panel = "Nyers vs. Winsor 5%", sor = "Winsor 5%"),
  tibble(ertek = df$valtozonev_log1p, panel = "log1p(x)",            sor = "log1p(x)")
) %>%
  filter(!is.na(ertek)) %>%
  ggplot(aes(x = ertek, color = sor, fill = sor)) +
  geom_density(alpha = 0.25, linewidth = 0.9) +
  facet_wrap(~ panel, scales = "free") +
  scale_color_manual(values = c("Nyers" = szin_taupe, "Winsor 5%" = szin_fo, "log1p(x)" = szin_masodik)) +
  scale_fill_manual(values  = c("Nyers" = szin_taupe, "Winsor 5%" = szin_fo, "log1p(x)" = szin_masodik)) +
  labs(title = "Kiugrók kezelése és eloszlás-összehasonlítás", x = NULL, y = "Sűrűség", color = NULL, fill = NULL)
ggsave("output/06_outlier_suruseg.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
