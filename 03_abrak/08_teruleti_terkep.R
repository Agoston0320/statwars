# Területi térkép (choropleth sf + ggplot2)

library(tidyverse)
library(sf)
source("00_setup/00_stilus.R")

terkep_sf <- st_read("terkep.geojson") %>% st_make_valid() %>% left_join(df, by = c("terkep_kulcs" = "df_kulcs"))

ggplot(terkep_sf) +
  geom_sf(aes(fill = valtozonev), color = szin_hatter, linewidth = 0.25) +
  scale_fill_gradient(low = "#EDE9E2", high = szin_fo, na.value = "#E2DCD3", labels = label_number(big.mark = " ", decimal.mark = ",")) +
  theme_void(base_size = 13) +
  theme(plot.background = element_rect(fill = szin_hatter, color = NA), text = element_text(color = szin_szoveg), plot.title = element_text(face = "bold"), legend.position = "bottom") +
  labs(title = "Mutató területi eloszlása", subtitle = "Magyarország területei szerint", fill = "Érték")

ggsave("output/08_teruleti_terkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
