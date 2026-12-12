# ==============================================================================
# 02_abrak/02_tablazat_export.R - Táblázatok exportálása Excelbe és képbe
# ==============================================================================
library(tidyverse); library(writexl); library(broom); library(modelsummary)

# Regressziós / összefoglaló tábla Excelbe
dir.create("output", showWarnings = FALSE)
tabla <- tidy(m, conf.int = TRUE)
write_xlsx(list("Eredmenyek" = tabla, "Adatok" = df), "output/eredmenyek.xlsx")

# Publikációs modell-összehasonlító táblázat (.html mindig működik; .docx-hez pandoc/flextable kell)
modelsummary(list("OLS" = m1, "Robusztus" = m2), stars = TRUE, output = "output/modell_tabla.html")
