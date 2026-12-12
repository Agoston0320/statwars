# ==============================================================================
# 02_abrak/02_tablazat_export.R - Táblázatok exportálása Excelbe és képbe
# ==============================================================================
library(tidyverse); library(writexl); library(broom); library(modelsummary)

# Regressziós / összefoglaló tábla Excelbe
dir.create("output", showWarnings = FALSE)
tabla <- tidy(m, conf.int = TRUE)
write_xlsx(list("Eredmenyek" = tabla, "Adatok" = df), "output/eredmenyek.xlsx")

# Publikációs modell-összehasonlító táblázat Word-be (vagy .html / .png ha van webshot2)
modelsummary(list("OLS" = m1, "Robusztus" = m2), stars = TRUE, output = "output/modell_tabla.docx")
