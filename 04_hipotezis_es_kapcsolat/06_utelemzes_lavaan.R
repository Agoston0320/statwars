# Útelemzés és mediáció (lavaan bootstrap)

library(tidyverse)
library(lavaan)

ut <- "
  mediator_valtozo ~ a * x_valtozo
  cel_valtozo      ~ b * mediator_valtozo + c * x_valtozo
  kozvetett        := a * b
  teljes           := c + (a * b)
"

set.seed(123)
summary(sem(ut, data = df, se = "bootstrap", bootstrap = 500), standardized = TRUE, rsquare = TRUE)
