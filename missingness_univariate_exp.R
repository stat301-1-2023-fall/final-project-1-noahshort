total <- read_csv("data/FINAL_total_data.csv")
per_game <- read_csv("data/FINAL_pg_data.csv")


library(tidyverse)
library(naniar)
library(knitr)
missingness <- kable(miss_var_summary(total))
miss_var_summary(per_game)


writeLines(as.character(missingness), "missingness.html")
