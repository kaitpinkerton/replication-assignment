#AUTHOR'S MAIN MODEL
library(groundhog)
groundhog.library(
  c(
    "tidyverse",
    "data.table",
    "broom",
    "fixest",
    "cowplot"
  ),
  "2026-10-27"  #had to update date for groundhog
)
cces <- readRDS("replication-assignment/data/clean/part-3-cces.rds")


amodel <- feols(
  c(vote, registered) ~ black_full_shelby_pres + black_full_shelby_mid + black_partial_shelby_pres + black_partial_shelby_mid + gender + age + age_sq |
    race_state + race_year + state_year,
  cluster = ~ state,
  weights = ~ weight_cumulative,
  data = cces
)


#KAIT'S MODEL USING UNION MEMBERSHIP
kmodel <- feols(
  c(vote, registered) ~ black_full_shelby_pres + black_full_shelby_mid + black_partial_shelby_pres + black_partial_shelby_mid + gender + age + age_sq |
    race_state + race_year + state_year + union,
  cluster = ~ state,
  weights = ~ weight_cumulative,
  data = cces
)
