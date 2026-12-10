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
  "2024-05-27"  #had to update date for groundhog
)
cces <- readRDS("replication-assignment/data/clean/part-3-cces.rds")


amodel <- feols(
  c(vote, registered) ~ black_full_shelby_pres + black_full_shelby_mid + black_partial_shelby_pres + black_partial_shelby_mid + gender + age + age_sq |
    race_state + race_year + state_year,
  cluster = ~ state,
  weights = ~ weight_cumulative,
  data = cces3
)


#KAIT'S MODEL USING UNION MEMBERSHIP
kmodel <- feols(
  c(vote, registered) ~ black_full_shelby_pres + black_full_shelby_mid + black_partial_shelby_pres + black_partial_shelby_mid + gender + age + age_sq + union |
    race_state + race_year + state_year,
  cluster = ~ state,
  weights = ~ weight_cumulative,
  data = cces3
)

fixest::etable(
  amodel[lhs = "vote"],
  kmodel[lhs = "vote"],
 
  
  headers = c("Author's Model", "Kait's Model"),
  title = "Replication Table: Model Comparison",
  label = "tab:replication",
  
  dict = c(
    vote = "Turnout",
    black_full_shelby_pres =
      "Black $\\times$ fully covered $\\times$ \\textit{Shelby} $\\times$ presidential",
    black_full_shelby_mid =
      "Black $\\times$ fully covered $\\times$ \\textit{Shelby} $\\times$ midterm",
    black_partial_shelby_pres =
      "Black $\\times$ partially covered $\\times$ \\textit{Shelby} $\\times$ presidential",
    black_partial_shelby_mid =
      "Black $\\times$ partially covered $\\times$ \\textit{Shelby} $\\times$ midterm",
    race_state = "Race $\\times$ state",
    race_year = "Race $\\times$ year",
    state_year = "State $\\times$ year"
  ),
  
  drop = c("age", "age_sq", "gender", "union"),
  drop.section = "slopes",
  order = c("fully", "partially"),
  
  extraline = list(
    "-Demographic controls" = c(TRUE, TRUE),
    "-Race $\\times$ state time trends" = c(TRUE, TRUE),
    "-Union membership control" = c(FALSE, TRUE)
  ),
  
  digits = 3,
  digits.stats = 2,
  se.below = TRUE,
  
  signif.code = c(
    "***" = 0.01,
    "**" = 0.05,
    "*" = 0.10
  ),
  
  fitstat = ~ n,
  
  style.tex = fixest::style.tex(
    "aer",
    fixef.title = "\\midrule"
  ),
  
  tex = TRUE,
  replace = TRUE,
  file = "model_comparison.tex"
)
