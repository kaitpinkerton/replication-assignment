simpleamodel <- lm(vote ~ black_full_shelby_pres + black_full_shelby_mid + black_partial_shelby_pres + 
     black_partial_shelby_mid + gender + age + age_sq + race_state + race_year + state_year,
     data=cces)

par(mfrow = c(2, 2)); plot(simpleamodel)


#INFLUENTIAL POINTS!!
# Identify the three most influential observations
drop_ids <- names(head(sort(cd, decreasing = TRUE), 3))

# Remove observations by row name
cces_drop <- cces[!rownames(cces) %in% drop_ids, ]

# Reestimate the original model
simpleamodel_drop <- update(simpleamodel, data = cces_drop)

#TO REPORT!
install.packages("modelsummary")
library(modelsummary)

modelsummary(
  list(
    "All observations" = simpleamodel,
    "Without influential observations" = simpleamodel_drop
  ),
  estimate = "{estimate} ({std.error})",
  statistic = NULL,
  vcov = "HC3",
  fmt = 4,
  coef_omit = "race_state|race_year|state_year",
  gof_map = c("nobs", "r.squared")
)


#HETEROSKEDASTICITY TEST
install.packages("lmtest")
install.packages("sandwich")
install.packages("knitr")
library(lmtest)
library(sandwich)
library(knitr)

# Classical standard errors
classical <- coeftest(simpleamodel)

# Robust standard errors
robust <- coeftest(
  simpleamodel,
  vcov. = vcovHC(simpleamodel, type = "HC3")
)

# Identify coefficients present in both outputs
common <- intersect(rownames(classical), rownames(robust))

# Create comparison table using matching coefficients
se_comparison <- data.frame(
  Estimate = classical[common, 1],
  "Classical SE" = classical[common, 2],
  "Robust SE" = robust[common, 2],
  Ratio = robust[common, 2] / classical[common, 2],
  check.names = FALSE
)

# Remove fixed-effect coefficients from the table
se_comparison <- se_comparison[
  !grepl("race_state|race_year|state_year",
         rownames(se_comparison)),
]

# Display table
kable(se_comparison, digits = 4)

install.packages("webshot2")
library(webshot2)
datasummary_df(
  se_comparison,
  title = "Comparison of Classical and Robust Standard Errors",
  fmt = 4,
  notes = "Robust standard errors are calculated using HC3. Ratio = Robust SE / Classical SE.",
  output = "standard_error_comparison.png"
)
