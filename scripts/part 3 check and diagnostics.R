simpleamodel <- lm(vote ~ black_full_shelby_pres + black_full_shelby_mid + black_partial_shelby_pres + 
     black_partial_shelby_mid + gender + age + age_sq + race_state + race_year + state_year,
     data=cces)

par(mfrow = c(2, 2)); plot(simpleamodel)
