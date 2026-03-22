# Define the coefficients and intercepts for each model
int_s1$intercept_s1 <- c(4.595, 3.287, 7.834)
coefficients <- c(-0.983, -0.548, -1.465)

# Calculate log of GPR for 100 and 200
log_GPR_100 <- log(100)
log_GPR_200 <- log(200)

# Calculate the initial and new log-odds for each model
initial_log_odds <- intercepts + coefficients * log_GPR_100
new_log_odds <- intercepts + coefficients * log_GPR_200

# Calculate the initial and new odds
initial_odds <- exp(initial_log_odds)
new_odds <- exp(new_log_odds)

# Print the results
data.frame(
  Model = paste("Model", 1:3),
  Initial_Odds = initial_odds,
  Initial_Prob = initial_odds/(1+initial_odds),
  New_Odds = new_odds,
  New_Prob = new_odds/(1+new_odds)
)

in_odds_pf <- gpr_coef_pf$intercept_s1
effect_odds_pf <- gpr_coef_pf$sum_estimate_s1
calculate_odds(in_odds_pf, effect_odds_pf, c(100,200))


calculate_odds(in_odds_pf, effect_odds_pf, c(100,200))





