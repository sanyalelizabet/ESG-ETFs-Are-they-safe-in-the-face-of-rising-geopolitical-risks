perform_lm_analysis <- function(data_nested, state, green_funds_list, lags=10) {
  state_column <- paste("asin_state", state, "_Prob", sep = "")
  lm_results <- data_nested %>%
    mutate(
      lm_model = map(data, ~ {
        best_model <- list()
        best_aic <- Inf
        
        lm_formula <- as.formula(paste(state_column, "~ log(GPR_lag1)", sep = ""))
        
        for (lag in 2:lags) {
          lm_formula <- update(lm_formula, paste(". ~ . + log(GPR_lag", lag, ")", sep = ""))
          model <- lm(lm_formula, data = .x)
          aic <- AIC(model)
          if (aic < best_aic) {
            best_model$aic <- model
            best_aic <- aic
          }
        }
        best_model
      }), 
      tidied_aic = map(lm_model, ~ tidy(.$aic)),
      r_squared = map_dbl(lm_model, ~ summary(.$aic)$r.squared*100)
    ) %>%
    unnest(tidied_aic) %>%
    left_join(green_funds_list %>% dplyr::select(ISIN, Name))
  estimate_esg_screen <- lm_results %>%
    filter(str_detect(term, "log\\(")) %>%
    group_by(ISIN) %>%
    summarise(sum_estimate = sum(estimate), r_squared = mean(r_squared)) %>%
    left_join(green_funds_list %>% dplyr::select(ISIN, Name)) %>%  dplyr::select(Name, sum_estimate, r_squared)
  
  
  
  return(list(lm_results, estimate_esg_screen))
}