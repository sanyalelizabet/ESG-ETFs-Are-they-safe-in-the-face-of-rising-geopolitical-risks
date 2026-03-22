#' Process ISIN Data with Regime Analysis
#'
#' This function processes ISIN-specific financial data and performs regime analysis using a Markov-Switching Model (MSM). It fits a linear regression model or regression model for squared returns depending on the mode specified, identifies two regimes, and extracts relevant statistics and transition probabilities.
#'
#' @param isin The ISIN (International Securities Identification Number) for which the analysis is performed.
#' @param mode An integer specifying the mode of regression analysis. Default is 1, which fits a linear model. Use 2 to fit a quadratic model.
#'
#' @return A list containing the following components:
#' \describe{
#'   \item{regime1_df}{A data frame containing statistics for regime 1, including coefficient estimates, standard errors, t-values, and p-values.}
#'   \item{regime2_df}{A data frame containing statistics for regime 2, including coefficient estimates, standard errors, t-values, and p-values.}
#'   \item{transition_probs_df}{A data frame with transition probabilities between the two regimes for each date in the dataset.}
#'   \item{transition_matrix_df}{A data frame representing the transition matrix between regimes for the given ISIN.}
#' }
#'
#' @details The function takes financial data for a specific ISIN, fits a Markov-Switching Model (MSM) with two regimes, and calculates relevant statistics for each regime. It also provides transition probabilities and the transition matrix between the regimes.
#'
#' @examples
#' # Process ISIN data for regime analysis
#' isin_data <- process_isin("US1234567890")
#'
#' @seealso \code{\link{lm}}, \code{\link{msmFit}}
#'
#' @importFrom stats lm
#' @importFrom msm msmFit
#'
#' @export
# Define a function to process each ISIN
process_isin <- function(isin, data, mode = 1, tolerance=1e-10) {
  # Initialize data frames for each ISIN
  regime1_df <- data.frame(ISIN = character(), 
                           Coeff = numeric(), 
                           tValue = numeric(), 
                           pValue = numeric())
  regime2_df <- data.frame(ISIN = character(), 
                           Coeff = numeric(), 
                           tValue = numeric(), 
                           pValue = numeric())
  transition_probs_df <- data.frame()
  transition_matrix_df <- data.frame()
  

    subset_data <-  data %>%  drop_na() 
    subset_data$lag_returns <-dplyr::lag(subset_data$returns,1)
   
    subset_data$lag_GPRD_MA7 <- dplyr::lag(subset_data$GPRD_MA7,1) - dplyr::lag(subset_data$GPRD_MA7,2)
    
   subset_data$lag_delta_VIX <-  dplyr::lag(subset_data$delta_VIX,1)
  
   subset_data$lag_delta_OVX <- dplyr::lag(subset_data$delta_OVX,1) 

   model_obj <-     lm(returns ~ lag_returns +lag_delta_VIX + lag_delta_OVX , data = subset_data,na.action="na.exclude")

 
  if (mode == 2) {
    subset_data_squared <- subset_data %>% mutate(returns = returns^2)
    subset_data_squared$lag_returns <- dplyr::lag(subset_data_squared$returns, 1)
    model_obj <-  lm(returns ~ lag_returns , data = subset_data,na.action="na.exclude")
  }
   
   if (mode == 3) {
    
     model_obj <-     lm(returns ~ lag_returns + lag_delta_VIX + lag_GPRD_MA7+ lag_delta_OVX , data = subset_data,na.action="na.exclude")
   }
  
   
model <- msmFit(object = model_obj, 
                k = 2, sw = rep(TRUE, length(coef(model_obj))+1), 
                control = list(trace=TRUE, parallelization=FALSE, tol=tolerance))


  # Extract and process filtered probabilities
  filt_probs <- model["Fit"]["filtProb"]
  chi_sq <- varTest(subset_data$returns[filt_probs[,1]<=0.5], 
                         sigma.squared=var(subset_data$returns[filt_probs[,1]>0.5],na.rm = TRUE))
  
  
  # Process coefficients for Regime 1
  est1 <- t(round(model["Coef"][1,], digits=4))
  se1 <- t(round(model["seCoef"][1,], digits=4))
  nval1 <- round(est1 / se1, digits=4)
  coefs1 <- cbind(est1, se1, nval1, apply(abs(nval1), 2, function(el) 2 * (1 - pnorm(abs(el)))))
  colnames(coefs1) <- c("Estimate", "Std. Error", "t value", "Pr(>|t|)")
  coefs1_df <- as.data.frame(coefs1) %>% rownames_to_column(var = "Coefficient")
  coefs1_df$ISIN <- isin
  coefs1_df$chi_squared <-   paste0( round(chi_sq$statistic, 2), ifelse(chi_sq$p.value < 0.01, "***",
                                                                        ifelse(chi_sq$p.value < 0.05, "**", 
                                                                               ifelse(chi_sq$p.value <  0.1, "*", "")))) 
  sd_states <- model@std
  coefs1_df$sd <- round(model@std[1], digits = 4)
  # Process coefficients for Regime 2
  est2 <- t(round(model["Coef"][2,], digits=4))
  se2 <- t(round(model["seCoef"][2,], digits=4))
  nval2 <- round(est2 / se2, digits=4)
  coefs2 <- cbind(est2, se2, nval2, apply(abs(nval2), 2, function(el) 2 * (1 - pnorm(abs(el)))))
  colnames(coefs2) <- c("Estimate", "Std. Error", "t value", "Pr(>|t|)")
  coefs2_df <- as.data.frame(coefs2) %>% rownames_to_column(var = "Coefficient")
  coefs2_df$ISIN <- isin
  coefs2_df$chi_squared <-   paste0( round(chi_sq$statistic, 2), ifelse(chi_sq$p.value < 0.01, "***",
                                                                        ifelse(chi_sq$p.value < 0.05, "**", 
                                                                               ifelse(chi_sq$p.value <  0.1, "*", "")))) 
  coefs2_df$sd <- round(model@std[2], digits = 4)
  indices <- which(!is.na(subset_data$lag_returns))
  if (length(filt_probs[, 1]) < length(indices)){
    indices <-  which(complete.cases(subset_data[, c("lag_returns", "lag_delta_VIX", "lag_delta_OVX", "lag_GPRD_MA7")]))
  } else if ((length(filt_probs[, 1]) > length(indices))) {
    filt_probs <- filt_probs[2:nrow(filt_probs), 1:2]
  }
  
  isin_trans_probs <- data.frame(ISIN = isin, 
                                 Date = subset_data$date[indices], 
                                 State1_Prob = filt_probs[, 1], 
                                 State2_Prob = filt_probs[, 2])
  
  # Process Transition Matrix
  transition_matrix <- as.data.frame(model@transMat)
  # Check if State 1 is dominant and switch states and transition matrix if necessary
  if (model@std[2] <= model@std[1]) {
    
    isin_trans_probs <- isin_trans_probs %>%
      mutate(State1_Prob = State2_Prob,
             State2_Prob = 1-State1_Prob)
    # Swap the rows and columns of the transition matrix
    transition_matrix <- matrix(c(transition_matrix[2,2], 
                                  transition_matrix[2,1], 
                                  transition_matrix[1,2], 
                                  transition_matrix[1,1]), nrow = 2, ncol = 2,byrow = TRUE)
    # Swap the coefficients for the two regimes
    temp <- coefs1_df
    coefs1_df <- coefs2_df
    coefs2_df <- temp
  }
  
  isin_transition_matrix <- data.frame(ISIN = isin,
                                       P11 = transition_matrix[1,1], 
                                       P12 = transition_matrix[2,1], 
                                       P21 = transition_matrix[1,2],
                                       P22 = transition_matrix[2,2],
                                       DU1 = 1/(1- transition_matrix[1,1]),
                                       DU2 = 1/(1- transition_matrix[2,2]))
  
  # Return the results for this ISIN
  list(regime1_df = coefs1_df, 
       regime2_df = coefs2_df, 
       transition_probs_df = isin_trans_probs, 
       transition_matrix_df = isin_transition_matrix)
  }  

#' Estimate Markov Regime-Switching Models in Parallel
#'
#' This function estimates Markov Regime-Switching (MRS) models for a list of ISINs in parallel. It leverages multiple CPU cores for faster processing and returns combined results for each ISIN, including statistics for two regimes, transition probabilities, and transition matrices.
#'
#' @param data A data frame containing financial data for all ISINs.
#' @param isin_vector A character vector of ISINs for which MRS models will be estimated in parallel.
#' @param mode An integer specifying the mode of regression analysis for each ISIN. Default is 1, which fits a linear model. Use 2 to fit a quadratic model.
#'
#' @return A list containing combined results for all ISINs, including:
#' \describe{
#'   \item{regime1_df}{A data frame containing statistics for regime 1 for all ISINs, including coefficient estimates, standard errors, t-values, and p-values.}
#'   \item{regime2_df}{A data frame containing statistics for regime 2 for all ISINs, including coefficient estimates, standard errors, t-values, and p-values.}
#'   \item{transition_probs_df}{A data frame with transition probabilities between the two regimes for all ISINs and dates in the dataset.}
#'   \item{transition_matrix_df}{A data frame representing the combined transition matrices between regimes for all ISINs.}
#' }
#'
#' @details The function sets up a parallel processing cluster using available CPU cores, exports necessary objects and libraries to the cluster, and applies the `process_isin` function to estimate MRS models for each ISIN in parallel. It handles any errors that occur during the estimation process and returns combined results for all ISINs.
#'
#' @examples
#' # Estimate MRS models in parallel for a list of ISINs
#' isin_list <- c("US1234567890", "GB9876543210", "FR5678901234")
#' mrs_results <- estimate_mrs_models_parallel(data, isin_list)
#'
#' @seealso \code{\link{process_isin}}
#'
#' @importFrom parallel makeCluster stopCluster clusterEvalQ clusterExport parLapply
#' @importFrom stats lm
#'
#' @export
estimate_mrs_models_parallel <- function(data, isin_vector, mode=1) {
  
  # Set up a cluster using available cores
  no_cores <- detectCores() - 3 
  cl <- makeCluster(no_cores)
  
 
  clusterEvalQ(cl, {
    library(tidyverse)
    library(zoo)
  })
  # Export necessary objects to the cluster
  clusterExport(cl, varlist = c("data_monthly","data_full", "msmFit", "lm", "process_isin", "mode", "varTest"))
  
  # Apply the function in parallel
  results <- parLapply(cl, isin_vector, function(isin) {
    tryCatch({
      subset_data <-  data %>%  filter(ISIN == isin)
      process_isin(isin, subset_data, mode)
    }, error = function(e) {
      warning(sprintf("Error processing ISIN %s: %s", isin, e$message))
      
      tryCatch({
        subset_data <-  data %>%  filter(ISIN == isin)
        subset_data <- subset_data[2:nrow(subset_data), ] 
        process_isin(isin, subset_data, mode, tolerance=1e-10)
      }, error = function(e) {
        warning(sprintf("Error processing ISIN %s again: %s", isin, e$message))
        NULL  # Return NULL if error persists after retry
      })
    })
  })
  # Stop the cluster
  stopCluster(cl)
  valid_results <- Filter(Negate(is.null), results)
  
  # Combine the results
  combined_results <- list(regime1_df = do.call("rbind", lapply(valid_results, `[[`, "regime1_df")),
                           regime2_df = do.call("rbind", lapply(valid_results, `[[`, "regime2_df")),
                           transition_probs_df = do.call("rbind", lapply(valid_results, `[[`, "transition_probs_df")),
                           transition_matrix_df = do.call("rbind", lapply(valid_results, `[[`, "transition_matrix_df")))
  
  return(combined_results)
}
#' Estimate Linear Model Coefficient
#'
#' This function estimates the linear model coefficient (beta) for a given dataset.
#' It fits a linear model using `logit_state1_Prob` as the response variable and 
#' the logarithm of `MA_GPR_7` as the predictor. The function returns the 
#' coefficient of the predictor (slope of the linear model).
#'
#' @param data A data frame containing the variables `logit_state1_Prob` and `MA_GPR_7`.
#' @param min_obs Minimum number of observations required to fit the model. 
#'                Defaults to 1.
#' 
#' @return Numeric value of the beta coefficient of the linear model. 
#'         Returns NA if the number of observations is less than `min_obs`.
#' 
#' @examples
#' # Example usage:
#' # Assuming df is a data frame with columns asin_state1_Prob and MA_GPR_7
#' beta_value <- estimate_lm(df)
#'
#' @export
estimate_lm <- function(data, min_obs = 1){
  if (nrow(data) < min_obs) {
    beta <- as.numeric(NA)
  } else {
    fit <- lm(state1_Prob ~ log(MA_GPR_7), data = data)
    beta <- sum(as.numeric(coefficients(fit)[2]), na.rm = TRUE)
  }
  return(beta)
}
#' Rolling Linear Model Estimation
#'
#' This function applies a rolling linear model estimation over a specified number of days. 
#' It calculates the beta coefficient for each rolling window in the dataset. 
#' The function arranges the data by date, then uses a sliding window approach 
#' to apply the `estimate_lm` function on each window of data.
#'
#' @param data A data frame that must contain a 'Date' column and other columns 
#'             required by `estimate_lm`.
#' @param days The number of days to include in each rolling window.
#' @param min_obs The minimum number of observations required to perform 
#'                linear model estimation in the `estimate_lm` function.
#'
#' @return A tibble with three columns: `date` representing unique dates from 
#'         the input data, `beta` containing the estimated beta coefficients for each 
#'         rolling window, and `ISIN` representing unique ISIN values from the input data.
#'
#' @examples
#' # Assuming df is a data frame with the necessary structure
#' rolling_betas <- roll_lm(df, 30, 10)
#'
#' @export
roll_lm <- function(data, days, min_obs) {
  data <- data |>
    arrange(Date)
  
  betas <- slide_period_vec(
    .x = data,
    .i = data$Date,
    .period = "day",
    .f = ~ estimate_lm(., min_obs),
    .before = days - 1,
    .complete = FALSE
  )
  
  return(tibble(
    date = unique(data$Date),
    beta = betas,
    ISIN = unique(data$ISIN)
  ))
}
#' Estimate Rolling Betas for a Given ISIN
#'
#' This function estimates rolling betas for a specific ISIN over a given period.
#' It first filters the data for the specified ISIN and then applies the `roll_lm` 
#' function to estimate the beta coefficients using a rolling window approach.
#'
#' @param isin The ISIN (International Securities Identification Number) for which 
#'             the rolling betas are to be estimated.
#' @param transition_probs_lm A data frame containing the dataset which includes 
#'                            the ISIN column and other columns required by `roll_lm`.
#' @param days The number of days to include in each rolling window for beta estimation.
#'             Default is 180 days.
#'
#' @return A tibble with estimated beta coefficients for each rolling window specific 
#'         to the given ISIN. The tibble includes the columns: `date`, `beta`, and `ISIN`.
#'
#' @examples
#' # Assuming transition_probs_lm is a data frame with the necessary structure
#' rolling_betas_for_isin <- estimate_rolling_betas("specific_isin", transition_probs_lm, 180)
#'
#' @export
estimate_rolling_betas <- function(isin, transition_probs_lm, days = 180) {
  # Subset data for the current ISIN
  subset_data <- transition_probs_lm[transition_probs_lm$ISIN == isin, ]
  betas <- roll_lm(subset_data, days, 90)
  return(betas)
}

#' Perform Linear Model Analysis on Nested Data
#'
#' This function performs linear model analysis on a nested data structure. It 
#' constructs a linear model formula using a specified state probability and a 
#' variable. The function applies this linear model to each subset of data and 
#' then performs various analyses, including calculating R-squared values.
#'
#' @param data_nested A nested data frame on which linear models are to be applied.
#' @param state An integer representing the state for which the probability is 
#'              to be modeled.
#' @param green_funds_list A data frame containing information about green funds,
#'                         which is used for joining additional information.
#'
#' @return A list containing two tibbles:
#'   - The first tibble contains detailed results of the linear model analysis, 
#'     including coefficients, significance, and joined information from `green_funds_list`.
#'   - The second tibble contains aggregated results, including the sum of estimate 
#'     values for each ISIN and the mean R-squared value, joined with `green_funds_list`.
#'
#' @examples
#' # Assuming data_nested is a properly structured nested data frame
#' # and green_funds_list is available with the required columns
#' analysis_results <- perform_lm_analysis(data_nested, 1, green_funds_list)
#'
#' @export
perform_lm_analysis <- function(data_nested, state, green_funds_list, lags=10) {
  state_column <- paste("logit_state", state, "_Prob", sep = "")
  lm_results <- data_nested %>%
    mutate(
      lm_model = map(data, ~ {
        best_model <- list()
        best_aic <- Inf
        
        lm_formula <- as.formula(paste(state_column, "~ log(GPR_lag1)", sep = ""))
        
        for (lag in 1:lags) {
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


extract_and_combine <- function(lm_output, dependent_var, coef=1, annualize=252) {
  result <- extract_alphas_pvalues(lm_output, coef)
  alphas <- (result$alphas)*annualize*100
  p_values <- result$p_values
  
  t_values <- result$t_values
  combined_values <- c()
  
  for (i in 1:length(dependent_var)) {
    # Combine alphas and t-values into strings with appropriate formatting
    combined_values <- c(combined_values, 
                         paste0(round(alphas[i], 2), 
                                ifelse(p_values[i] <= 0.01, "*** (",
                                       ifelse(p_values[i] <= 0.05, "** (", 
                                              ifelse(p_values[i] <= 0.1, "* (", " ("))),
                                round(t_values[i], 2), ")"))
  }
  
  return(combined_values)
}

extract_and_combine_bad_times <- function(lm_output, dependent_var, annualize=252) {
  result <- extract_alphas_pvalues(lm_output, 2)
  result_good <- extract_alphas_pvalues(lm_output, 1)
  alphas <- (result$alphas + result_good$alphas) * annualize*100
  p_values <- result$p_values
  t_values <- result$t_values
  combined_values <- c()
  
  for (i in 1:length(dependent_var)) {
    # Combine alphas and t-values into strings with appropriate formatting
    combined_values <- c(combined_values, 
                         paste0(round(alphas[i], 2), 
                                ifelse(abs(p_values[i]) <= 0.01, "*** (",
                                       ifelse(abs(p_values[i]) <= 0.05, "** (", 
                                              ifelse(abs(p_values[i]) <= 0.1, "* (", " ("))),
                                round(t_values[i], 2), ")"))
  }
  
  return(combined_values)
}


extract_gpr_concern_alpha <- function(lm_output, dependent_var) {
  result_gpr <- extract_alphas_pvalues(lm_output, 2)
  result_good <- extract_alphas_pvalues(lm_output, 1)
  result_concern <- extract_alphas_pvalues(lm_output, 3)
  result_interaction <- extract_alphas_pvalues(lm_output, 3)
  alphas <- (result_gpr$alphas + result_good$alphas+result_concern$alphas+result_interaction$alphas) *252*100
  return(alphas)
}
# Function to extract alphas and t-values from linear regression models
extract_alphas_pvalues <- function(lm_models, coef=1) {
  alphas <- numeric(length(lm_models))
  p_values <- numeric(length(lm_models))
  t_values <- numeric(length(lm_models))
  for (i in seq_along(lm_models)) {
    model <- lm_models[[i]]
    summary_model <- summary(model)
    alphas[i] <- coef(model)[coef]  # The intercept term is the alpha
    p_values[i] <- coeftest(model, vcov = NeweyWest(model, prewhite = FALSE))[, "Pr(>|t|)"][coef]
    t_values[i] <- coeftest(model, vcov = NeweyWest(model, prewhite = FALSE))[, "t value"][coef]
  } 
  return(list(alphas = alphas, p_values = p_values, t_values = t_values))
}

#' Winsorize a vector by trimming extreme values
#'
#' @param vector The input vector to be winsorized
#' @param trim_fraction The fraction of extreme values to be trimmed from both ends
#'
#' @return The winsorized vector
winsorize <- function(vector, trim_fraction) {
  vector <- replace(
    vector,
    vector > quantile(vector, 1 - trim_fraction , na.rm=TRUE),
    quantile(vector, 1 - trim_fraction, na.rm=TRUE)
  )
  vector <- replace(
    vector,
    vector < quantile(vector, trim_fraction, na.rm=TRUE),
    quantile(vector, trim_fraction, na.rm=TRUE)
  )
  return(vector)
}

# calculate_odds 
#
# Calculate the initial and new odds for logistic regression models based on GPR values.
#
# Parameters:
#   intercepts: Numeric vector of length n, representing the intercepts for n logistic regression models.
#   coefficients: Numeric vector of length n, representing the coefficients for the predictor variable (log-transformed GPR) for n logistic regression models.
#   GPR_values: Numeric vector of GPR (Geometric Progression Ratio) values for which to calculate odds.
#
# Returns:
#   A data frame containing the model number, initial odds, and new odds for each model.
#
# Example:
#   intercepts <- c(4.595, 3.287, 7.834)
#   coefficients <- c(-0.983, -0.548, -1.465)
#   GPR_values <- c(100, 200)
#   calculate_odds(intercepts, coefficients, GPR_values)

calculate_odds <- function(intercepts, coefficients, GPR_values) {
  # Calculate log of GPR values
  log_GPR <- log(GPR_values)
  
  # Calculate initial and new log-odds for each model
  initial_log_odds <- intercepts + coefficients * log_GPR[1]
  new_log_odds <- intercepts + coefficients * log_GPR[2]
  
  # Calculate initial and new odds
  initial_odds <- exp(initial_log_odds)
  new_odds <- exp(new_log_odds)
  
  # Create data frame with results
  result_df <- data.frame(
    Model = paste("Model", 1:length(intercepts)),
    Initial_Odds = initial_odds,
    Initial_Prob = initial_odds/(1+initial_odds),
    New_Odds = new_odds,
    New_Prob = new_odds/(1+new_odds)
  )
  
  return(result_df)
}