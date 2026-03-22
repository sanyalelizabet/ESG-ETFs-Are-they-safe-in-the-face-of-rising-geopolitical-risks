plot_transition_probabilities <- function(data, ymin=0, ymax=1, title = "Filtered probabilities for remaining in low volatility regime for ESG-screened ETFs",ncols=2) {
  ggplot(data, aes(x = Date, y = State1_Prob)) +
    geom_line(aes(color = Name)) +
    facet_wrap(~Name, scales = "free_y", ncol = ncols) +
    ylim(ymin, ymax) +
    theme_minimal() +
    labs(title = title, x = "Date", y = "Probability") +
    theme(
      legend.position = "none",
      strip.text = element_text(size = 6),
      axis.text.x = element_text(size = 6),
      axis.text.y = element_text(size = 6)
    )
}



plot_regimes <- function(data, list_all_green_funds, transition_probs, title = "Squared Returns of ESG-screened ETFs and Regimes") {
 
  esg_screen_data <- data %>%
    filter(ISIN %in% transition_probs$ISIN) %>% 
    group_by(ISIN) %>%
    arrange(ISIN, date) %>%
    ungroup() %>% 
    left_join(list_all_green_funds %>%  dplyr::select(ISIN, Name))
  

  common_ymin <- 0  # Replace with your desired minimum value
  common_ymax <-quantile(data$returns,0.9999, na.rm=TRUE)^2
  transition_probs <- transition_probs %>% 
    mutate(Shade = ifelse(State1_Prob > 0.5, TRUE, FALSE))
  shading_intervals <- transition_probs %>%
    group_by(Name) %>%  
    mutate(ShadeGroup = cumsum(dplyr::lag(Shade, default = FALSE) != Shade)) %>%
    filter(Shade) %>%
    group_by(ShadeGroup, add = TRUE) %>%
    summarize(xmin = min(Date), xmax = max(Date), .groups = 'drop')
  
  ggplot(esg_screen_data, aes(x = date)) +
    geom_rect(data = shading_intervals, inherit.aes = FALSE, 
              aes(xmin = xmin, xmax = xmax, ymin = common_ymin, ymax = common_ymax), 
              fill = "grey", alpha = 0.3) +
    geom_line(aes(y = returns^2, color = Name)) +
    facet_wrap(~Name, scales = "free_y", ncol = 2) +
    ylim(common_ymin, common_ymax) +
    theme_minimal() +
    labs(title = title, x = "Date", y = "Squared Returns") +
    theme(
      legend.position = "none",
      strip.text = element_text(size = 6),
      axis.text.x = element_text(size = 5),
      axis.text.y = element_text(size = 5)
    )
}

#reorder(Name, estimate)

plot_gpr_coefficients <- function(data,list_all_green_funds, coefficient, fill_column="ESG_Integration", title = "GPR Estimates by Fund") {
  
  # Preprocessing
  preprocessed_data <- data  %>%
    left_join(list_all_green_funds %>% dplyr::select(ISIN, Name, !!sym(fill_column))) %>%
    arrange(coefficient)
  
  # Create a new column for pattern based on significance
  preprocessed_data$Significant <- ifelse(preprocessed_data$p.value < 0.05, "Significant", "NotSignificant")
  
  ggplot(data = preprocessed_data, aes_string(x = "Name", y = "estimate", fill = fill_column, pattern = "Significant")) +
    geom_bar_pattern(stat = "identity", position = position_dodge(width = 0.8),
                     color = "black", 
                     pattern_fill = "black",
                     pattern_angle = 45,
                     pattern_density = 0.1,
                     pattern_spacing = 0.025,
                     pattern_key_scale_factor = 0.6) +
    scale_fill_viridis_d(option = "C") +
    scale_pattern_manual(values = c("Significant" = "stripe", "NotSignificant" = "none")) +
    labs(title = title, x = "Fund Name", y = "Estimate", pattern = "p.value < 0.05") + 
    guides(pattern = guide_legend(override.aes = list(fill = "white")),
           fill = guide_legend(override.aes = list(pattern = "none"))) +
    coord_flip() +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.text.y = element_text(size = 8)
    )
}