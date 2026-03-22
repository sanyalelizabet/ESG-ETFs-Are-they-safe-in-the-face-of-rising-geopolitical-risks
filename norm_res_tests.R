
```{r}
tes_pf_p_values <- lapply(tes_pf, function(model) {
  # Perform Shapiro-Wilk test on residuals
  test_result <- shapiro.test(resid(model$aic))
  # Return only the p-value
  return(test_result$p.value)
})

tes_pf_p_values <- lapply(tes_pf, function(model) {
  # Perform Shapiro-Wilk test on residuals
  test_result <- shapiro.test(resid(model$aic))
  # Return only the p-value
  return(test_result$p.value)
})
```