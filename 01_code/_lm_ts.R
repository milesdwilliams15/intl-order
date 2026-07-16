# Create function to automate time-series estimation

lm_ts <- function(y, data, n_lags = 1, drift = TRUE, trend = TRUE) {
  
  # Extract the outcome variable
  y_var <- data[[y]]
  n <- length(y_var)
  
  # Create a data frame to hold regressors
  df <- data.frame(y = y_var)
  
  # Add lag variables [[4](https://stackoverflow.com/questions/31905001/how-to-create-lag-variables)]
  for (i in 1:n_lags) {
    df[[paste0("lag_", i)]] <- c(rep(NA, i), y_var[1:(n - i)])
  }
  
  # Add drift (intercept is included by default in lm; drift = FALSE removes it)
  # Add time trend [[1](https://www.rdocumentation.org/packages/stats/versions/3.6.2/topics/lag)]
  if (trend) {
    df[["trend"]] <- 1:n
  }
  
  # Build formula
  lag_terms <- paste0("lag_", 1:n_lags)
  rhs_terms <- lag_terms
  if (trend) rhs_terms <- c(rhs_terms, "trend")
  
  # Handle drift (intercept)
  intercept <- if (drift) "1" else "0"
  formula_str <- paste("y ~", intercept, "+", paste(rhs_terms, collapse = " + "))
  model_formula <- as.formula(formula_str)
  
  # Remove rows with NAs introduced by lagging
  df_clean <- na.omit(df)
  
  # Fit the model
  model <- lm_robust(model_formula, data = df_clean, se_type = "stata")
  
  # A list to return
  out <- list(
    model = model,
    aic   = AIC(lm(model_formula, data = df_clean)) / nrow(df_clean)
  )
  
  # Return the list
  out
}
