
# simulate predictions from a time-series

sim_pred <- function(fit, n = 1, its = 200, ci = 0.95) {
  ## the standard errors
  fit$std.error -> se
  
  ## simulate range of predictions
  replicate(
    its,
    sum(rnorm(length(coef(fit)), coef(fit), se) * c(1, ystart)),
    simplify = "vector"
  ) -> ynew
  
  ## simulate next order predictions if n > 1
  if(n > 1) {
    ynews <- matrix(0, its, n)
    ynews[, 1] <- ynew
    for(i in 2:n) {
        replicate(
          its,
          sum(rnorm(2, coef(fit), se) * c(1, sample(ynews[,i-1], 1))),
          simplify = "vector"
        ) -> ynews[,i]
    }
    ## return a data frame
    data.frame(
      yfit = apply(ynews, 2, \(x) mean(x)),
      ylo  = apply(ynews, 2, \(x) quantile(x, .5 - ci/2)),
      yhi  = apply(ynews, 2, \(x) quantile(x, .5 + ci/2))
    )
  } else {
    ## return a data frame
    data.frame(
      yfit = mean(ynew),
      ylo  = quantile(ynew, .5 - ci/2),
      yhi  = quantile(ynew, .5 + ci/2)
    )
  }
}

## version that works with lm_ts()

sim_pred_ts <- function(fit, n = 1, its = 10000, ci = 0.95) {
  #se <- sqrt(diag(vcov(fit)))
  res <- model.frame(fit)$y - fitted(fit)
  coefs <- coef(fit)
  has_trend <- "trend" %in% names(coefs)
  has_drift <- "(Intercept)" %in% names(coefs)
  n_lags <- sum(grepl("^lag_", names(coefs)))
  ystart <- model.frame(fit)[["y"]] |> tail(n_lags)
  
  # Helper: draw one simulated prediction
  draw_pred <- function(lag_vals, time_index) {
    #coef_draw <- rnorm(length(coefs), coefs, se)
    x <- c()
    if (has_drift) x <- c(x, 1)                      # intercept
    x <- c(x, lag_vals)                               # lag terms
    if (has_trend) x <- c(x, time_index)              # trend
    #sum(coef_draw * x)
    sum(coefs * x) + sample(res, 1)
  }
  
  last_time <- length(fit$fitted.values)
  
  # Storage: rows = simulations, cols = forecast steps
  ynews <- matrix(0, its, n)
  
  for (i in 1:n) {
    time_i <- last_time + i
    for (s in 1:its) {
      # Build lag values from history + previously simulated values
      lag_vals <- sapply(1:n_lags, function(lag) {
        step <- i - lag
        if (step <= 0) {
          ystart[length(ystart) + step]   # use actual history
        } else {
          ynews[s, step]                   # use simulated forecast
        }
      })
      ynews[s, i] <- draw_pred(lag_vals, time_i)
    }
  }
  
  data.frame(
    yfit = apply(ynews, 2, mean),
    ylo  = apply(ynews, 2, \(x) quantile(x, 0.5 - ci / 2)),
    yhi  = apply(ynews, 2, \(x) quantile(x, 0.5 + ci / 2))
  )
}
