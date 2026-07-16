# ─────────────────────────────────────────────────────────────
# Code to simulate international order formation
# ─────────────────────────────────────────────────────────────

# Packages used: dplyr (for arrange, mutate, bind_rows), tibble, 
# scales (for percent). Base R's pnorm, sapply, replicate, and ifelse.

# ─────────────────────────────────────────────────────────────
# CORE BARGAINING FUNCTION
# Models a bilateral bargain between two countries under anarchy.
# ─────────────────────────────────────────────────────────────
bargain <- function(r, s, k, ss) {
  # r  = vector of governance ideal points (country 1, country 2)
  # s  = vector of foreign policy ideal points (country 1, country 2)
  # k  = vector of war costs (country 1, country 2)
  # ss = systemic uncertainty (standard deviation of beliefs)
  
  ## Find country 1's optimal demand (xstar) over the issue space [0,1]
  x <- seq(0, 1, by = 0.01)
  u <- sapply(
    x,
    \(xs) {
      # Probability that country 2 rejects offer xs
      # (based on 2's war cost and systemic uncertainty)
      p <- pnorm((xs - k[2] - .5) / ss)
      
      # Country 1's expected utility: weighted average of
      # war payoff (if rejected) and negotiated gain (if accepted)
      p * (.5 - k[1]) + (1 - p) * xs
    },
    simplify = c
  )
  xstar <- x[u == max(u)]        # optimal demand
  pwar  <- pnorm(xstar, .5 - k[2], ss)  # prob. country 2 rejects xstar → war
  
  ## Estimate ideological distance between countries 1 and 2
  # Euclidean distance across governance (r) and foreign policy (s) dimensions
  d <- sqrt(.5 * (r[1] - r[2])^2 + .5 * (s[1] - s[2])^2)
  
  ## Country 1's expected utility from this dyadic interaction:
  # If dispute (prob = d): 1 gets its bargaining payoff
  # If no dispute (prob = 1-d): 1 gets the default status quo (.5)
  utility <- d * max(u) + (1 - d) * .5
  
  ## Return a data frame of key outcomes
  data.frame(
    utility = utility,   # expected utility for country 1
    demand  = xstar,     # optimal demand
    pwar    = pwar * d   # unconditional probability of war
  )
}

# ─────────────────────────────────────────────────────────────
# HIERARCHY-ADJUSTED BARGAINING FUNCTION
# Wraps bargain() to incorporate hierarchical patronage.
# ─────────────────────────────────────────────────────────────
h_bargain <- function(r, s, k, ss, h = F, rh = NULL, sh = NULL) {
  # h  = logical: is country 1 under a hegemon's hierarchy?
  # rh = hegemon's governance ideal point
  # sh = hegemon's foreign policy ideal point
  
  if(h) {
    ## Under hierarchy: country 1 receives security patronage but pays tribute.
    # Tribute = half the ideological distance between 1 and hegemon h.
    # Benefits: systemic uncertainty halved; country 2's war costs multiplied 5x.
    # Country 1's effective ideal points shift halfway toward the hegemon's.
    rd <- r[1] - rh          # governance distance from hegemon
    sd <- s[1] - sh          # foreign policy distance from hegemon
    rnew <- r[1] - .5 * rd   # governance ideal point pulled toward h
    snew <- s[1] - .5 * sd   # foreign policy ideal point pulled toward h
    b <- bargain(
      r  = c(rnew, r[2]),
      s  = c(snew, s[2]),
      k  = c(k[1], k[2] * 5),  # opponent's war costs 5x under hierarchy
      ss * .5                  # uncertainty halved under hierarchy
    )
    # Subtract tribute cost (proportional to ideological distance from h)
    b$utility <- b$utility -
      .5 * sqrt(.5 * rd^2 + .5 * sd^2)
    
  } else {
    ## Under anarchy: standard bargaining with no adjustments
    b <- bargain(r, s, k, ss)
  }
  
  b  # return country 1's dyadic bargaining outcome
}

# ─────────────────────────────────────────────────────────────
# SYSTEM-LEVEL HIERARCHY SIMULATION
# Iterates over all countries in a system; each chooses whether
# to join a hierarchy or remain in anarchy to maximize utility.
# ─────────────────────────────────────────────────────────────
h_sim <- function(system_data, hierarchs = 2, max_iter = 20) {
  n <- nrow(system_data)
  
  # Sort countries by war cost (k); lowest-k countries become hierarchs
  system_data <- system_data |>
    dplyr::arrange(k) |>
    dplyr::mutate(h = c(1:hierarchs, rep(0, len = n - hierarchs)))
  # h = hierarch ID (1, 2, 3, ...); 0 = non-hierarch
  
  # Initialize output columns
  system_data$hm      <- 0   # hierarchy membership choice
  system_data$utility <- 0   # country utility
  system_data$demand  <- 0   # sum of bargaining demands
  system_data$wars    <- 0   # expected no. of wars initiated by country
  system_data$iters   <- 0   # iterations to convergence
  
  ## Iterate until membership choices stabilize (or max iterations reached)
  iter <- 0
  repeat {
    iter     <- iter + 1        # record iteration
    hm_prev  <- system_data$hm  # snapshot membership before this pass
    
    ## Compute "working" ideal points reflecting current hierarchy membership:
    ## Members' ideal points are shifted halfway toward their hegemon's values.
    r_working <- ifelse(
      system_data$hm > 0,
      system_data$r - 0.5 * (
        system_data$r - system_data$r[system_data$h == system_data$hm &
                                        system_data$hm > 0]
      ),
      system_data$r
    )
    s_working <- ifelse(
      system_data$hm > 0,
      system_data$s - 0.5 * (
        system_data$s - system_data$s[system_data$h == system_data$hm &
                                        system_data$hm > 0]
      ),
      system_data$s
    )
    
    ## For each country i, evaluate utility under anarchy vs. each hierarchy
    for(i in 1:n) {
      dti   <- system_data[ i, ]   # focal country
      dtj   <- system_data[-i, ]   # all other countries
      dti_r <- r_working[i]
      dtj_r <- r_working[-i]
      dti_s <- s_working[i]
      dtj_s <- s_working[-i]
      dti_hm <- hm_prev[i]
      dtj_hm <- hm_prev[-i]
      out <- list()
      hs  <- 0
      
      ## s=1: anarchy; s>1: under hierarch s-1
      for(s in 1:(hierarchs + 1)) {
        if(s == 1) {
          ## Anarchy: bargain against each opponent j without patronage
          out[[s]] <- sapply(
            1:nrow(dtj),
            \(j) h_bargain(
              r  = c(dti$r, dtj_r[j]),
              s  = c(dti$s, dtj_s[j]),
              k  = c(ifelse(dtj_hm[j] > 0, dti$k * 5, dti$k), 
                     dtj$k[j]), # ensure that if j is under hierarchy, 
              ss = dti$ss       # i has 5x war cost
            )
          ) |> t()
          hs[s] <- out[[s]][, 1] |> unlist() |> sum()  # total utility across dyads
          
        } else {
          ## Hierarchy: bargain under hierarch s-1's patronage
          out[[s]] <- sapply(
            1:nrow(dtj),
            \(j) h_bargain(
              r  = c(dti$r, dtj_r[j]),
              s  = c(dti$s, dtj_s[j]),
              k  = c(ifelse(dtj_hm[j] > 0, dti$k * 5, dti$k), 
                     dtj$k[j]), # ensure that if j is also under hierarchy
              ss = dti$ss,      # i has 5x war cost, too
              h  = TRUE,
              rh = system_data$r[system_data$h == s - 1],
              sh = system_data$s[system_data$h == s - 1]
            )
          ) |> t()
          hs[s] <- out[[s]][, 1] |> unlist() |> sum()
        }
      }
      
      ## Country i joins the hierarchy (or stays in anarchy) that maximizes its utility
      hm      <- which(hs == max(hs)) - 1  # 0 = anarchy; 1+ = hierarch ID
      outcome <- out[[which(hs == max(hs))]]
      
      ## Record outcomes from this round
      system_data[i, ]$hm      <- hm
      system_data[i, ]$utility <- outcome[, 1] |> unlist() |> sum()
      system_data[i, ]$demand  <- outcome[, 2] |> unlist() |> sum()
      system_data[i, ]$wars    <- outcome[, 3] |> unlist() |> sum()
    }
    
    ## No. of iterations so far
    system_data$iters <- iter
    
    ## Convergence check: stop if membership is unchanged or max iterations hit
    if(identical(system_data$hm, hm_prev)) break
    if(iter >= max_iter) break
    
  }  # end repeat
  
  ## Return the final data
  system_data
}

# ─────────────────────────────────────────────────────────────
# ADAPTIVE SIMULATION OVER TIME
# Runs h_sim() across multiple periods; countries' ideal points
# evolve as they assimilate to their hegemon's values over time.
# Optionally introduces a shock to hierarch ideal points
# at a specified period.
# ─────────────────────────────────────────────────────────────
adaptive_h_sim <- function(system_data, hierarchs = 2, max_iter = 20, periods = 10,
                           rh_shift = 0, sh_shift = 0, shift_period = periods) {
  # rh_shift/sh_shift  = magnitude of hegemon's ideological shift at shift_period
  # shift_period       = which period(s) the exogenous shock occurs
  
  outcomes    <- list()               # placeholder for outcomes
  new_sys_dt  <- system_data          # placeholder data to update each period
  new_sys_dt$r_start <- new_sys_dt$r  # record initial ideal points
  new_sys_dt$s_start <- new_sys_dt$s
  
  for(p in 1:periods) {
    cat("Simulating period", p, "of", periods, ":", scales::percent(p / periods), "\r")
    
    ## Apply exogenous shock to hierarch ideal points at the specified period
    if(p %in% shift_period) {
      new_sys_dt$r[new_sys_dt$h > 0] <-
        new_sys_dt$r[new_sys_dt$h > 0] + rh_shift
      new_sys_dt$s[new_sys_dt$h > 0] <-
        new_sys_dt$s[new_sys_dt$h > 0] + sh_shift
    }
    
    ## Run one period of hierarchy simulation
    new_sys_dt <- h_sim(new_sys_dt, hierarchs, max_iter)
    
    ## Update ideal points: members assimilate halfway toward hegemon each period
    ## with random error drawn from a uniform distribution. Updated ideal points are
    ## the weighted average of the previous and noise
    new_sys_dt$r <- ifelse(
      new_sys_dt$hm > 0,
      new_sys_dt$r - 0.5 * (
        new_sys_dt$r - new_sys_dt$r[new_sys_dt$h == new_sys_dt$hm &
                                      new_sys_dt$hm > 0]
      ),
      new_sys_dt$r
    ) * .95 + runif(nrow(new_sys_dt)) * .05
    new_sys_dt$s <- ifelse(
      new_sys_dt$hm > 0,
      new_sys_dt$s - 0.5 * (
        new_sys_dt$s - new_sys_dt$s[new_sys_dt$h == new_sys_dt$hm &
                                      new_sys_dt$hm > 0]
      ),
      new_sys_dt$s
    ) * .95 + runif(nrow(new_sys_dt)) * .05
    
    new_sys_dt$period  <- p
    outcomes[[p]]      <- new_sys_dt
  }
  
  ## Stack all periods into a single data frame
  do.call(dplyr::bind_rows, outcomes)
}

# ─────────────────────────────────────────────────────────────
# MONTE CARLO WRAPPER
# Runs the full adaptive simulation across multiple random
# replications of a synthetic international system.
# ─────────────────────────────────────────────────────────────
run_sim <- function(n = 20, r = c(0, .4), s = c(0, .4), rh_start = .2, rh_shift = 0,
                    sh_start = .2, sh_shift = 0, shift_period = 7, times = 5) {
  # n            = number of countries in the system
  # r            = range for governance ideal point draws
  # s            = range for foreign policy ideal point draws
  # rh_start     = hegemon's initial governance ideal point
  # rh_shift     = governance shock applied to hegemon at shift_period
  # sh_start     = hegemon's initial foreign policy ideal point
  # sh_shift     = foreign policy shock applied to hegemon at shift_period
  # shift_period = period in which exogenous shock hits
  # times        = number of Monte Carlo replications
  
  round <- 0
  replicate(
    times,
    {
      round <<- round + 1
      
      ## Draw random system: each country gets random governance (r),
      ## foreign policy (s), and war cost (k); systemic uncertainty fixed at 0.5
      tibble(
        id = 1:n,
        round = round,
        r  = runif(max(id), r[1], r[2]),
        s  = runif(max(id), s[1], s[2]),
        k  = runif(max(id), .1, 1),
        ss = .5
      ) -> dt
      
      ## Assign hegemon's starting ideal points to the lowest-k country
      dt$r[dt$k == min(dt$k)] <- rh_start
      dt$s[dt$k == min(dt$k)] <- sh_start
      
      cat("Simulation round:", round, "of", times, "\n")
      
      ## Run adaptive simulation for this replication
      adaptive_h_sim(
        dt,
        hierarchs    = 1,
        max_iter     = 10,
        periods      = 10,
        rh_shift     = rh_shift,
        sh_shift     = sh_shift,
        shift_period = shift_period
      ) -> out
      
      cat("\n")
      list(out)
    },
    simplify = dplyr::bind_rows
  ) |> do.call(dplyr::bind_rows, args = _)
}