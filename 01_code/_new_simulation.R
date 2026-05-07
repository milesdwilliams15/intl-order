

# dispute function --------------------------------------------------------

# The euclidian distance between state 1 and 2's preferences over
# intrinsic (r) and governance (s) interests, subject to the importance
# of one interest relative to the other (v), determines the probability
# of a dispute arising that could lead to war.

d <- function(r, s) {
  v <- runif(1)
  disp_p <- sqrt(((r[1] - r[2]) * (1 - v))^2 + ((s[1] - s[2]) * v)^2)
  rbinom(1, 1, disp_p)
}


# negotiation function ----------------------------------------------------

b <- function(k, ss) {
  # prob of war (of 2 rejecting an offer from 1)
  x <- seq(0, 1, by = 0.1)
  p_accept <- sapply(
    x,
    \(v) {
      cost     <- k[2] + rnorm(500, 0, ss)
      cost     <- ifelse(cost < 0, 0, cost)
      accept   <- 1 - v >= (0.5 - cost)
      # return rate of acceptance given x
      mean(accept)
    },
    simplify = "c"
  )
  p_war <- 1 - p_accept
  
  # country 2 makes an offer given prob of acceptance 
  utilities <- p_war * (0.5 - k[1]) + (1 - p_war) * x
  
  # the optimal offer
  xstar <- x[utilities == max(utilities)]
  
  # the outcome of bargaining
  war <- rbinom(n = 1, 1, p_war[x == xstar])
  
  # return parameters, the bargain, and the outcome
  data.frame(
    k1 = k[1],
    k2 = k[2],
    ss = ss,
    x  = xstar,
    p_war = p_war[x == xstar],
    war = war,
    utility = max(utilities)
  )
}


# tribute function --------------------------------------------------------

tr <- function(n, s) {
  Th <- n
  z  <- rexp(1, .5)
  th <- (Th - z) * sqrt((s[1] - s[2])^2)
  data.frame(Th, th)
}

# bargaining with and without hierarchy -----------------------------------

h <- function(k, ss, kh = .5, u = .5, hr = T, n, s) {
  if(hr) {
    k  <- k + c(0, kh)
    ss <- ss * (1 - u)
  }
  out <- b(k, ss)
  if(hr) {
    out$utility <- out$utility - tr(n, s)$th
  }
  out
}



# choice function ---------------------------------------------------------

run_sim <- function(data) {
  data$war <- 0
  data$utility <- 0
  for(i in 1:nrow(data)) {
    idata <- data[i, ]
    jdata <- data[-i, ]
    out <- list()
    for(j in 1:nrow(jdata)) {
      dispute <- d(
        r = c(idata$r,
              jdata$r[j]),
        s = c(idata$s,
              jdata$s[j])
      )
      if(dispute == 1) {
        out[[j]] <- h(
          k  = c(idata$k, jdata$k[j]),
          ss = jdata$s[j],
          hr = idata$hm > 0,
          n  = length(data),
          s  = c(idata$s, data$s[data$hl == idata$hm])
        )[c(5, 7)]
      } else {
        out[[j]] <- data.frame(p_war = 0, utility = 1)
      }
    }
    iout <- dplyr::bind_rows(out)
    iout <- data.frame(
      war = mean(iout$p_war),
      utility = sum(iout$utility)
    )
    data$war[i] <- iout$war
    data$utility[i] <- iout$utility
  }
  data
}


# main simulation function ------------------------------------------------

main_sim <- function(data, hs = 2) {
  ## choose hierarchs
  data |>
    dplyr::arrange(k) -> data
  data$hl <- 0
  data$hl[1:hs] <- 1:hs
  
  ## for each hierarch and under anarchy run the system
  out <- list()
  for(i in 1:(hs + 1)) {
    sdt <- data
    sdt$hm <- i - 1
    sdt$hm[1:hs] <- 1:hs
    out[[i]] <- run_sim(sdt)
  }
  
  dplyr::bind_rows(out) |>
    dplyr::group_by(id) |>
    dplyr::mutate(maxu = utility == max(utility)) |>
    dplyr::ungroup() |>
    dplyr::filter(maxu) |>
    dplyr::group_by(id) |>
    dplyr::summarize(
      across(everything(), max)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-maxu)
}

