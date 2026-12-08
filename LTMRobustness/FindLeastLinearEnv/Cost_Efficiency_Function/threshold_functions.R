# Retained from adhoc/FindLeastLinearEnv/Cost_Efficiency_Function/threshold_functions.R; see docs/SOURCE_MANIFEST.csv and the author review diffs.
expected_cost <- function(tau, mu, sigma) {
  N <- length(mu)
  if (N == 1) return(mu[1])
  W <- mu[N]                                   # W_N: forced to buy
  for (t in (N - 1):1) {
    z <- (tau[t] - mu[t]) / sigma 
    buy_part <- mu[t] * pnorm(z) - sigma * dnorm(z)   # E[X_t ; X_t < tau_t], i.e., [X_t | X_t < tau_t] * P(X_t < tau_t)
    W <- buy_part + (1 - pnorm(z)) * W                # W_t, expected cost if following threshold policy from t and continuing the search
  }
  return(W)
}
expected_cost_noisy <- function(tau, mu, sigma, gamma) {
  N <- length(mu)
  W <- mu[N]
  for (t in (N - 1):1) {
    integrand <- function(x) {
      p_buy <- 1 / (1 + exp(-gamma * (tau[t] - x)))
      dnorm(x, mu[t], sigma) * p_buy * (x - W)
    }
    W <- W + integrate(integrand, mu[t] - 8 * sigma, mu[t] + 8 * sigma)$value
  }
  return(W)
}

optimal_thresholds <- function(mu, sigma) {
  N <- length(mu)
  V <- rep(NA, N)
  V[N] <- mu[N]
  for (t in (N - 1):1) {
    z <- (V[t + 1] - mu[t]) / sigma
    V[t] <- mu[t] * pnorm(z) - sigma * dnorm(z) + (1 - pnorm(z)) * V[t + 1]
  }
  return(V[2:N])                 # tau_1 ... tau_{N-1}
}

linear_thresholds <- function(alpha, beta, N) {
  return(alpha + beta * (1:(N - 1) - 1))
}

linear_cost <- function(x, mu, sigma) {
  names(x) <- c("alpha", "beta")
  tau <- linear_thresholds(x["alpha"], x["beta"], length(mu))
  return(expected_cost(tau, mu, sigma))
}
