# Retained from LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/policy_efficiency_functions.R; see docs/SOURCE_MANIFEST.csv and the author review diffs.
efficiency <- function(C, C_ref, C_opt) (C_ref - C) / (C_ref - C_opt)
comparisonTableCreator = function(mu, sigma, gamma_noise) {
  source("LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/threshold_functions.R")
  N = length(mu)
  tau_opt <- optimal_thresholds(mu, sigma)
  C_opt <- expected_cost(tau_opt, mu, sigma)

  C_random <- mean(mu)             # stop at a uniformly random week
  C_timing <- min(mu)              # buy at the best expected week regardless of price
  C_lowest <- expected_cost(linear_thresholds(min(mu), 0, N), mu, sigma)  # use the lowest mean as one threshold across all weeks
  C_lowest_noisy <- expected_cost_noisy(linear_thresholds(min(mu), 0, N), mu, sigma, gamma_noise) 

  week <- 1:(N - 1)
  ls_fit <- lm(tau_opt ~ I(week - 1))
  tau_ls <- linear_thresholds(coef(ls_fit)[1], coef(ls_fit)[2], N)
  C_ls_LM <- expected_cost(tau_ls, mu, sigma)
  C_ls_LM_noisy <- expected_cost_noisy(tau_ls, mu, sigma, gamma_noise)

  best_linear <- optim(c(800, 20), linear_cost, mu = mu, sigma = sigma,
                      method = "L-BFGS-B", lower = c(300, 0), upper = c(1600, 200))
  tau_best <- linear_thresholds(best_linear$par[1], best_linear$par[2], N)
  C_best_LM <- best_linear$value
  C_best_LM_noisy <- expected_cost_noisy(tau_best, mu, sigma, gamma_noise)

  C_opt_noisy <- expected_cost_noisy(tau_opt, mu, sigma, gamma_noise)

  results <- data.frame(
    policy = c("optimal", "LeastSquare linear", "bestEV linear", "optimal + noise", "LeastSquare linear + noise", "bestEV linear + noise", "OneThreshold: lowestMu", "OneThreshold: lowestMu + noise", "timing", "random"),
    cost = c(C_opt, C_ls_LM, C_best_LM, C_opt_noisy, C_ls_LM_noisy, C_best_LM_noisy, C_lowest, C_lowest_noisy, C_timing, C_random)
  )
  results$loss <- results$cost - C_opt
  results$loss_EnvSD_ratio <- results$loss / sigma
  results$eff_lowest <- efficiency(results$cost, C_lowest, C_opt)
  results$eff_timing <- efficiency(results$cost, C_timing, C_opt)
  results$eff_random <- efficiency(results$cost, C_random, C_opt)
  
  res = list(results = results, tau_opt = tau_opt, tau_lm_ls = tau_ls, tau_lm_best = tau_best)
  return(res)
}
