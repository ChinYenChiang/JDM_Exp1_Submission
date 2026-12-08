# Retained from LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/estimate_linear_calculator.R; see docs/SOURCE_MANIFEST.csv and the author review diffs.
source("LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/threshold_functions.R")
source("LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/policy_efficiency_functions.R")
NearOptimalPercentage_Calculator <- function(
  mu,
  sigma,
  tolerance_opt_DiffPercent = 0.03,
  tolerance_BestLTM_DiffPercent = 0.02,
  ADAPT_GRID = TRUE,
  SURFACE_PLOT = FALSE,
  PLOTPATH = "LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/example",
  ConditionName = "Example"
){
  N <- length(mu)
  library(dplyr)
  if (ADAPT_GRID == TRUE) {
    alpha_grid <- seq(min(mu)-2*sigma, max(mu), length.out = 100) # JC's Note: when N = 10 and the mu_t is stationary across steps, the optimal threshold at the first step equals $mu - 1.222668 * sigma$. The grid range should cover this value. `(optimal_thresholds(rep(500, N), sigma)[1]-500)/sigma`
    beta_grid <- seq(0, 100, length.out = 100) 
  } else {
    alpha_grid <- seq(500, 1000, length.out = 100)
    beta_grid <- seq(0, 100, length.out = 100)
  }
  
  C_opt <- expected_cost(optimal_thresholds(mu, sigma), mu, sigma)

  starts <- expand.grid(alpha = c(min(mu)-2*sigma, min(mu)-sigma, min(mu)), beta = c(0, (max(mu)-min(mu))/N, max(mu)-min(mu)+2*sigma))
  Nstarts <- nrow(starts)
  fits <- data.frame(alpha = rep(NA, Nstarts), beta = rep(NA, Nstarts), cost = rep(NA, Nstarts))
  for (s in 1:Nstarts) {
    fit <- optim(c(starts$alpha[s], starts$beta[s]), linear_cost, mu = mu, sigma = sigma,
                method = "L-BFGS-B", lower = c(min(mu)-2*sigma, 0), upper = c(min(mu), 200))
    fits$alpha[s] <- fit$par[1]
    fits$beta[s] <- fit$par[2]
    fits$cost[s] <- fit$value
  }
  best <- fits[which.min(fits$cost), ]

  surface <- expand.grid(alpha = alpha_grid, beta = beta_grid)
  surface$cost <- NA
  for (g in 1:nrow(surface)) {
    surface$cost[g] <- linear_cost(c(surface$alpha[g], surface$beta[g]), mu, sigma)
  }
  surface$loss <- surface$cost - C_opt
  surface$loss_optDiffPercent <- (surface$cost - C_opt) / C_opt
  surface$BestLTM_DiffPercent <- (surface$cost - best$cost) / best$cost
  if (SURFACE_PLOT == TRUE) {
    library(ggplot2)
    p <- ggplot(surface, aes(x = alpha, y = beta, z = loss_optDiffPercent)) +
    geom_contour_filled(breaks = c(0, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.4, 0.8, Inf)) +
    geom_point(data = best, aes(x = alpha, y = beta), inherit.aes = FALSE,
              shape = 4, size = 3) +
    labs(x = expression(alpha ~ "(initial threshold)"),
        y = expression(beta ~ "(increase per week)"),
        fill = "Loss vs optimal (%)",
        title = paste0("Linear rule cost vs optimal", " - ", ConditionName)) +
    theme_classic(base_size = 13)
    ggsave(paste0(PLOTPATH, "Diff_Optimal", ".png"), plot = p, width = 7, height = 5)

    p <- ggplot(surface, aes(x = alpha, y = beta, z = BestLTM_DiffPercent)) +
    geom_contour_filled(breaks = c(0, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.4, 0.8, Inf)) +
    geom_point(data = best, aes(x = alpha, y = beta), inherit.aes = FALSE,
              shape = 4, size = 3) +
    labs(x = expression(alpha ~ "(initial threshold)"),
        y = expression(beta ~ "(increase per week)"),
        fill = "Loss vs best LTM (%)",
        title = paste0("Linear rule cost vs best LTM", " - ", ConditionName)) +
    theme_classic(base_size = 13)
    ggsave(paste0(PLOTPATH, "Diff_BestLTM", ".png"), plot = p, width = 7, height = 5)
  }
  near_optimal_optDiffPercent <- surface %>% filter(loss_optDiffPercent < tolerance_opt_DiffPercent)
  near_optimal_BestLTM_DiffPercent <- surface %>% filter(BestLTM_DiffPercent < tolerance_BestLTM_DiffPercent)

  near_optimal_optDiffPercent_percentage <- nrow(near_optimal_optDiffPercent) / nrow(surface)
  near_optimal_BestLTM_DiffPercent_percentage <- nrow(near_optimal_BestLTM_DiffPercent) / nrow(surface)

  resDF = data.frame(
    Optimal_Cost = C_opt,
    BestLTM_Cost = best$cost,
    Opt_DiffPercent_Tolerance = tolerance_opt_DiffPercent,
    BestLTM_DiffPercent_Tolerance = tolerance_BestLTM_DiffPercent,
    Near_Optimal_Percentage = near_optimal_optDiffPercent_percentage,
    Near_BestLTM_Percentage = near_optimal_BestLTM_DiffPercent_percentage
  )
  return(resDF)
}
