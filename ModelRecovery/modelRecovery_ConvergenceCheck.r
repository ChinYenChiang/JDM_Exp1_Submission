# Retained from BayesFactor/ModelRecovery/modelRecovery_ConvergenceCheck.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(dplyr)
library(coda)
pos_sample_DF = data.table::fread("ModelRecovery/results/SuperBigPosteriorSample_20261208_FullRun.csv")
SsIdList = unique(pos_sample_DF$SsId)

Param_convergence_summary_DF = NULL
Param_convergence_summary_DF <- do.call(rbind, lapply(SsIdList, function(SsId) {
    print(SsId)
    Ss_post_sample_DF <- pos_sample_DF %>% filter(SsId == !!SsId)
    condition = Ss_post_sample_DF$Condition[1]

    param_data <- as.matrix(Ss_post_sample_DF %>% 
        select(-Chain, -SsId, -Condition, -Steps))
    Ss_MAP_estimates <- apply(param_data, 2, function(x) {
        dens <- density(x)
        dens$x[which.max(dens$y)]
    })
    
    Ss_posterior_mean <- colMeans(param_data)
    
    SsId_mcmc_list <- lapply(unique(Ss_post_sample_DF$Chain), function(chain_id) {
        chain_data <- Ss_post_sample_DF %>% 
            filter(Chain == !!chain_id) %>% 
            select(-Chain, -SsId, -Condition, -Steps)
        as.mcmc(as.matrix(chain_data))
    })
    names(SsId_mcmc_list) <- unique(Ss_post_sample_DF$Chain)
    SsId_mcmc_list <- as.mcmc.list(SsId_mcmc_list)
    
    SsId_posteriors_quantile <- summary(SsId_mcmc_list)$quantiles
    GR = matrix(NA, nrow = nvar(SsId_mcmc_list), ncol = 2)
    rownames(GR) <- colnames(SsId_mcmc_list[[1]])
    for (v in 1:nvar(SsId_mcmc_list)) {
        GR[v,] <- gelman.diag(SsId_mcmc_list[,v])$psrf
    }

    ESS = effectiveSize(SsId_mcmc_list)

    res = data.frame(
        SsId = SsId, 
        condition = condition,
        parameter = rownames(SsId_posteriors_quantile),
        MAP = Ss_MAP_estimates, 
        posterior_mean = Ss_posterior_mean,
        SsId_posteriors_quantile,
        GR_point_estimate = GR[,1],
        GR_upper_CI = GR[,2],
        row.names = NULL
    )
    res$ESS = ESS[res$parameter]
    return(res)
}))

data.table::fwrite(Param_convergence_summary_DF, "ModelRecovery/results/fakeData_ParamConvergenceSummary.csv")
