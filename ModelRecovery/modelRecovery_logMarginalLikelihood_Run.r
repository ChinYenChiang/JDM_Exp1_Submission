# Retained from BayesFactor/ModelRecovery/modelRecovery_logMarginalLikelihood_Run.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
TestRun = FALSE
library(coda)
library(doParallel)
library(foreach)
library(dplyr)
library(bridgesampling)

source("JAGSModelFitParticipants/log_posterior_functions.r")

jagsDataImporter = function(SsId) {
    jagsData = readRDS(paste0("ModelRecovery/results/jagsDataList/JagsData_SsId_", SsId, ".rds"))
    return(jagsData)
}

posteriorSampleImporter = function(SsId) {
    postParam_DF = readRDS(paste0("ModelRecovery/results/EachSsPosteriorSampleStorage/PostParam_SsId_", SsId, ".rds"))
    return(postParam_DF)
}

logMarginalLikelihoodHelper = function(model_file, param_list, fullSsDF, SsId, lowerBound, upperBound, log_posterior_func, model_name = "Undefined") {
    currentSsId = SsId
    modelingDataList = fullSsDF

    if(model_name == "Undefined") {
        model_name = gsub(".txt", "", model_file)
    }

    Ss_post_sample_DF <- posteriorSampleImporter(SsId = SsId)
    
    condition = Ss_post_sample_DF$Condition[1]

    SsId_mcmc_list <- lapply(unique(Ss_post_sample_DF$Chain), function(chain_id) {
        chain_data <- Ss_post_sample_DF %>% 
            filter(Chain == !!chain_id) %>% 
            select(all_of(param_list))
        as.mcmc(as.matrix(chain_data))
    })
    names(SsId_mcmc_list) <- unique(Ss_post_sample_DF$Chain)
    SsId_mcmc_list <- as.mcmc.list(SsId_mcmc_list)

    if (length(lowerBound) != length(param_list) || length(upperBound) != length(param_list)) {
        stop("Length of lb and ub must match the length of param_list")
    }
    if (!all(names(lowerBound) == param_list) || !all(names(upperBound) == param_list)) {
        warning("Names of lb and ub do not match param_list. Setting names as param_list.")
        names(lowerBound) = param_list
        names(upperBound) = param_list
        print(lowerBound)
        print(upperBound)
    }

    bridge_result_normal = bridge_sampler(
        samples = as.matrix(SsId_mcmc_list), 
        data = modelingDataList,    
        log_posterior = log_posterior_func, 
        lb = lowerBound,
        ub = upperBound,
        silent = FALSE,
        method = "normal",
        repetitions = 3
    )
    bridge_result_warp3 = bridge_sampler(
        samples = as.matrix(SsId_mcmc_list), 
        data = modelingDataList,    
        log_posterior = log_posterior_func, 
        lb = lowerBound,
        ub = upperBound,
        silent = FALSE,
        method = "warp3",
        repetitions = 3
    )

    returnDF = data.frame(
        SsId = SsId, 
        model = model_name,
        logMarginalLikelihood_normal = median(bridge_result_normal$logml), 
        logMarginalLikelihood_warp3 = median(bridge_result_warp3$logml),
        logMarginalLikelihood_normal_min = error_measures(bridge_result_normal)$min,
        logMarginalLikelihood_normal_max = error_measures(bridge_result_normal)$max,
        logMarginalLikelihood_normal_IQR = error_measures(bridge_result_normal)$IQR,
        logMarginalLikelihood_warp3_min = error_measures(bridge_result_warp3)$min,
        logMarginalLikelihood_warp3_max = error_measures(bridge_result_warp3)$max,
        logMarginalLikelihood_warp3_IQR = error_measures(bridge_result_warp3)$IQR
    )
    return(returnDF)
}
SsIdList = list.files("ModelRecovery/results/EachSsPosteriorSampleStorage")
SsIdList = gsub("PostParam_SsId_", "", SsIdList)
SsIdList = gsub(".rds", "", SsIdList)

if (TestRun) {
    SsIdList = sample(SsIdList, 20) # For testing purposes
}

n_cores = max(1L, parallel::detectCores()-8)
CoreLimitByRAM = floor(as.numeric((benchmarkme::get_ram())/as.numeric(pryr::mem_used())))-1 

cl <- makeCluster(n_cores)
registerDoParallel(cl)

BigList = foreach(SsId = SsIdList, .combine = rbind, .packages = c("coda", "dplyr", "bridgesampling")) %dopar% {
    res_logMarginalLiklihood = NULL

    tempList = logMarginalLikelihoodHelper(
        model_file = "LTMjagsModel.txt",
        param_list = LTM_param_list,
        fullSsDF = jagsDataImporter(SsId = SsId),
        SsId = SsId,
        lowerBound = lb_LTM,
        upperBound = ub_LTM,
        log_posterior_func = log_posterior_LTM,
        model_name = "Linear Threshold Model"
    )
    res_logMarginalLiklihood = rbind(res_logMarginalLiklihood, tempList)

    tempList = logMarginalLikelihoodHelper(
        model_file = "VVMjagsModel.txt",
        param_list = VVM_param_list,
        fullSsDF = jagsDataImporter(SsId = SsId),
        SsId = SsId,
        lowerBound = lb_VVM,
        upperBound = ub_VVM,
        log_posterior_func = log_posterior_VVM,
        model_name = "Variable Value Model"
    )
    res_logMarginalLiklihood = rbind(res_logMarginalLiklihood, tempList)
    tempList = logMarginalLikelihoodHelper(
        model_file = "FarBestFutureGistModel.txt",
        param_list = Far_FGM_param_list,
        fullSsDF = jagsDataImporter(SsId = SsId),
        SsId = SsId,
        lowerBound = lb_Far_FGM,
        upperBound = ub_Far_FGM,
        log_posterior_func = log_posterior_Far_FGM,
        model_name = "Far Future Gist Model"
    )
    res_logMarginalLiklihood = rbind(res_logMarginalLiklihood, tempList)

    tempList = logMarginalLikelihoodHelper(
        model_file = "ContaminantjagsModel.txt",
        param_list = ContaminantModel_param_list,
        fullSsDF = jagsDataImporter(SsId = SsId),
        SsId = SsId,
        lowerBound = lb_ContaminantModel,
        upperBound = ub_ContaminantModel,
        log_posterior_func = log_posterior_ContaminantModel,
        model_name = "Contaminant Model"
    )
    res_logMarginalLiklihood = rbind(res_logMarginalLiklihood, tempList)

    tempList = logMarginalLikelihoodHelper(
        model_file = "F_LTMjagsModel_DbetaPrior.txt",
        param_list = F_LTM_dbeta_param_list,
        fullSsDF = jagsDataImporter(SsId = SsId),
        SsId = SsId,
        lowerBound = lb_F_LTM_dbeta,
        upperBound = ub_F_LTM_dbeta,
        log_posterior_func = log_posterior_F_LTM_dbeta,
        model_name = "Fixed then Linear Threshold Model with beta Prior"
    )
    res_logMarginalLiklihood = rbind(res_logMarginalLiklihood, tempList)

    return(res_logMarginalLiklihood)
}
stopCluster(cl)

Today = "2026-12-08"

if (TestRun) {
    Today = paste0(Today, "_TestRun")
}
data.table::fwrite(BigList, paste0("ModelRecovery/results/LogMarginalLikelihood_AllModels_FakeData_", Today, ".csv"))
