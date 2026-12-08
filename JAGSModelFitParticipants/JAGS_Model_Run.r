# Retained from BayesFactor/JAGS_Model_Run.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(rjags)
library(doParallel)
library(foreach)
library(dplyr)
library(bridgesampling)

nChains = 4
nAdaptSteps = 3000
nBurninSteps = 3000
nStepsEachChain = 6000

fullSsDataFrame <- read.csv("ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv")


increaseTroughSsList = unique(fullSsDataFrame[fullSsDataFrame$Condition == "increasTrough", "SubjectID"])
increaseTroughSsList = increaseTroughSsList[increaseTroughSsList!="OptimalStrategy_increasTrough"]
decreaseTroughSsList = unique(fullSsDataFrame[fullSsDataFrame$Condition == "decreasTrough", "SubjectID"])
decreaseTroughSsList = decreaseTroughSsList[decreaseTroughSsList!="OptimalStrategy_decreasTrough"]

source("JAGSModelFitParticipants/log_posterior_functions.r")

jagsDataCreator = function(SsId, fullSsDF) {
    SsModelingData = fullSsDF %>% filter(SubjectID == SsId & Step < 10) %>%
    filter(!is.na(SsChoice))
    data_list = list(
        response = ifelse(SsModelingData$SsChoice == "b", 1, 0),
        Price = SsModelingData$Price,
        Step = SsModelingData$Step,
        nSteps = 10,
        NDecisions = nrow(SsModelingData),
        PriceMin = 300,
        PriceMax = 1600,
        BestFutureDistEV = SsModelingData$BestFutureDistEV,
        BestFutureDistDistance = SsModelingData$BestFutureDistDistance,
        MaxBestFutureDistDistance = SsModelingData$MaxBestFutureDistDistance
    )
    return(data_list)
}

run_jags_model_single_v2 = function(model_file, param_list, data_list, nChains, nAdaptSteps, nBurninSteps, nStepsEachChain) {
    model = jags.model(file = model_file, data = data_list, n.chains = nChains, n.adapt = nAdaptSteps, quiet = TRUE)
    update(model, nBurninSteps)
    model_samples = coda.samples(model, variable.names = param_list, n.iter = nStepsEachChain)
    return(model_samples)
}

SsIdList = unique(fullSsDataFrame$SubjectID)

SsId_Condition_dict = list()
for(i in 1:length(SsIdList)){
    SsId_Condition_dict[as.character(SsIdList[i])] = fullSsDataFrame %>% 
        filter(SubjectID == SsIdList[i]) %>%
        slice(1) %>%
        pull(Condition)
}

n_cores = max(1L, parallel::detectCores()-4)
cl <- makeCluster(n_cores)
registerDoParallel(cl)

BigList = foreach(SsId = SsIdList, .combine = rbind, .packages = c("rjags", "dplyr", "bridgesampling")) %dopar% {

    res_jags.object_DF = data.frame(
        SsId = SsId,
        Condition = SsId_Condition_dict[[as.character(SsId)]],
        Chain = rep(1:nChains, each = nStepsEachChain),
        Steps = rep(1:nStepsEachChain, nChains)
    )
    dataList = jagsDataCreator(SsId, fullSsDataFrame)

    temp = run_jags_model_single_v2(
        model_file = "jagsModels/LTMjagsModel.txt",
        param_list = LTM_param_list,
        data_list = dataList,
        nChains = nChains,
        nAdaptSteps = nAdaptSteps,
        nBurninSteps = nBurninSteps,
        nStepsEachChain = nStepsEachChain
    )
    tempDF = NULL
    for(i in 1:nChains){
        tempDF = rbind(tempDF, as.data.frame(temp[[i]]))
    }
    res_jags.object_DF = cbind(res_jags.object_DF, tempDF)
    
    tempDF = NULL

    temp = run_jags_model_single_v2(
        model_file = "jagsModels/VVMjagsModel.txt",
        param_list = VVM_param_list,
        data_list = dataList,
        nChains = nChains,
        nAdaptSteps = nAdaptSteps,
        nBurninSteps = nBurninSteps,
        nStepsEachChain = nStepsEachChain#,
    )
    tempDF = NULL
    for(i in 1:nChains){
        tempDF = rbind(tempDF, as.data.frame(temp[[i]]))
    }
    
    res_jags.object_DF = cbind(res_jags.object_DF, tempDF)

    temp = run_jags_model_single_v2(
        model_file = "jagsModels/FarBestFutureGistModel.txt",
        param_list = Far_FGM_param_list,
        data_list = dataList,
        nChains = nChains,
        nAdaptSteps = nAdaptSteps,
        nBurninSteps = nBurninSteps,
        nStepsEachChain = nStepsEachChain#,
    )
    tempDF = NULL
    for(i in 1:nChains){
        tempDF = rbind(tempDF, as.data.frame(temp[[i]]))
    }
    res_jags.object_DF = cbind(res_jags.object_DF, tempDF)

    temp = run_jags_model_single_v2(
        model_file = "jagsModels/ContaminantjagsModel.txt",
        param_list = ContaminantModel_param_list,
        data_list = dataList,
        nChains = nChains,
        nAdaptSteps = nAdaptSteps,
        nBurninSteps = nBurninSteps,
        nStepsEachChain = nStepsEachChain#,
    )
    tempDF = NULL
    for(i in 1:nChains){
        tempDF = rbind(tempDF, as.data.frame(temp[[i]]))
    }
    res_jags.object_DF = cbind(res_jags.object_DF, tempDF)

    temp = run_jags_model_single_v2(
        model_file = "jagsModels/F_LTMjagsModel_DbetaPrior.txt",
        param_list = F_LTM_dbeta_param_list,
        data_list = dataList,
        nChains = nChains,
        nAdaptSteps = nAdaptSteps,
        nBurninSteps = nBurninSteps,
        nStepsEachChain = nStepsEachChain#,
    )
    tempDF = NULL
    for(i in 1:nChains){
        tempDF = rbind(tempDF, as.data.frame(temp[[i]]))
    }
    res_jags.object_DF = cbind(res_jags.object_DF, tempDF)

    return(res_jags.object_DF)
}
stopCluster(cl)

if(!dir.exists("JAGSModelFitParticipants/results")){
    dir.create("JAGSModelFitParticipants/results")
}
data.table::fwrite(BigList, "JAGSModelFitParticipants/results/SuperBigPosteriorSample_20260701.csv")

data.table::fwrite(BigList[1:30000,], "JAGSModelFitParticipants/results/SuperBigPosteriorSample_Preview_20260701.csv")
