# Retained from BayesFactor/ModelRecovery/modelRecovery_dataPrep_BeforeRunLogMarginalLikelihood.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
dir.create("ModelRecovery/results/jagsDataList", recursive = TRUE, showWarnings = FALSE)
dir.create("ModelRecovery/results/EachSsPosteriorSampleStorage", recursive = TRUE, showWarnings = FALSE)
library(coda)
library(doParallel)
library(foreach)
library(dplyr)
library(bridgesampling)

pos_sample_DF = data.table::fread("ModelRecovery/results/SuperBigPosteriorSample_20261208_FullRun.csv")
fullSsDataFrame <-  rbind(
    read.csv("ModelRecovery/SimData/FakeData_LinearThresholdModel.csv"),
    read.csv("ModelRecovery/SimData/FakeData_IndependentThresholdModel.csv"),
    read.csv("ModelRecovery/SimData/FakeData_FutureGistModel.csv"),
    read.csv("ModelRecovery/SimData/FakeData_FixedLinearThresholdModel.csv"),
    read.csv("ModelRecovery/SimData/FakeData_ContaminantModel.csv")
)

names(fullSsDataFrame)[names(fullSsDataFrame) == "FakeDataId"] <- "SubjectID"
names(fullSsDataFrame)[names(fullSsDataFrame) == "RandomDecision"] <- "SsChoice"
names(fullSsDataFrame)[names(fullSsDataFrame) == "BestFutureEV"] <- "BestFutureDistEV"
names(fullSsDataFrame)[names(fullSsDataFrame) == "MaxBestFutureDistance"] <- "MaxBestFutureDistDistance"

fullSsDataFrame <- fullSsDataFrame %>%
  dplyr::mutate(Condition = sapply(strsplit(SequenceId, "_"), function(x) x[1]))
fullSsDataFrame = fullSsDataFrame %>% filter(!is.na(SsChoice))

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
        MaxBestFutureDistDistance = SsModelingData$MaxBestFutureDistDistance
    )
    return(data_list)
}

for (CurrentSsId in unique(fullSsDataFrame$SubjectID)) {
    jagsData = jagsDataCreator(CurrentSsId, fullSsDataFrame)
    saveRDS(jagsData, file = paste0("ModelRecovery/results/jagsDataList/JagsData_SsId_", CurrentSsId, ".rds"))
    PostParam_DF = pos_sample_DF %>% filter(SsId == CurrentSsId)
    saveRDS(PostParam_DF, file = paste0("ModelRecovery/results/EachSsPosteriorSampleStorage/PostParam_SsId_", CurrentSsId, ".rds"))
}
