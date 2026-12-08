# Retained from BayesFactor/ModelRecovery/modelRecovery_fakeDataGenerator.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(jsonlite)
library(dplyr)
library(tidyr)
library(coda)
posteriorSamples <- data.table::fread("JAGSModelFitParticipants/results/SuperBigPosteriorSample_20260701.csv")
posteriorSamples <- posteriorSamples %>%
  filter(SsId != "OptimalStrategy_increasTrough" & SsId != "OptimalStrategy_decreasTrough")
Bound_Deterministic <- quantile(unlist(posteriorSamples[,c("LTM_beta","VVM_beta","Far_FGM_beta","F_LTM_dbeta_beta")]), probs = c(0.025, 0.975))
gamma_bounds <- data.frame(
    lower = Bound_Deterministic[1],
    upper = Bound_Deterministic[2],
    n_participants = length(unique(posteriorSamples$SsId)),
    n_samples_per_parameter = nrow(posteriorSamples),
    n_parameters = 4
)
rm(posteriorSamples)
rm(Bound_Deterministic)
LowerBound_Deterministic_ForSimulation <- gamma_bounds$lower[1]
UpperBound_Deterministic_ForSimulation <- gamma_bounds$upper[1]
set.seed(42) # Set a random seed for reproducibility
source("ExperimentPrograms/trialGeneration/sineWaveFunctions.R")
nSteps = 10

Positions = (1:nSteps)

starting = 1000

increasTroughMuList = increasTroughMuFunc(Positions, seq_len = nSteps) # Create Mean value at each position
increasTroughMuList = round(increasTroughMuList, 5)
decreasTroughMuList = decreasTroughMuFunc(Positions, seq_len = nSteps) # Create reverse pattern Mean value at each position
decreasTroughMuList = round(decreasTroughMuList, 5)
increasTroughSDList = rep(max(abs(increasTroughMuList-starting)), nSteps) # Create standard deviation at each position
decreasTroughSDList = rep(max(abs(decreasTroughMuList-starting)), nSteps) # Create reverse pattern standard deviation at each position

UpperBound_Threshold_ForSimulation = round(max(increasTroughMuList) + 2*max(increasTroughSDList)) 
LowerBound_Threshold_ForSimulation = round(min(decreasTroughMuList) - 2*max(decreasTroughSDList))

N_Sim_Bymodel = 300

Threshold_Checker = function(ThresholdList, maximum, minimum){
    if(any(ThresholdList > maximum) | any(ThresholdList < minimum)){
        return(FALSE)
    } else {
        return(TRUE)
    }
}
FGM_Threshold_Maker = function(Slope, muList){
    nSteps = length(muList)
    FarBestDistance_HashMap = NULL
    FarBestMu_HashMap = NULL
    for(i in 1:(nSteps-1)){
        remainMuList = muList[(i+1):nSteps]
        FarBestMu_HashMap = c(FarBestMu_HashMap, min(remainMuList))
        FarBestDistance_HashMap = c(FarBestDistance_HashMap, max(which(remainMuList == min(remainMuList))))
    }
    resThreshold = Slope*FarBestDistance_HashMap + FarBestMu_HashMap
    return(resThreshold)
}
pos_sample_DF_randomSet = NULL
for(i in 1:N_Sim_Bymodel){
    tempRow = data.frame(
        FakeDataId = paste0("fake_", i)
    )
    LTM_OKAY = FALSE
    while(!LTM_OKAY){
        tmpThresholdList = NULL
        LTM_EndPoints = NULL
        LTM_beta = runif(1, min = LowerBound_Deterministic_ForSimulation, max = UpperBound_Deterministic_ForSimulation)
        LTM_EndPoints = sort(runif(2, min = LowerBound_Threshold_ForSimulation, max = UpperBound_Threshold_ForSimulation))
        LTM_initialThreshold = LTM_EndPoints[1]
        LTM_slopeofThreshold = (LTM_EndPoints[2] - LTM_initialThreshold)/(nSteps-2)
        if(LTM_slopeofThreshold < 0){
            next
        }
        tmpThresholdList = LTM_initialThreshold + (0:(nSteps-2))*LTM_slopeofThreshold
        LTM_OKAY = Threshold_Checker(tmpThresholdList, UpperBound_Threshold_ForSimulation, LowerBound_Threshold_ForSimulation)
        tmpThresholdList = NULL
        LTM_EndPoints = NULL
    }
    tempRow$LTM_beta = LTM_beta
    tempRow$LTM_initialThreshold = LTM_initialThreshold
    tempRow$LTM_slopeofThreshold = LTM_slopeofThreshold
    VVM_OKAY = FALSE
    while(!VVM_OKAY){
        tmpThresholdList = NULL
        VVM_EndPoints = NULL
        VVM_beta = runif(1, min = LowerBound_Deterministic_ForSimulation, max = UpperBound_Deterministic_ForSimulation)
        VVMtau = runif(nSteps-1, min = LowerBound_Threshold_ForSimulation, max = UpperBound_Threshold_ForSimulation)
        tmpThresholdList = VVMtau
        VVM_OKAY = Threshold_Checker(tmpThresholdList, UpperBound_Threshold_ForSimulation, LowerBound_Threshold_ForSimulation)
        tmpThresholdList = NULL
        VVM_EndPoints = NULL
    }
    tempRow$VVM_beta = VVM_beta
    tempRow[,paste0("VVMtau[", 1:(nSteps-1), "]")] = VVMtau

    FGM_OKAY = FALSE
    while(!FGM_OKAY){
        tmpThresholdList = NULL
        Far_FGM_slope = NULL
        Far_FGM_beta = runif(1, min = LowerBound_Deterministic_ForSimulation, max = UpperBound_Deterministic_ForSimulation)
        Far_FGM_slope = runif(1, min = -200, max = 0)
        tmpThresholdList = FGM_Threshold_Maker(Far_FGM_slope, muList = increasTroughMuList)
        tmpThresholdList = c(tmpThresholdList, FGM_Threshold_Maker(Far_FGM_slope, muList = decreasTroughMuList))
        FGM_OKAY = Threshold_Checker(tmpThresholdList, UpperBound_Threshold_ForSimulation, LowerBound_Threshold_ForSimulation)

        tmpThresholdList = NULL
    }
    tempRow$Far_FGM_beta = Far_FGM_beta
    tempRow$Far_FGM_slope = Far_FGM_slope

    tempRow$ContaminantTau = rbeta(1, shape1 = 1, shape2 = 1)

    F_LTM_dbeta_OKAY = FALSE
    while(!F_LTM_dbeta_OKAY){
        tmpThresholdList = NULL
        F_LTM_dbeta_EndPoints = NULL
        F_LTM_dbeta_beta = runif(1, min = LowerBound_Deterministic_ForSimulation, max = UpperBound_Deterministic_ForSimulation)
        F_LTM_dbeta_EndPoints = sort(runif(2, min = LowerBound_Threshold_ForSimulation, max = UpperBound_Threshold_ForSimulation))
        
        F_LTM_dbeta_initialThreshold = F_LTM_dbeta_EndPoints[1]
        F_LTM_dbeta_period = rbeta(1, shape1 = 1, shape2 = 1)
        F_LTM_dbeta_CriticalStep = 1 + (nSteps-2)*F_LTM_dbeta_period

        F_LTM_dbeta_slopeofThreshold = (F_LTM_dbeta_EndPoints[2] - F_LTM_dbeta_initialThreshold)/((nSteps-1)-F_LTM_dbeta_CriticalStep)
        
        tmpThresholdList = F_LTM_dbeta_initialThreshold + (1:(nSteps-1)-F_LTM_dbeta_CriticalStep)*ifelse((1:(nSteps-1)) > F_LTM_dbeta_CriticalStep, 1, 0)*F_LTM_dbeta_slopeofThreshold

        F_LTM_dbeta_OKAY = Threshold_Checker(tmpThresholdList, UpperBound_Threshold_ForSimulation, LowerBound_Threshold_ForSimulation)
        tmpThresholdList = NULL
        F_LTM_dbeta_EndPoints = NULL
    }
    tempRow$F_LTM_dbeta_beta = F_LTM_dbeta_beta
    tempRow$F_LTM_dbeta_initialThreshold = F_LTM_dbeta_initialThreshold
    tempRow$F_LTM_dbeta_period = F_LTM_dbeta_period

    tempRow$F_LTM_dbeta_slopeofThreshold = F_LTM_dbeta_slopeofThreshold

    pos_sample_DF_randomSet = rbind(pos_sample_DF_randomSet, tempRow)
}

summary(pos_sample_DF_randomSet)
if(!dir.exists("ModelRecovery/SimData")) {
    dir.create("ModelRecovery/SimData")
}
write.csv(pos_sample_DF_randomSet, "ModelRecovery/SimData/ModelParameterForSimulation.csv", row.names = FALSE)

json_data = readLines("ExperimentPrograms/generateTrials_sineWave.js")

json_string = sub("allseqs = ", "", json_data)

parsed_data = fromJSON(json_string)
unlist(parsed_data$increasTrough[,"problem_id"])
increaseTroughPriceDF = data.frame(matrix(ncol = 10))
decreaseTroughPriceDF = data.frame(matrix(ncol = 10))
for (i in 1:nrow(parsed_data$increasTrough)) {
    increaseTroughPriceDF[i,] = parsed_data$increasTrough[[2]][[i]]
    decreaseTroughPriceDF[i,] = parsed_data$decreasTrough[[2]][[i]]
}
colnames(increaseTroughPriceDF) = paste0("week", 1:10)
colnames(decreaseTroughPriceDF) = paste0("week", 1:10)
increaseTroughPriceDF$SequenceId = unlist(parsed_data$increasTrough[,"problem_id"])
decreaseTroughPriceDF$SequenceId = unlist(parsed_data$decreasTrough[,"problem_id"])

increasePriceDF_forDecisionFunc = increaseTroughPriceDF %>%
    pivot_longer(cols = starts_with("week"), names_to = "Step", values_to = "Price") %>%
    mutate(Step = as.integer(sub("week", "", Step)))

decreasePriceDF_forDecisionFunc = decreaseTroughPriceDF %>%
    pivot_longer(cols = starts_with("week"), names_to = "Step", values_to = "Price") %>%
    mutate(Step = as.integer(sub("week", "", Step)))

DecisionFunc = function(Nsteps, threshold_step_DF, price_DF, deterministic, SourceModelName, SequenceMuList, SequenceSDList) {
    if (nrow(threshold_step_DF) != Nsteps) {
        stop("Number of rows in threshold_step_DF does not match Nsteps")
    }
    if (threshold_step_DF$Threshold[Nsteps] != Inf) {
        stop("The last element of threshold_step_DF$Threshold should be Inf")
    }
    if (!all(c("SequenceId", "Price", "Step") %in% colnames(price_DF))) {
        stop("price_DF must contain columns 'SequenceId', 'Price', and 'Step'")
    }
    if (max(price_DF$Step) != Nsteps) {
        stop("Max Step in price_DF does not match Nsteps")
    }
    if (length(SequenceMuList) != Nsteps | length(SequenceSDList) != Nsteps) {
        stop("Length of SequenceMuList or SequenceSDList does not match Nsteps")
    }
    BestFutureEV = c()
    MaxBestFutureDistance = c()
    for (i in 1:(Nsteps-1)) {
        BestFutureEV[i] = min(SequenceMuList[(i+1):Nsteps])
        MaxBestFutureDistance[i] = tail(which(SequenceMuList[(i+1):Nsteps]==min(SequenceMuList[(i+1):Nsteps])), 1)
    }
    BestFutureEV[Nsteps] = NA
    MaxBestFutureDistance[Nsteps] = NA
    resDF = price_DF
    
    resDF$Threshold = threshold_step_DF$Threshold[match(resDF$Step, threshold_step_DF$Step)]
    resDF$Deterministic = deterministic
    resDF$P_Stop = 1 / (1 + exp(-deterministic * (resDF$Threshold - resDF$Price)))

    RandomDecision = rbinom(length(resDF$P_Stop), 1, resDF$P_Stop)
    resDF$RandomDecision = RandomDecision
    resDF = resDF = resDF %>% 
        group_by(SequenceId) %>%
        mutate(FirstStopStep = min(ifelse(RandomDecision == 1, Step, Inf))) %>%
        mutate(BeforeFirstStopStep = ifelse(Step <= FirstStopStep, TRUE, FALSE))

    resDF$RandomDecision = ifelse(RandomDecision == 1, "b", "c") # b for buy, c for continue

    resDF$SourceModelName = SourceModelName

    resDF$BestFutureEV = BestFutureEV[resDF$Step]
    resDF$MaxBestFutureDistance = MaxBestFutureDistance[resDF$Step]

    return(resDF)
}
#
test_thresholds = data.frame(Step = 1:10, Threshold = c(50, 55, 60, 65, 70, 75, 80, 85, 90, Inf))
test_prices = data.frame(SequenceId = rep(1, 10), Step = 1:10, Price = c(60, 58, 55, 53, 50, 48, 45, 43, 40, 38))
test_deterministic = 0.5
test_result = DecisionFunc(10, test_thresholds, test_prices, test_deterministic, "TestModel", increasTroughMuList, increasTroughSDList)
head(test_result)

LinearThresholdPrediction = function(parameter_set_DF, Nsteps) {
    resDF = data.frame(
        FakeDataId = character(),
        param_Deterministic = numeric(),
        param_intercept = numeric(),
        param_slope = numeric(),
        Step = integer(),
        Threshold = numeric()
    )
    for (i in 1:nrow(parameter_set_DF)) {
        temp = data.frame(
            FakeDataId = rep(parameter_set_DF$FakeDataId[i], Nsteps),
            param_Deterministic = rep(parameter_set_DF$LTM_beta[i], Nsteps),
            param_intercept = rep(parameter_set_DF$LTM_initialThreshold[i], Nsteps),
            param_slope = rep(parameter_set_DF$LTM_slopeofThreshold[i], Nsteps),
            Step = 1:Nsteps
        )
        temp$Threshold = temp$param_intercept + temp$param_slope * (temp$Step - 1)
        resDF = rbind(resDF, temp)
    }
    resDF$Threshold = ifelse(resDF$Step == Nsteps, Inf, resDF$Threshold)
    return(resDF)
}

Nsteps = 10
LinearThreshold_DF = LinearThresholdPrediction(pos_sample_DF_randomSet, Nsteps)
FakeData_DF_list = list()
for (i in 1:nrow(pos_sample_DF_randomSet)) {
    parameter_set = pos_sample_DF_randomSet[i, ]
    threshold_step_DF = LinearThreshold_DF %>%
        filter(FakeDataId == parameter_set$FakeDataId) %>%
        select(Step, Threshold)
    deterministic = parameter_set$LTM_beta
    SourceModelName = "Linear"
    fake_data_temp_increaseTrough = DecisionFunc(Nsteps, threshold_step_DF, increasePriceDF_forDecisionFunc, deterministic, SourceModelName, increasTroughMuList, increasTroughSDList)
    fake_data_temp_increaseTrough$Condition = "increasTrough"
    fake_data_temp_decreaseTrough = DecisionFunc(Nsteps, threshold_step_DF, decreasePriceDF_forDecisionFunc, deterministic, SourceModelName, decreasTroughMuList, decreasTroughSDList)
    fake_data_temp_decreaseTrough$Condition = "decreasTrough"
    
    fake_data_temp = rbind(fake_data_temp_increaseTrough, fake_data_temp_decreaseTrough)
    fake_data_temp$FakeDataId = paste0("Linear_", fake_data_temp$Condition, "_", parameter_set$FakeDataId)
    fake_data_temp = fake_data_temp %>%
        select(FakeDataId, Condition, everything())
    FakeData_DF_list[[i]] = fake_data_temp
}

FakeData_DF_LTM = do.call(rbind, FakeData_DF_list)
FakeData_DF_LTM = FakeData_DF_LTM %>%
    select(FakeDataId, Condition, everything())
Trimmed_FakeData_DF_LTM = FakeData_DF_LTM %>%
    filter(BeforeFirstStopStep == TRUE)
data.table::fwrite(Trimmed_FakeData_DF_LTM, "ModelRecovery/SimData/FakeData_LinearThresholdModel.csv")

Fixed_Linear_ThresholdPrediction = function(parameter_set_DF, Nsteps) {
    
    resDF = data.frame(
        FakeDataId = character(),
        param_Deterministic = numeric(),
        param_intercept = numeric(),
        param_criticalStep = numeric(),
        param_slope = numeric(),
        Step = integer(),
        Threshold = numeric()
    )
    for (i in 1:nrow(parameter_set_DF)) {
        temp = data.frame(
            FakeDataId = rep(parameter_set_DF$FakeDataId[i], Nsteps),
            param_Deterministic = rep(parameter_set_DF$F_LTM_dbeta_beta[i], Nsteps),
            param_intercept = rep(parameter_set_DF$F_LTM_dbeta_initialThreshold[i], Nsteps),
            param_criticalStep = rep(1 + (Nsteps-2) * parameter_set_DF$F_LTM_dbeta_period[i], Nsteps),
            param_slope = rep(parameter_set_DF$F_LTM_dbeta_slopeofThreshold[i], Nsteps),
            Step = 1:Nsteps
        )
        temp$Threshold = NA
        for(j in 1:Nsteps) {
            if (j > temp$param_criticalStep[1]) {
                temp$Threshold[j] = temp$param_intercept[1] + temp$param_slope[1] * (j - temp$param_criticalStep[1]) 
            } else {
                temp$Threshold[j] = temp$param_intercept[1]
            }
        }
        resDF = rbind(resDF, temp)
    }
    resDF$Threshold = ifelse(resDF$Step == Nsteps, Inf, resDF$Threshold)
    return(resDF)
}

Nsteps = 10
Fixed_Linear_Threshold_DF = Fixed_Linear_ThresholdPrediction(pos_sample_DF_randomSet, Nsteps)

FakeData_DF_list_FLTM = list()
for (i in 1:nrow(pos_sample_DF_randomSet)) {
    parameter_set = pos_sample_DF_randomSet[i, ]
    threshold_step_DF = Fixed_Linear_Threshold_DF %>%
        filter(FakeDataId == parameter_set$FakeDataId) %>%
        select(Step, Threshold)
    deterministic = parameter_set$F_LTM_dbeta_beta
    SourceModelName = "Fixed_Linear"

    fake_data_temp_increaseTrough = DecisionFunc(Nsteps, threshold_step_DF, increasePriceDF_forDecisionFunc, deterministic, SourceModelName, increasTroughMuList, increasTroughSDList)
    fake_data_temp_increaseTrough$Condition = "increasTrough"
    fake_data_temp_decreaseTrough = DecisionFunc(Nsteps, threshold_step_DF, decreasePriceDF_forDecisionFunc, deterministic, SourceModelName, decreasTroughMuList, decreasTroughSDList)
    fake_data_temp_decreaseTrough$Condition = "decreasTrough"
    fake_data_temp = rbind(fake_data_temp_increaseTrough, fake_data_temp_decreaseTrough)

    fake_data_temp$FakeDataId = paste0("FixedLinear_", fake_data_temp$Condition, "_", parameter_set$FakeDataId)
    
    fake_data_temp = fake_data_temp %>%
        select(FakeDataId, Condition, everything())

    FakeData_DF_list_FLTM[[i]] = fake_data_temp
}

FakeData_DF_FLTM = do.call(rbind, FakeData_DF_list_FLTM)
FakeData_DF_FLTM = FakeData_DF_FLTM %>%
    select(FakeDataId, everything())
Trimmed_FakeData_DF_FLTM = FakeData_DF_FLTM %>%
    filter(BeforeFirstStopStep == TRUE)
data.table::fwrite(Trimmed_FakeData_DF_FLTM, "ModelRecovery/SimData/FakeData_FixedLinearThresholdModel.csv")

Nsteps = 10
Increase_BestFutureEV = c()
Increase_MaxBestFutureDistance = c()
Decrease_BestFutureEV = c()
Decrease_MaxBestFutureDistance = c()
for (i in 1:(Nsteps-1)) {
    Increase_BestFutureEV[i] = min(increasTroughMuList[(i+1):Nsteps])
    Increase_MaxBestFutureDistance[i] = tail(which(increasTroughMuList[(i+1):Nsteps]==min(increasTroughMuList[(i+1):Nsteps])), 1)
    Decrease_BestFutureEV[i] = min(decreasTroughMuList[(i+1):Nsteps])
    Decrease_MaxBestFutureDistance[i] = tail(which(decreasTroughMuList[(i+1):Nsteps]==min(decreasTroughMuList[(i+1):Nsteps])), 1)
}

Increase_BestFutureEV[Nsteps] = NA
Increase_MaxBestFutureDistance[Nsteps] = NA
Decrease_BestFutureEV[Nsteps] = NA
Decrease_MaxBestFutureDistance[Nsteps] = NA

FutureGist_ThresholdPrediction = function(parameter_set_DF, Nsteps, Increase_BestFutureEV, Increase_MaxBestFutureDistance, Decrease_BestFutureEV, Decrease_MaxBestFutureDistance) {
    resDF = data.frame(
        FakeDataId = character(),
        Condition = character(),
        param_Deterministic = numeric(),
        param_slope = numeric(),
        Step = integer(),
        Threshold = numeric()
    )
    for (Cond in c("increasTrough", "decreasTrough")){
        for (i in 1:nrow(parameter_set_DF)) {
            temp = data.frame(
                FakeDataId = rep(parameter_set_DF$FakeDataId[i], Nsteps),

                Condition = rep(Cond, Nsteps),
                param_Deterministic = rep(parameter_set_DF$Far_FGM_beta[i], Nsteps),
                param_slope = rep(parameter_set_DF$Far_FGM_slope[i], Nsteps),
                Step = 1:Nsteps
            )
            if (temp$Condition[1] == "increasTrough") {
                temp$Threshold = Increase_BestFutureEV[temp$Step] + temp$param_slope * Increase_MaxBestFutureDistance[temp$Step]

            } else if (temp$Condition[1] == "decreasTrough") {
                temp$Threshold = Decrease_BestFutureEV[temp$Step] + temp$param_slope * Decrease_MaxBestFutureDistance[temp$Step]
            } else {
                stop("Unknown Condition")
            }

            resDF = rbind(resDF, temp)
        }
    }
    resDF$Threshold = ifelse(resDF$Step == Nsteps, Inf, resDF$Threshold)
    return(resDF)
}

Nsteps = 10
FutureGist_Threshold_DF = FutureGist_ThresholdPrediction(pos_sample_DF_randomSet, Nsteps, Increase_BestFutureEV, Increase_MaxBestFutureDistance, Decrease_BestFutureEV, Decrease_MaxBestFutureDistance)

FakeData_DF_list_FGM = list()
for (i in 1:nrow(pos_sample_DF_randomSet)) {
    parameter_set = pos_sample_DF_randomSet[i, ]

    increaseTrough_threshold_step_DF = FutureGist_Threshold_DF %>%
        filter(Condition == "increasTrough") %>%
        filter(FakeDataId == parameter_set$FakeDataId) %>%
        select(Step, Threshold)
    decreaseTrough_threshold_step_DF = FutureGist_Threshold_DF %>%
        filter(Condition == "decreasTrough") %>%
        filter(FakeDataId == parameter_set$FakeDataId) %>%
        select(Step, Threshold)

    deterministic = parameter_set$Far_FGM_beta

    SourceModelName = "FutureGist"
    fake_data_temp_increaseTrough = DecisionFunc(Nsteps, increaseTrough_threshold_step_DF, increasePriceDF_forDecisionFunc, deterministic, SourceModelName, increasTroughMuList, increasTroughSDList)
    fake_data_temp_increaseTrough$Condition = "increasTrough"
    fake_data_temp_decreaseTrough = DecisionFunc(Nsteps, decreaseTrough_threshold_step_DF, decreasePriceDF_forDecisionFunc, deterministic, SourceModelName, decreasTroughMuList, decreasTroughSDList)
    fake_data_temp_decreaseTrough$Condition = "decreasTrough"

    fake_data_temp = rbind(fake_data_temp_increaseTrough, fake_data_temp_decreaseTrough)
    fake_data_temp$FakeDataId = paste0("FutureGist_", fake_data_temp$Condition, "_", parameter_set$FakeDataId)
    fake_data_temp = fake_data_temp %>%
        select(FakeDataId, Condition, everything())
    FakeData_DF_list_FGM[[i]] = fake_data_temp
}
FakeData_DF_FGM = do.call(rbind, FakeData_DF_list_FGM)
FakeData_DF_FGM = FakeData_DF_FGM %>%
    select(FakeDataId, everything()) 
Trimmed_FakeData_DF_FGM = FakeData_DF_FGM %>%
    filter(BeforeFirstStopStep == TRUE)
data.table::fwrite(Trimmed_FakeData_DF_FGM, "ModelRecovery/SimData/FakeData_FutureGistModel.csv")

IndependentThresholdPrediction = function(parameter_set_DF, Nsteps) {
    resDF = data.frame(
        FakeDataId = character(),
        param_Deterministic = numeric(),
        Step = integer(),
        Threshold = numeric()
    )
    for (i in 1:nrow(parameter_set_DF)) {
        temp = data.frame(
            FakeDataId = rep(parameter_set_DF$FakeDataId[i], Nsteps),
            param_Deterministic = rep(parameter_set_DF$VVM_beta[i], Nsteps),
            param_tau1 = rep(as.numeric(parameter_set_DF[i, "VVMtau[1]"]), Nsteps),
            param_tau2 = rep(as.numeric(parameter_set_DF[i, "VVMtau[2]"]), Nsteps),
            param_tau3 = rep(as.numeric(parameter_set_DF[i, "VVMtau[3]"]), Nsteps),
            param_tau4 = rep(as.numeric(parameter_set_DF[i, "VVMtau[4]"]), Nsteps),
            param_tau5 = rep(as.numeric(parameter_set_DF[i, "VVMtau[5]"]), Nsteps),
            param_tau6 = rep(as.numeric(parameter_set_DF[i, "VVMtau[6]"]), Nsteps),
            param_tau7 = rep(as.numeric(parameter_set_DF[i, "VVMtau[7]"]), Nsteps),
            param_tau8 = rep(as.numeric(parameter_set_DF[i, "VVMtau[8]"]), Nsteps),
            param_tau9 = rep(as.numeric(parameter_set_DF[i, "VVMtau[9]"]), Nsteps),
            param_tau10 = rep(Inf, Nsteps),
            Step = 1:Nsteps
        )

        temp$Threshold = NA
        for (j in 1:Nsteps) {
            tau_colname = paste0("param_tau", j)
            temp$Threshold[j] = temp[j, tau_colname]
        }
        resDF = rbind(resDF, temp)
    }
    resDF$Threshold = ifelse(resDF$Step == Nsteps, Inf, resDF$Threshold)
    return(resDF)
} 

Nsteps = 10
Independent_Threshold_DF = IndependentThresholdPrediction(pos_sample_DF_randomSet, Nsteps)

FakeData_DF_list_ITM = list()
for (i in 1:nrow(pos_sample_DF_randomSet)) {
    parameter_set = pos_sample_DF_randomSet[i, ]
    threshold_step_DF = Independent_Threshold_DF %>%
        filter(FakeDataId == parameter_set$FakeDataId) %>%
        select(Step, Threshold)
    deterministic = parameter_set$VVM_beta
    SourceModelName = "IndependentThreshold"

    fake_data_temp_increaseTrough = DecisionFunc(Nsteps, threshold_step_DF, increasePriceDF_forDecisionFunc, deterministic, SourceModelName, increasTroughMuList, increasTroughSDList)
    fake_data_temp_increaseTrough$Condition = "increasTrough"
    fake_data_temp_decreaseTrough = DecisionFunc(Nsteps, threshold_step_DF, decreasePriceDF_forDecisionFunc, deterministic, SourceModelName, decreasTroughMuList, decreasTroughSDList)
    fake_data_temp_decreaseTrough$Condition = "decreasTrough"
    fake_data_temp = rbind(fake_data_temp_increaseTrough, fake_data_temp_decreaseTrough)

    fake_data_temp$FakeDataId = paste0("IndependentThreshold_", fake_data_temp$Condition, "_", parameter_set$FakeDataId)
    fake_data_temp = fake_data_temp %>%
        select(FakeDataId, Condition, everything())

    FakeData_DF_list_ITM[[i]] = fake_data_temp
}
FakeData_DF_ITM = do.call(rbind, FakeData_DF_list_ITM)
FakeData_DF_ITM = FakeData_DF_ITM %>%
    select(FakeDataId, everything())
Trimmed_FakeData_DF_ITM = FakeData_DF_ITM %>%
    filter(BeforeFirstStopStep == TRUE)
data.table::fwrite(Trimmed_FakeData_DF_ITM, "ModelRecovery/SimData/FakeData_IndependentThresholdModel.csv")

Contaminant_DecisionFunc= function(Nsteps, price_DF, parameter_set_DF, SourceModelName, SequenceMuList, SequenceSDList) {
    FakeData_paramDF = data.frame(
        FakeDataId = character(),
        param_P_Stop = numeric(),
        Step = integer()
    )
    for (i in 1:nrow(parameter_set_DF)) {
        temp = data.frame(
            FakeDataId = rep(parameter_set_DF$FakeDataId[i], Nsteps),
            param_P_Stop = rep(parameter_set_DF$ContaminantTau[i], Nsteps),
            Step = 1:Nsteps
        )

        FakeData_paramDF = rbind(FakeData_paramDF, temp)
    }
    FakeData_paramDF$P_Stop = ifelse(FakeData_paramDF$Step == Nsteps, 1, FakeData_paramDF$param_P_Stop)

    BestFutureEV = c()
    MaxBestFutureDistance = c()
    for (i in 1:(Nsteps-1)) {
        BestFutureEV[i] = min(SequenceMuList[(i+1):Nsteps])
        MaxBestFutureDistance[i] = tail(which(SequenceMuList[(i+1):Nsteps]==min(SequenceMuList[(i+1):Nsteps])), 1)
    }
    BestFutureEV[Nsteps] = NA
    MaxBestFutureDistance[Nsteps] = NA
    resDF = price_DF
    resDF$Threshold = NA
    resDF$Deterministic = NA
    resDF$P_Stop = FakeData_paramDF$P_Stop[resDF$Step]

    RandomDecision = rbinom(length(resDF$P_Stop), 1, resDF$P_Stop)
    resDF$RandomDecision = RandomDecision

    resDF = resDF %>% 
        group_by(SequenceId) %>%
        mutate(FirstStopStep = min(ifelse(RandomDecision == 1, Step, Inf))) %>%
        mutate(BeforeFirstStopStep = ifelse(Step <= FirstStopStep, TRUE, FALSE))

    resDF$RandomDecision = ifelse(RandomDecision == 1, "b", "c") # b for buy, c for continue

    resDF$SourceModelName = SourceModelName

    resDF$BestFutureEV = BestFutureEV[resDF$Step]
    resDF$MaxBestFutureDistance = MaxBestFutureDistance[resDF$Step]

    return(resDF)
}

# test Contaminant_DecisionFunc
test_parameter_set = pos_sample_DF_randomSet[1, ]
test_result_CM = Contaminant_DecisionFunc(
    Nsteps = 10,
    price_DF = increasePriceDF_forDecisionFunc,
    parameter_set_DF = test_parameter_set,
    SourceModelName = "Contaminant",
    SequenceMuList = increasTroughMuList,
    SequenceSDList = increasTroughSDList
)
head(test_result_CM)

Nsteps = 10
FakeData_DF_list_CM = list()
for (i in 1:nrow(pos_sample_DF_randomSet)) {
    parameter_set = pos_sample_DF_randomSet[i, ]
    SourceModelName = "Contaminant"
    
    fake_data_temp_increaseTrough = Contaminant_DecisionFunc(Nsteps, increasePriceDF_forDecisionFunc, parameter_set, SourceModelName, increasTroughMuList, increasTroughSDList)
    fake_data_temp_increaseTrough$Condition = "increasTrough"
    fake_data_temp_decreaseTrough = Contaminant_DecisionFunc(Nsteps, decreasePriceDF_forDecisionFunc, parameter_set, SourceModelName, decreasTroughMuList, decreasTroughSDList)
    fake_data_temp_decreaseTrough$Condition = "decreasTrough"
    fake_data_temp = rbind(fake_data_temp_increaseTrough, fake_data_temp_decreaseTrough)

    fake_data_temp$FakeDataId = paste0("Contaminant_", fake_data_temp$Condition, "_", parameter_set$FakeDataId)
    fake_data_temp = fake_data_temp %>%
        select(FakeDataId, Condition, everything())

    FakeData_DF_list_CM[[i]] = fake_data_temp
}

FakeData_DF_CM = do.call(rbind, FakeData_DF_list_CM)

FakeData_DF_CM = FakeData_DF_CM %>%
    select(FakeDataId, everything())
Trimmed_FakeData_DF_CM = FakeData_DF_CM %>%
    filter(BeforeFirstStopStep == TRUE)
data.table::fwrite(Trimmed_FakeData_DF_CM, "ModelRecovery/SimData/FakeData_ContaminantModel.csv")
