# Retained from SsDataCleaner.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(jsonlite)
library(tidyr)
library(dplyr) 

dataPath = "ExpDataCleaning/jsonData"
dataPath = paste0(dataPath, "/", list.files(dataPath))

source("vendor/OptimalStoppingAnalyseR_functions.R")
source("ExperimentPrograms/trialGeneration/sineWaveFunctions.R")

json_data <- readLines("ExperimentPrograms/generateTrials_sineWave.js") 
json_string <- sub("allseqs = ", "", json_data)
parsed_data <- fromJSON(json_string)
if(!dir.exists("ExpDataCleaning/results")) {
    dir.create("ExpDataCleaning/results")
}
if (!dir.exists("ExpDataCleaning/results/CleanedData")) {
    dir.create("ExpDataCleaning/results/CleanedData")
}

increaseTroghPriceDF = data.frame(matrix(ncol = 10))
decreaseTroghPriceDF = data.frame(matrix(ncol = 10))
for (i in 1:nrow(parsed_data$increasTrough)) {
    increaseTroghPriceDF[i,] = parsed_data$increasTrough[[2]][[i]]
    decreaseTroghPriceDF[i,] = parsed_data$decreasTrough[[2]][[i]]
}

probStopCalculation <- function(optimumSol, SeqLen){
  probContinue = 1
  probStop = c()
  for(i in 1:(SeqLen-1)){
    probStopConditional = pnorm(optimumSol[i, "OptimalThreshold"], optimumSol[i,"mu"], optimumSol[i,"sdn"])
    probStopUnconditional = probContinue*probStopConditional
    probStop = c(probStop, probStopUnconditional)
    probContinue = probContinue*(1-probStopConditional)
  }
  probStop[SeqLen] = 1-sum(probStop)
  return(probStop)
}

SsDataQuickView = NULL
for (i in dataPath){
  SsDataQuickView <- rbind(SsDataQuickView, as.data.frame(fromJSON(i)))
}

fullSsDataFrame = data.frame(matrix(nrow = 0, ncol = 10))
colnames(fullSsDataFrame) = c("SubjectID", "Condition", "ProblemID", "Price", "Step", "SsChoice", "RT", "OptimalThreshold", "OptimalChoice", "problemOrder")
for (rowindex in which(SsDataQuickView$roundOrder!="instruction")){
    newRow = data.frame(matrix(nrow = SsDataQuickView[rowindex, "StopWeek"], ncol = 10))
    colnames(newRow) = c("SubjectID", "Condition", "ProblemID", "Price", "Step", "SsChoice", "RT", "OptimalThreshold", "OptimalChoice", "problemOrder")
    newRow$SubjectID = SsDataQuickView[rowindex, "SubjectID"]
    newRow$Condition = SsDataQuickView[rowindex, "condition"]
    newRow$ProblemID = SsDataQuickView[rowindex, "problemID"]
    newRow$Price = as.numeric(unlist(SsDataQuickView[rowindex, "trialPriceList"]))
    newRow$Step = 1:SsDataQuickView[rowindex, "StopWeek"]
    newRow$RT = as.numeric(unlist(SsDataQuickView[rowindex, "RTList"]))
    newRow$SsChoice = unlist(SsDataQuickView[rowindex, "choiceList"])
    newRow$problemOrder = as.numeric(SsDataQuickView[rowindex, "roundOrder"])
    fullSsDataFrame = rbind(fullSsDataFrame, newRow)
}

nSteps = 10
Positions = (1:nSteps)
starting = 1000

increasTroughMuList = increasTroughMuFunc(Positions, seq_len = nSteps)
increasTroughMuList = round(increasTroughMuList, 5)
decreasTroughMuList = decreasTroughMuFunc(Positions, seq_len = nSteps)
decreasTroughMuList = round(decreasTroughMuList, 5)
increasTroughSDList = rep(max(abs(increasTroughMuList-starting)), nSteps)
decreasTroughSDList = rep(max(abs(decreasTroughMuList-starting)), nSteps)

muList = increasTroughMuFunc(Positions, seq_len = nSteps)
sdList = rep(max(abs(increasTroughMuList-starting)), nSteps)
optimumSol = OptimalModel_NormDist_Minimise(SeqLen = nSteps, muList = muList, sdnList = sdList)
optimumSol$Probability = probStopCalculation(optimumSol, nSteps)
optimumSol[nSteps,"OptimalThreshold"] = NA
increaseTroughoptimalThreshold = optimumSol$OptimalThreshold

increaseTroughOptimalChoiceDF = increaseTroghPriceDF
for (i in 1:(nSteps-1)){
    increaseTroughOptimalChoiceDF[,i] = ifelse(increaseTroughOptimalChoiceDF[,i]<=optimumSol$OptimalThreshold[i], "b", "c")
}
increaseTroughOptimalChoiceDF[,nSteps] = "b"
for (i in 1:nrow(increaseTroughOptimalChoiceDF)){
  increaseTroughOptimalChoiceDF[i, "StopPrice"] = increaseTroghPriceDF[i, which(unlist(increaseTroughOptimalChoiceDF[i,1:10])=="b")[1]]
}
increaseTroughOptimalChoiceDF$problemID = unlist(parsed_data$increasTrough[[1]])

for (rowindex in which(fullSsDataFrame$Condition=="increasTrough")){
    fullSsDataFrame[rowindex, "OptimalThreshold"] = optimumSol$OptimalThreshold[fullSsDataFrame[rowindex, "Step"]] 
}

muList = decreasTroughMuFunc(Positions, seq_len = nSteps)
sdList = rep(max(abs(decreasTroughMuList-starting)), nSteps)
optimumSol = OptimalModel_NormDist_Minimise(SeqLen = nSteps, muList = muList, sdnList = sdList)
optimumSol$Probability = probStopCalculation(optimumSol, nSteps)
optimumSol[nSteps,"OptimalThreshold"] = NA
decreaseTroughoptimalThreshold = optimumSol$OptimalThreshold

decreaseTroughOptimalChoiceDF = decreaseTroghPriceDF
for (i in 1:(nSteps-1)){
  decreaseTroughOptimalChoiceDF[,i] = ifelse(decreaseTroughOptimalChoiceDF[,i]<=optimumSol$OptimalThreshold[i], "b", "c")
}
decreaseTroughOptimalChoiceDF[,nSteps] = "b"
for (i in 1:nrow(decreaseTroughOptimalChoiceDF)){
  decreaseTroughOptimalChoiceDF[i, "StopPrice"] = decreaseTroghPriceDF[i, which(unlist(decreaseTroughOptimalChoiceDF[i,1:10])=="b")[1]]
}
decreaseTroughOptimalChoiceDF$problemID = unlist(parsed_data$decreasTrough[[1]])
optimalChoiceDF = rbind(increaseTroughOptimalChoiceDF, decreaseTroughOptimalChoiceDF)

for (rowindex in which(fullSsDataFrame$Condition=="decreasTrough")){
    fullSsDataFrame[rowindex, "OptimalThreshold"] = optimumSol$OptimalThreshold[fullSsDataFrame[rowindex, "Step"]] 
}
fullSsDataFrame$OptimalChoice = ifelse(fullSsDataFrame$Price<=fullSsDataFrame$OptimalThreshold, "b", "c")
fullSsDataFrame$isSsChoiceOptimal = tolower(fullSsDataFrame$OptimalChoice)==tolower(fullSsDataFrame$SsChoice)

fullSsDataFrame$SsChoice = tolower(fullSsDataFrame$SsChoice)

for (i in 1:nrow(optimalChoiceDF)){
  OptStopPosition = which(optimalChoiceDF[i,1:10]=="b")[1]
  CurrProblem = optimalChoiceDF[i,"problemID"]
  currCondition = strsplit(optimalChoiceDF[i,"problemID"], "_")[[1]][1]
  CurrProblemID = strsplit(optimalChoiceDF[i,"problemID"], "_")[[1]][2]
  if (currCondition=="increasTrough"){
    temp = data.frame(
      SubjectID = paste0("OptimalStrategy_", strsplit(optimalChoiceDF[i,"problemID"], "_")[[1]][1]), 
      Condition = currCondition, 
      ProblemID = optimalChoiceDF[i,"problemID"],
      Price = unlist(increaseTroghPriceDF[CurrProblemID, 1:OptStopPosition]), 
      Step = 1:OptStopPosition, 
      SsChoice = unlist(optimalChoiceDF[i,1:OptStopPosition]), 
      RT = NA, 
      OptimalThreshold = increaseTroughoptimalThreshold[1:OptStopPosition],
      OptimalChoice = unlist(optimalChoiceDF[i,1:OptStopPosition]), 
      problemOrder = NA,
      isSsChoiceOptimal = TRUE)
  } else if (currCondition=="decreasTrough"){
    temp = data.frame(
      SubjectID = paste0("OptimalStrategy_", strsplit(optimalChoiceDF[i,"problemID"], "_")[[1]][1]), 
      Condition = currCondition, 
      ProblemID = optimalChoiceDF[i,"problemID"],
      Price = unlist(decreaseTroghPriceDF[CurrProblemID, 1:OptStopPosition]),
      Step = 1:OptStopPosition, 
      SsChoice = unlist(optimalChoiceDF[i,1:OptStopPosition]), 
      RT = NA, 
      OptimalThreshold = decreaseTroughoptimalThreshold[1:OptStopPosition],
      OptimalChoice = unlist(optimalChoiceDF[i,1:OptStopPosition]), 
      problemOrder = NA,
      isSsChoiceOptimal = TRUE)
  }
  fullSsDataFrame = rbind(fullSsDataFrame, temp)
}

IncreasBestFutureDistEV = c()
IncreasBestFutureDistDistance = c()
DecreaseBestFutureDistEV = c()
DecreaseBestFutureDistDistance = c()
MaxIncreasBestFutureDistDistance = c()
MaxDecreaseBestFutureDistDistance = c()

for (i in 1:(nSteps-1)) {
  IncreasBestFutureDistEV[i] = min(increasTroughMuList[(i+1):nSteps])
  IncreasBestFutureDistDistance[i] = which(increasTroughMuList[(i+1):nSteps]==min(increasTroughMuList[(i+1):nSteps]))[1]
  MaxIncreasBestFutureDistDistance[i] = tail(which(increasTroughMuList[(i+1):nSteps]==min(increasTroughMuList[(i+1):nSteps])), 1)
  DecreaseBestFutureDistEV[i] = min(decreasTroughMuList[(i+1):nSteps])
  DecreaseBestFutureDistDistance[i] = which(decreasTroughMuList[(i+1):nSteps]==min(decreasTroughMuList[(i+1):nSteps]))[1]
  MaxDecreaseBestFutureDistDistance[i] = tail(which(decreasTroughMuList[(i+1):nSteps]==min(decreasTroughMuList[(i+1):nSteps])), 1)
}

fullSsDataFrame$BestFutureDistEV = ifelse(fullSsDataFrame$Condition=="increasTrough", IncreasBestFutureDistEV[fullSsDataFrame$Step], DecreaseBestFutureDistEV[fullSsDataFrame$Step])
fullSsDataFrame$BestFutureDistDistance = ifelse(fullSsDataFrame$Condition=="increasTrough", IncreasBestFutureDistDistance[fullSsDataFrame$Step], DecreaseBestFutureDistDistance[fullSsDataFrame$Step])
fullSsDataFrame$MaxBestFutureDistDistance = ifelse(fullSsDataFrame$Condition=="increasTrough", MaxIncreasBestFutureDistDistance[fullSsDataFrame$Step], MaxDecreaseBestFutureDistDistance[fullSsDataFrame$Step])

fullSsDataFrame$Mu = ifelse(fullSsDataFrame$Condition=="increasTrough", increasTroughMuList[fullSsDataFrame$Step], decreasTroughMuList[fullSsDataFrame$Step])
fullSsDataFrame$SD = ifelse(fullSsDataFrame$Condition=="increasTrough", increasTroughSDList[fullSsDataFrame$Step], decreasTroughSDList[fullSsDataFrame$Step])

fullSsDataFrame = fullSsDataFrame[!is.na(fullSsDataFrame$SsChoice),]

write.table(fullSsDataFrame, "ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv", sep = ",", row.names = FALSE)
