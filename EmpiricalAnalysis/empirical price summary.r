# Retained from stopping probability plot and avg price plot generator.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(dplyr)
library(tidyr)
fullSsDataFrame = read.csv("ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv")
nRounds = 50
nSteps = 10

increaseTroughSsList = unique(fullSsDataFrame[fullSsDataFrame$Condition=="increasTrough",]$SubjectID)

increaseTroughSsList = increaseTroughSsList[increaseTroughSsList!="OptimalStrategy_increasTrough" & increaseTroughSsList!="OptimalStrategy_decreasTrough"]

decreasTroughSsList = unique(fullSsDataFrame[fullSsDataFrame$Condition=="decreasTrough",]$SubjectID)

decreasTroughSsList = decreasTroughSsList[decreasTroughSsList!="OptimalStrategy_increasTrough" & decreasTroughSsList!="OptimalStrategy_decreasTrough"]
meanPriceFunc = function(SsList, fullSsDataFrame, nRounds, nSteps){
    meanPriceDF = data.frame(
        SubjectID = character(),
        Condition = character(),
        MeanAcceptPrice = numeric()
    )
    for (i in 1:length(SsList)) {
        individualSsDF = fullSsDataFrame[fullSsDataFrame$SubjectID==SsList[i],]
        individualSsDF %>% filter(!is.na(SsChoice))
        SubjectID = SsList[i]
        Condition = individualSsDF$Condition[1]
        SsAvgAcceptPrice = mean(na.omit(individualSsDF[individualSsDF$SsChoice=="b",]$Price))

        meanPriceDF = rbind(meanPriceDF, data.frame(
            SubjectID = SubjectID,
            Condition = Condition,
            MeanAcceptPrice = SsAvgAcceptPrice)
            )
        }
    return(meanPriceDF)
}

increaseTroughMeanPrice = meanPriceFunc(increaseTroughSsList, fullSsDataFrame, nRounds, nSteps)
increaseTroughMeanPrice$Agent = "Participant"

decreaseTroughMeanPrice = meanPriceFunc(decreasTroughSsList, fullSsDataFrame, nRounds, nSteps)
decreaseTroughMeanPrice$Agent = "Participant"

increaseTroughMeanPrice_optimal = meanPriceFunc("OptimalStrategy_increasTrough", fullSsDataFrame, nRounds, nSteps)
increaseTroughMeanPrice_optimal$Agent = "Optimal Model"

decreaseTroughMeanPrice_optimal = meanPriceFunc("OptimalStrategy_decreasTrough", fullSsDataFrame, nRounds, nSteps)
decreaseTroughMeanPrice_optimal$Agent = "Optimal Model"

MeanPriceDF_increaseTrough = rbind(increaseTroughMeanPrice, increaseTroughMeanPrice_optimal)

MeanPriceDF_decreaseTrough = rbind(decreaseTroughMeanPrice, decreaseTroughMeanPrice_optimal)

# create summary table 
summaryTable = data.frame(
    Condition = c("increasTrough", "decreasTrough"),
    MeanAcceptPrice = round(c(mean(increaseTroughMeanPrice$MeanAcceptPrice), mean(decreaseTroughMeanPrice$MeanAcceptPrice)), 2),
    SDAcceptPrice = round(c(sd(increaseTroughMeanPrice$MeanAcceptPrice), sd(decreaseTroughMeanPrice$MeanAcceptPrice)), 2)
)
dir.create("EmpiricalAnalysis/results/Figures", recursive = TRUE, showWarnings = FALSE)
write.csv(summaryTable, "EmpiricalAnalysis/results/summaryTable.csv", row.names = FALSE)

# Numerical purchase-price comparison used in the manuscript.
purchase_points <- rbind(MeanPriceDF_decreaseTrough, MeanPriceDF_increaseTrough)
purchase_summary <- do.call(rbind, lapply(
    split(purchase_points, interaction(purchase_points$Condition, purchase_points$Agent)),
    function(x) data.frame(Condition = x$Condition[1], Agent = x$Agent[1],
        N = nrow(x), M = mean(x$MeanAcceptPrice),
        SD = if (nrow(x) > 1) sd(x$MeanAcceptPrice) else NA_real_)))
write.csv(purchase_summary, "EmpiricalAnalysis/results/purchase_price_summary.csv", row.names = FALSE)
