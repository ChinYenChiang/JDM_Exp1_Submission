# Retained from BayesFactor/ModelRecovery/modelRecovery_BayesFactorAnalysis.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(dplyr)
library(tidyr)

logMarginalDF = data.table::fread("ModelRecovery/results/LogMarginalLikelihood_AllModels_FakeData_2026-12-08.csv") # fake data
logMarginalDF$SourceModel = sapply(strsplit(logMarginalDF$SsId, "_"), function(x) x[1])
logMarginalDF$Condition = sapply(strsplit(logMarginalDF$SsId, "_"), function(x) x[2])
logMarginalDF$SourceModel = recode(logMarginalDF$SourceModel,
                                   "LinearThresholdModel" = "Linear",
                                   "IndependentThresholdModel" = "Independent",
                                   "FutureGistModel" = "Future Gist",
                                   "FixedLinearThresholdModel" = "Fixed-Linear",
                                   "ContaminantModel" = "Contaminant")
logMarginalDF$Condition = recode(logMarginalDF$Condition,
                           "decreasTrough" = "Early Big Sale",
                           "increasTrough" = "Late Big Sale")
logMarginalDF = logMarginalDF %>%
    select(SsId, Condition, SourceModel, everything())
logMarginalDF <- logMarginalDF %>%
    mutate(model = recode(model,
                          "Linear Threshold Model" = "Linear",
                          "Variable Value Model" = "Independent Thres",
                          "Far Future Gist Model" = "Future Gist",
                          "Contaminant Model" = "Contaminant", 
                          "Fixed then Linear Threshold Model with beta Prior" = "Fixed-Linear DBeta"
                          ))
MarginalLongDFConverter = function(logMarginalDF) {
    MarginalDF_long <- logMarginalDF %>% 
        select(SsId, Condition, model, logMarginalLikelihood_normal, SourceModel) %>%
        group_by(SsId) %>%
        mutate(sumML = sum(exp(logMarginalLikelihood_normal))) %>%
        ungroup() %>%
        mutate(probability = exp(logMarginalLikelihood_normal)/sumML)%>%
        group_by(SsId)%>%
        mutate(bestModel = model[which.max(probability)])%>%
        ungroup()
    
    MarginalDF_long = MarginalDF_long[order(MarginalDF_long$bestModel), ]
    MarginalDF_long$PlotOrderId = rep(1:length(unique(MarginalDF_long$SsId)), each = length(unique(MarginalDF_long$model)))
    
    return(MarginalDF_long)
}

MarginalDF_long <- MarginalLongDFConverter(logMarginalDF)
Today = "20261208"
MarginalDF_long_ForConfusionMatrix = MarginalDF_long 
MarginalDF_long_ForConfusionMatrix$SourceModel = recode(MarginalDF_long_ForConfusionMatrix$SourceModel,
                                      "Linear" = "LTM",
                                      "Independent" = "ITM",
                                      "Future Gist" = "FGM",
                                      "Contaminant" = "Contaminant", 
                                      "Fixed-Linear" = "F-LTM",
)
MarginalDF_long_ForConfusionMatrix$bestModel = recode(MarginalDF_long_ForConfusionMatrix$bestModel,
                                      "Linear" = "LTM",
                                      "Independent Thres" = "ITM",
                                      "Future Gist" = "FGM",
                                      "Contaminant" = "Contaminant", 
                                      "Fixed-Linear DBeta" = "F-LTM",
)

ConfusionMatrix_MarginalDF_Long = MarginalDF_long_ForConfusionMatrix
ConfusionMatrix_MarginalDF_Long$bestModel = paste0("Recover_", ConfusionMatrix_MarginalDF_Long$bestModel)
ConfusionMatrix_MarginalDF_Long$SourceModel = paste0("Source_", ConfusionMatrix_MarginalDF_Long$SourceModel)
PreDFforConfusionMatrix = ConfusionMatrix_MarginalDF_Long %>%
    select(SsId, Condition, SourceModel, bestModel) %>%
    distinct()
unique(ConfusionMatrix_MarginalDF_Long$SourceModel)
unique(ConfusionMatrix_MarginalDF_Long$bestModel)
confusionMatrixSourceModelOrder = c("Source_LTM", "Source_FixedLinear", "Source_FutureGist", "Source_IndependentThreshold", "Source_Contaminant")
confusionMatrixBestModelOrder = c("Recover_LTM", "Recover_F-LTM", "Recover_FGM", "Recover_ITM", "Recover_Contaminant")
ConfusionMatrix_SourceModel_BestModel_EarlyBigSale = PreDFforConfusionMatrix %>%
    filter(Condition == "Early Big Sale") %>%
    count(SourceModel, bestModel) %>%
    group_by(SourceModel) %>%
    mutate(proportion_withinSourceModel = n) %>%
    ungroup() %>% 
    select(-n) %>%
    mutate(bestModel = factor(bestModel, levels = confusionMatrixBestModelOrder)) %>%
    mutate(SourceModel = factor(SourceModel, levels = confusionMatrixSourceModelOrder)) %>%
    tidyr::pivot_wider(names_from = bestModel, values_from = proportion_withinSourceModel, values_fill = 0, names_expand = TRUE) %>%
    mutate(SourceModelTotal = rowSums(across(where(is.numeric)))) %>%
    arrange(SourceModel) %>%
    select(SourceModel, all_of(confusionMatrixBestModelOrder), SourceModelTotal) %>%
    print(width = Inf)

write.csv(ConfusionMatrix_SourceModel_BestModel_EarlyBigSale, paste0("ModelRecovery/results/ConfusionMatrix_SourceModel_BestModel_EarlyBigSale_", Today, ".csv"), row.names = FALSE)

# calculate the percentage of recovered models within each source model, round to 3 decimal places
ConfusionMatrix_SourceModel_BestModel_EarlyBigSale %>%
    mutate(across(starts_with("Recover"), ~ round(.x / SourceModelTotal, 3))) %>%
    print(width = Inf)


ConfusionMatrix_SourceModel_BestModel_LateBigSale = PreDFforConfusionMatrix %>%
    filter(Condition == "Late Big Sale") %>%
    count(SourceModel, bestModel) %>%
    group_by(SourceModel) %>%
    mutate(proportion_withinSourceModel = n) %>%
    ungroup() %>% 
    select(-n) %>%
    mutate(bestModel = factor(bestModel, levels = confusionMatrixBestModelOrder)) %>%
    mutate(SourceModel = factor(SourceModel, levels = confusionMatrixSourceModelOrder)) %>%
    tidyr::pivot_wider(names_from = bestModel, values_from = proportion_withinSourceModel, values_fill = 0, names_expand = TRUE) %>%
    mutate(SourceModelTotal = rowSums(across(where(is.numeric)))) %>%
    arrange(SourceModel) %>%
    select(SourceModel, all_of(confusionMatrixBestModelOrder), SourceModelTotal) %>%
    print(width = Inf)

write.csv(ConfusionMatrix_SourceModel_BestModel_LateBigSale, paste0("ModelRecovery/results/ConfusionMatrix_SourceModel_BestModel_LateBigSale_", Today, ".csv"), row.names = FALSE)

ConfusionMatrix_SourceModel_BestModel_LateBigSale %>%
    mutate(across(starts_with("Recover"), ~ round(.x / SourceModelTotal, 3))) %>%
    print(width = Inf)
