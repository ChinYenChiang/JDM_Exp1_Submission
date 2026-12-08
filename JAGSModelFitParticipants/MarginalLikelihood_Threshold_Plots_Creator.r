# Retained from BayesFactor/MarginalLikelihood_Threshold_Plots_Creator.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(ggplot2)
library(dplyr)
library(tidyr)
source("vendor/OptimalStoppingAnalyseR_functions.R")
library(patchwork)
ModelProb = read.csv("JAGSModelFitParticipants/results/ModelProbabilities_forThresholdPlot_20260701.csv")
ContaminantSsId = ModelProb %>% filter(bestModel == "Contaminant") %>% pull(SsId) %>% unique() %>% as.character()
ParameterEstimates = read.csv("JAGSModelFitParticipants/results/ParamConvergenceSummary.csv")

ModelProb = ModelProb %>% filter(!(SsId %in% ContaminantSsId))
ParameterEstimates = ParameterEstimates %>% filter(!(SsId %in% ContaminantSsId))
ParameterEstimates = ParameterEstimates %>%
    filter(SsId != "OptimalStrategy_decreasTrough" & SsId != "OptimalStrategy_increasTrough")

ParameterEstimates_decreaseTrough = ParameterEstimates %>% filter(condition == "decreasTrough")
ParameterEstimates_increaseTrough = ParameterEstimates %>% filter(condition == "increasTrough")
tempColnames = colnames(ModelProb)
tempColnames[which(tempColnames == "Condition")] = "condition"
colnames(ModelProb) = tempColnames
source("vendor/OptimalStoppingAnalyseR_functions.R")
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

PriceMin = 300
PriceMax = 1600

OptThreshold_IncreaseTrough = OptimalModel_NormDist_Minimise(nSteps, increasTroughMuList, increasTroughSDList)
OptThreshold_DecreaseTrough = OptimalModel_NormDist_Minimise(nSteps, decreasTroughMuList, decreasTroughSDList)
BestModelList = unique(ModelProb$bestModel)

SsIdList_DecreaseTrough = unique(ParameterEstimates_decreaseTrough$SsId)
SsIdList_IncreaseTrough = unique(ParameterEstimates_increaseTrough$SsId)

ThresholdDF_decreaseTrough = NULL
BestFutureDistDistance_HashMap = NULL
BestFutureDistEV_HashMap = NULL
MaxBestFutureDistDistance_HashMap = NULL
for(i in 1:(nSteps-1)){
    BestFutureMu = min(decreasTroughMuList[-(1:i)]) 
    NofSameGoodBits = length(which(decreasTroughMuList[c(-(1:i))] == min(decreasTroughMuList[-(1:i)])))

    nearestBestPosit = which(decreasTroughMuList[c(-(1:i))] == min(decreasTroughMuList[-(1:i)]))[1]
    FarthestBestPosit = which(decreasTroughMuList[c(-(1:i))] == min(decreasTroughMuList[-(1:i)]))[NofSameGoodBits]

    BestFutureDistEV_HashMap[i] = BestFutureMu
    BestFutureDistDistance_HashMap[i] = nearestBestPosit
    MaxBestFutureDistDistance_HashMap[i] = FarthestBestPosit
}

for(currentSsId in SsIdList_DecreaseTrough){
    SsModelProbResult = ModelProb %>%
    filter(SsId == currentSsId & condition == "decreasTrough")
    SsTotalMarginalLikelihood_thresholdBased = sum(exp(SsModelProbResult[SsModelProbResult$model != "Contaminant", ]$logMarginalLikelihood_normal))
    SsModelProbResult$prob_thresholdBased = exp(SsModelProbResult$logMarginalLikelihood_normal) / SsTotalMarginalLikelihood_thresholdBased
    
    currentSsDF = ParameterEstimates_decreaseTrough[ParameterEstimates_decreaseTrough$SsId == currentSsId,]
    for(position in 1:(nSteps-1)){
        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Linear",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="LTM_beta",]$MAP,
            Threshold = 
            currentSsDF[currentSsDF$parameter=="LTM_initialThreshold",]$MAP + 
            currentSsDF[currentSsDF$parameter=="LTM_slopeofThreshold",]$MAP * (position-1),
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Linear","prob_thresholdBased"]
        )
        ThresholdDF_decreaseTrough = rbind(ThresholdDF_decreaseTrough, tempDF)

        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Fixed-Linear DBeta",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_beta",]$MAP,
            Threshold = currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_initialThreshold",]$MAP + 
            (position>=(1+(nSteps-2)*currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_period",]$MAP)) * (position - (1+(nSteps-2)*currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_period",]$MAP)) *
            currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_slopeofThreshold",]$MAP,
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Fixed-Linear DBeta","prob_thresholdBased"]
        )
        ThresholdDF_decreaseTrough = rbind(ThresholdDF_decreaseTrough, tempDF)

        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Future Gist",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="Far_FGM_beta",]$MAP,
            Threshold = currentSsDF[currentSsDF$parameter=="Far_FGM_slope",]$MAP * MaxBestFutureDistDistance_HashMap[position] + 
            BestFutureDistEV_HashMap[position],
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Future Gist","prob_thresholdBased"]
        )
        ThresholdDF_decreaseTrough = rbind(ThresholdDF_decreaseTrough, tempDF)

        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Independent Thres",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="VVM_beta",]$MAP,
            Threshold = currentSsDF[currentSsDF$parameter==paste0("VVMtau[", position, "]"),]$MAP,
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Independent Thres","prob_thresholdBased"]
        )
        ThresholdDF_decreaseTrough = rbind(ThresholdDF_decreaseTrough, tempDF)
    }
}
ThresholdDF_decreaseTrough$condition = "decreasTrough"

ModelProb_DecreaseTrough = ModelProb %>%
    filter(condition == "decreasTrough") %>%
    select(SsId, bestModel)
ModelProb_DecreaseTrough = ModelProb_DecreaseTrough[!duplicated(ModelProb_DecreaseTrough$SsId),]
ModelProb_DecreaseTrough$condition = "decreasTrough"

BestModelHashMap_DecreaseTrough = setNames(ModelProb_DecreaseTrough$bestModel, ModelProb_DecreaseTrough$SsId)

plotDF_decrease = NULL
for (currentSsId in SsIdList_DecreaseTrough) {
    currentBestModel = BestModelHashMap_DecreaseTrough[as.character(currentSsId)]
    tempDF = ThresholdDF_decreaseTrough %>%
        filter(SsId == currentSsId) %>%
        filter(Model == currentBestModel)
    plotDF_decrease = rbind(plotDF_decrease, tempDF)
}

MeanBestModelThreshold_PlotCreator = function(DF, optimalThresholdDF, nSteps = 10, plotTitle = "", ymin = 650, ymax = 1100) {
    if(any(duplicated(DF[, c("SsId", "Position")]))) {
        warning("There are repeated SsId x Position combinations in the plotDF")
    }
    plotDF = DF %>%
        group_by(Position) %>%
        summarise(
            MeanThreshold = mean(Threshold),
            SE = sd(Threshold) / sqrt(n())
        )
    Plot_optimalThresholdDF = optimalThresholdDF %>%
        filter(Position < nSteps) %>%
        select(Position, OptimalThreshold)
    resPlot = ggplot(plotDF, aes(x = Position, y = MeanThreshold)) +
        geom_line(data = Plot_optimalThresholdDF, aes(x = Position, y = OptimalThreshold, color = "Optimal"), linewidth = 1.5, linetype = "dashed") +
        geom_point(data = Plot_optimalThresholdDF, aes(x = Position, y = OptimalThreshold, color = "Optimal"), size = 3) +
        geom_point(aes(color = "Participants"), size = 3) +
        geom_line(aes(color = "Participants"), linewidth = 1.5) +
        geom_errorbar(aes(ymin = MeanThreshold - SE, ymax = MeanThreshold + SE, color = "Participants"), width = 0.5, linewidth = 1, alpha = 0.8) +
        ylim(ymin, ymax) +
        scale_color_manual(values = c("Optimal" = "black", "Participants" = "#1f78b4")) +
        labs(
            title = plotTitle,
            subtitle = paste0("N : ", length(unique(DF$SsId))),
            x = "Position",
            y = "Threshold"
        ) +
        scale_x_continuous(breaks = seq(1, nSteps, 1)) +
        theme(
            legend.position = "top",
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 18),
            plot.margin = unit(c(0.5, 0, 0.5, 0.5), "cm"),
            panel.background = element_blank(),
            plot.title = element_text(size = 24, face = "bold", hjust = 0.5, margin = margin(b = 15)),
            axis.line = element_line(color = "black"),
            axis.title = element_text(size = 24, color = "black", face = "bold"),
            axis.text = element_text(size = 12, color = "black"),
            axis.text.x = element_text(size = 18),
            axis.text.y = element_text(size = 18)
        )

    return(resPlot)
}
MeanBestModelThresholdPlot_DecreaseTrough = MeanBestModelThreshold_PlotCreator(DF = plotDF_decrease, optimalThresholdDF = OptThreshold_DecreaseTrough, plotTitle = "Early Big Sale")
ThresholdDF_decreaseTrough$ThresholdContribution = ThresholdDF_decreaseTrough$Threshold * ThresholdDF_decreaseTrough$ModelProbPosterior
ThresholdDF_increaseTrough = NULL
BestFutureDistDistance_HashMap = NULL
BestFutureDistEV_HashMap = NULL
MaxBestFutureDistDistance_HashMap = NULL
for(i in 1:(nSteps-1)){
    BestFutureMu = min(increasTroughMuList[-(1:i)]) 
    NofSameGoodBits = length(which(increasTroughMuList[c(-(1:i))] == min(increasTroughMuList[-(1:i)])))

    nearestBestPosit = which(increasTroughMuList[c(-(1:i))] == min(increasTroughMuList[-(1:i)]))[1]
    FarthestBestPosit = which(increasTroughMuList[c(-(1:i))] == min(increasTroughMuList[-(1:i)]))[NofSameGoodBits]

    BestFutureDistEV_HashMap[i] = BestFutureMu
    BestFutureDistDistance_HashMap[i] = nearestBestPosit
    MaxBestFutureDistDistance_HashMap[i] = FarthestBestPosit
}

for(currentSsId in SsIdList_IncreaseTrough){
    SsModelProbResult = ModelProb %>%
    filter(SsId == currentSsId & condition == "increasTrough")
    SsTotalMarginalLikelihood_thresholdBased = sum(exp(SsModelProbResult[SsModelProbResult$model != "Contaminant", ]$logMarginalLikelihood_normal))
    SsModelProbResult$prob_thresholdBased = exp(SsModelProbResult$logMarginalLikelihood_normal) / SsTotalMarginalLikelihood_thresholdBased

    currentSsDF = ParameterEstimates_increaseTrough[ParameterEstimates_increaseTrough$SsId == currentSsId,]
    for(position in 1:(nSteps-1)){
        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Linear",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="LTM_beta",]$MAP,
            Threshold = 
            currentSsDF[currentSsDF$parameter=="LTM_initialThreshold",]$MAP + 
            currentSsDF[currentSsDF$parameter=="LTM_slopeofThreshold",]$MAP * (position-1),
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Linear","prob_thresholdBased"]
        )
        ThresholdDF_increaseTrough = rbind(ThresholdDF_increaseTrough, tempDF)

        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Fixed-Linear DBeta",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_beta",]$MAP,
            Threshold = currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_initialThreshold",]$MAP + 
            (position>=(1+(nSteps-2)*currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_period",]$MAP)) * (position - (1+(nSteps-2)*currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_period",]$MAP)) *
            currentSsDF[currentSsDF$parameter=="F_LTM_dbeta_slopeofThreshold",]$MAP,
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Fixed-Linear DBeta","prob_thresholdBased"]
        )
        ThresholdDF_increaseTrough = rbind(ThresholdDF_increaseTrough, tempDF)

        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Future Gist",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="Far_FGM_beta",]$MAP,
            Threshold = currentSsDF[currentSsDF$parameter=="Far_FGM_slope",]$MAP * MaxBestFutureDistDistance_HashMap[position] + 
            BestFutureDistEV_HashMap[position],
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Future Gist","prob_thresholdBased"]
        )
        ThresholdDF_increaseTrough = rbind(ThresholdDF_increaseTrough, tempDF)

        tempDF = data.frame(
            SsId = currentSsId,
            Model = "Independent Thres",
            Position = position,
            SigmoidBeta = currentSsDF[currentSsDF$parameter=="VVM_beta",]$MAP,
            Threshold = currentSsDF[currentSsDF$parameter==paste0("VVMtau[", position, "]"),]$MAP,
            ModelProbPosterior = SsModelProbResult[SsModelProbResult$model == "Independent Thres","prob_thresholdBased"]
        )
        ThresholdDF_increaseTrough = rbind(ThresholdDF_increaseTrough, tempDF)
    }
}
ThresholdDF_increaseTrough$condition = "increasTrough"
ModelProb_IncreaseTrough = ModelProb %>%
    filter(condition == "increasTrough") %>%
    select(SsId, bestModel)
BestModelHashMap_IncreaseTrough = setNames(ModelProb_IncreaseTrough$bestModel, ModelProb_IncreaseTrough$SsId)

plotDF_increase = NULL
for (currentSsId in SsIdList_IncreaseTrough) {
    currentBestModel = BestModelHashMap_IncreaseTrough[as.character(currentSsId)]
    tempDF = ThresholdDF_increaseTrough %>%
        filter(SsId == currentSsId) %>%
        filter(Model == currentBestModel)
    plotDF_increase = rbind(plotDF_increase, tempDF)
}

MeanBestModelThresholdPlot_IncreaseTrough = MeanBestModelThreshold_PlotCreator(DF = plotDF_increase, optimalThresholdDF = OptThreshold_IncreaseTrough, plotTitle = "Late Big Sale")

MeanBestModelThresholdPlot_AllEnv = MeanBestModelThresholdPlot_DecreaseTrough + MeanBestModelThresholdPlot_IncreaseTrough + plot_layout(ncol = 2)
ggsave("JAGSModelFitParticipants/results/Figures/MeanBestModelThreshold_Plot_allEnv.png", MeanBestModelThresholdPlot_AllEnv, width = 16, height = 8, dpi = 300)
ThresholdDF_increaseTrough$ThresholdContribution = ThresholdDF_increaseTrough$Threshold * ThresholdDF_increaseTrough$ModelProbPosterior
ThresholdDF_increaseTrough$BestModel = BestModelHashMap_IncreaseTrough[as.character(ThresholdDF_increaseTrough$SsId)]
ThresholdDF_decreaseTrough$BestModel = BestModelHashMap_DecreaseTrough[as.character(ThresholdDF_decreaseTrough$SsId)]
MixtureThresholdDF_IncreaseTrough = ThresholdDF_increaseTrough %>%
    group_by(SsId, Position, BestModel) %>%
    summarise(
        MixtureThreshold = sum(ThresholdContribution), 
        env = "increasTrough"
    ) %>%
    ungroup() %>%
    group_by(BestModel, Position) %>%
    summarise(
        MeanMixtureThreshold = mean(MixtureThreshold), 
        SE = sd(MixtureThreshold) / sqrt(n()),
        env = "increasTrough")
MixtureThresholdDF_DecreaseTrough = ThresholdDF_decreaseTrough %>%
    group_by(SsId, Position, BestModel) %>%
    summarise(
        MixtureThreshold = sum(ThresholdContribution), 
        env = "decreasTrough"
    ) %>%
    ungroup() %>%
    group_by(BestModel, Position) %>%
    summarise(
        MeanMixtureThreshold = mean(MixtureThreshold), 
        SE = sd(MixtureThreshold) / sqrt(n()),
        env = "decreasTrough")

mixtureThresholdPlotFunc_byModel = function(MixtureThresholdDF, PlotTitle, optimalModelDF, Y_MIN, Y_MAX){
    tempOptimalDF = optimalModelDF %>%
        filter(Position < nSteps) %>%
        select(Position, OptimalThreshold) %>%
        mutate(SE = 0, Model = "Optimal Model", env = unique(MixtureThresholdDF$env)) %>%
        rename(MeanMixtureThreshold = OptimalThreshold, BestModel = Model) %>%
        select(BestModel, Position, MeanMixtureThreshold, SE, env)
    PlotDF = rbind(MixtureThresholdDF, tempOptimalDF)
    res = ggplot(PlotDF, aes(x = Position, y = MeanMixtureThreshold, color = BestModel, linetype = BestModel)) +
        geom_line(aes(group = BestModel), size = 1.5, position = position_dodge(width = 0.4)) +
        geom_errorbar(aes(ymin = MeanMixtureThreshold - SE, ymax = MeanMixtureThreshold + SE), width = 0.4, size = 1, position = position_dodge(width = 0.4)) +
        geom_point(size = 4, position = position_dodge(width = 0.4)) +
        labs(title = PlotTitle,
             x = "Position",
             y = "Mean Mixture Threshold") +
        ylim(Y_MIN, Y_MAX) +
        scale_x_continuous(breaks = seq(1, nSteps, 1)) +
        scale_color_manual(values = c(
                "Independent" = "#b2df8a",
                "Future Gist" = "#33a02c",
                "Fixed-Linear" = "#1f78b4",
                "Linear" = "#a6cee3",
                "Optimal Model" = "grey30"
            )) +
        scale_linetype_manual(values = c(
                "Independent" = "solid",
                "Future Gist" = "solid",
                "Fixed-Linear" = "solid",
                "Linear" = "solid",
                "Optimal Model" = "dashed"
            )) +
        labs(
            color = "",
            linetype = ""
        ) +
        theme_minimal() +
        theme(
            panel.grid.minor = element_blank(),
            legend.text = element_text(size = 18),
            legend.title = element_text(size = 18),
            legend.position = "bottom",
            plot.title = element_text(size = 24, face = "bold", hjust = 0.5, margin = margin(b = 15)),
            axis.line = element_line(color = "black"),
            axis.title = element_text(size = 24, color = "black", face = "bold"),
            axis.text = element_text(size = 12, color = "black"),
            axis.text.x = element_text(size = 18),
            axis.text.y = element_text(size = 18),
            axis.title.y = element_text(margin = margin(r = 10))
        )
    return(res)
}
# yMin = min(MixtureThresholdDF_IncreaseTrough$MeanMixtureThreshold-MixtureThresholdDF_IncreaseTrough$SE,
#             MixtureThresholdDF_DecreaseTrough$MeanMixtureThreshold-MixtureThresholdDF_DecreaseTrough$SE)-5
# yMax = max(MixtureThresholdDF_IncreaseTrough$MeanMixtureThreshold+MixtureThresholdDF_IncreaseTrough$SE,
#             MixtureThresholdDF_DecreaseTrough$MeanMixtureThreshold+MixtureThresholdDF_DecreaseTrough$SE)+5

# MixtureThresholdDF_IncreaseTrough_temp = MixtureThresholdDF_IncreaseTrough
# MixtureThresholdDF_DecreaseTrough_temp = MixtureThresholdDF_DecreaseTrough
# MixtureThresholdDF_IncreaseTrough_temp$BestModel = recode(MixtureThresholdDF_IncreaseTrough_temp$BestModel,
#                                                     "Fixed-Linear DBeta" = "Fixed-Linear",
#                                                     "Future Gist" = "Future Gist",
#                                                     "Independent Thres" = "Independent",
#                                                     "Linear" = "Linear")
# MixtureThresholdDF_DecreaseTrough_temp$BestModel = recode(MixtureThresholdDF_DecreaseTrough_temp$BestModel,
#                                                     "Fixed-Linear DBeta" = "Fixed-Linear",
#                                                     "Future Gist" = "Future Gist",
#                                                     "Independent Thres" = "Independent",
#                                                     "Linear" = "Linear")

# mixtureThresholdPlot_IncreaseTrough_byBestModel = mixtureThresholdPlotFunc_byModel(MixtureThresholdDF_IncreaseTrough_temp, "Mixture Threshold - Late Big Sale", OptThreshold_IncreaseTrough, yMin, yMax)

# mixtureThresholdPlot_DecreaseTrough_byBestModel = mixtureThresholdPlotFunc_byModel(MixtureThresholdDF_DecreaseTrough_temp, "Mixture Threshold - Early Big Sale", OptThreshold_DecreaseTrough, yMin, yMax)

# mixtureThresholdPlot_allEnv_byBestModel = ggpubr::ggarrange(mixtureThresholdPlot_DecreaseTrough_byBestModel, mixtureThresholdPlot_IncreaseTrough_byBestModel, common.legend = TRUE, ncol = 2, legend = "bottom")

# ggsave("JAGSModelFitParticipants/results/Figures/Mixture_Threshold_Plot_allEnv_byBestModel.png", mixtureThresholdPlot_allEnv_byBestModel, width = 16, height = 8, dpi = 300, bg = "white")
# Figure 8: best-model thresholds grouped by best-fitting model.
# Author additions: 544581b (group means), 9d8eb76 (Price Threshold axis).
plotDF_increase_byModelSummary = plotDF_increase %>%
    group_by(Model, Position) %>%
    summarize(MeanMixtureThreshold = mean(Threshold), SE = sd(Threshold)/sqrt(n()), .groups = "drop", N = n()) %>%
    mutate(BestModel = Model, env = "Late Big Sale") %>%
    select(BestModel, Position, MeanMixtureThreshold, SE, env)
plotDF_increase_byModelSummary$BestModel = recode(plotDF_increase_byModelSummary$BestModel,
                                                    "Fixed-Linear DBeta" = "Fixed-Linear",
                                                    "Future Gist" = "Future Gist",
                                                    "Independent Thres" = "Independent",
                                                    "Linear" = "Linear")

plotDF_decrease_byModelSummary = plotDF_decrease %>%
    group_by(Model, Position) %>%
    summarize(MeanMixtureThreshold = mean(Threshold), SE = sd(Threshold)/sqrt(n()), .groups = "drop", N = n()) %>%
    mutate(BestModel = Model, env = "Early Big Sale") %>%
    select(BestModel, Position, MeanMixtureThreshold, SE, env)
plotDF_decrease_byModelSummary$BestModel = recode(plotDF_decrease_byModelSummary$BestModel,
                                                    "Fixed-Linear DBeta" = "Fixed-Linear",
                                                    "Future Gist" = "Future Gist",
                                                    "Independent Thres" = "Independent",
                                                    "Linear" = "Linear")
yMin = min(plotDF_increase_byModelSummary$MeanMixtureThreshold-plotDF_increase_byModelSummary$SE,
            plotDF_decrease_byModelSummary$MeanMixtureThreshold-plotDF_decrease_byModelSummary$SE)-5
yMax = max(plotDF_increase_byModelSummary$MeanMixtureThreshold+plotDF_increase_byModelSummary$SE,
            plotDF_decrease_byModelSummary$MeanMixtureThreshold+plotDF_decrease_byModelSummary$SE)+5

BestModelPredictedThreshold_ByModel_DecreaseTrough = mixtureThresholdPlotFunc_byModel(plotDF_decrease_byModelSummary, "Early Big Sale", OptThreshold_DecreaseTrough, yMin, yMax) + ylab("Price Threshold")

BestModelPredictedThreshold_ByModel_IncreaseTrough = mixtureThresholdPlotFunc_byModel(plotDF_increase_byModelSummary, "Late Big Sale", OptThreshold_IncreaseTrough, yMin, yMax) + ylab("Price Threshold")

BestModelPredictedThreshold_ByModel_All = ggpubr::ggarrange(BestModelPredictedThreshold_ByModel_DecreaseTrough, BestModelPredictedThreshold_ByModel_IncreaseTrough, common.legend = TRUE, ncol = 2, legend = "bottom")

ggsave("JAGSModelFitParticipants/results/Figures/BestModelPredictedThreshold_ByModel_All.png", BestModelPredictedThreshold_ByModel_All, width = 16, height = 8, dpi = 300, bg = "white")

ExpData = read.csv("ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv")

StoppingProbCalculator = function(SigmoidBeta, Threshold, Price){
    return(1/(1 + exp(-SigmoidBeta*(Threshold-Price))))
}
ExpData = ExpData %>%
    filter(Step != nSteps) %>%
    filter(SubjectID != "OptimalStrategy_decreasTrough" & SubjectID != "OptimalStrategy_increasTrough")%>%
    filter(!SubjectID %in% ContaminantSsId) %>%
    select(SubjectID, Condition, ProblemID, Price, Step, SsChoice, OptimalThreshold, OptimalChoice)
nrow(ExpData)

ModelProb_DecreaseTrough = ModelProb_DecreaseTrough[!duplicated(ModelProb_DecreaseTrough$SsId),]
ModelProb_DecreaseTrough$condition = "decreasTrough"

BestModelHashMap_DecreaseTrough = setNames(ModelProb_DecreaseTrough$bestModel, ModelProb_DecreaseTrough$SsId)

ModelProb_IncreaseTrough = ModelProb_IncreaseTrough[!duplicated(ModelProb_IncreaseTrough$SsId),]
ModelProb_IncreaseTrough$condition = "increasTrough"

BestModelHashMap_IncreaseTrough = setNames(ModelProb_IncreaseTrough$bestModel, ModelProb_IncreaseTrough$SsId)
table(BestModelHashMap_DecreaseTrough)/60
table(BestModelHashMap_IncreaseTrough)/60
sum(table(BestModelHashMap_IncreaseTrough))
BestModel_MAP_ThresholdDF = rbind(plotDF_increase, plotDF_decrease)

ExpData = ExpData %>%  
    left_join(
        BestModel_MAP_ThresholdDF %>% select(SsId, condition, Model, Position, SigmoidBeta, Threshold),
        by = c("SubjectID" = "SsId", "Condition" = "condition", "Step" = "Position")
    ) 

ExpData$PredictedStopProb = StoppingProbCalculator(SigmoidBeta = ExpData$SigmoidBeta, Threshold = ExpData$Threshold, Price = ExpData$Price)
data.table::fwrite(ExpData, "JAGSModelFitParticipants/results/ExpData_with_PredictedStopProb.csv")

SsConditionalStopProb = ExpData %>%
    group_by(SubjectID, SsChoice, Condition, Model, Step ) %>%
    summarise(
        N = n(),
        MeanPredictedStopProb = mean(PredictedStopProb),
    )

Summary_SsConditionalStopProb = SsConditionalStopProb %>%
    group_by(Condition, Model, SsChoice, Step) %>%
    summarise(
        N = n(),
        ModelGroupMeanPredictedStopProb = mean(MeanPredictedStopProb),
        SEModelGroupMeanPredictedStopProb = sd(MeanPredictedStopProb)/sqrt(n())
    )

Summary_SsConditionalStopProb$Model = recode(Summary_SsConditionalStopProb$Model, "Independent Thres" = "Independent",
    "Future Gist" = "Future Gist",
    "Fixed-Linear DBeta" = "Fixed then Linear",
    "Linear" = "Linear")
Summary_SsConditionalStopProb$Condition = recode(Summary_SsConditionalStopProb$Condition, "decreasTrough" = "Early Big Sale", "increasTrough" = "Late Big Sale")
Summary_SsConditionalStopProb$`Participants Response` = recode(Summary_SsConditionalStopProb$SsChoice, "b" = "Buy", "c" = "Continue")

ggplot(Summary_SsConditionalStopProb, aes(x = Step, y = ModelGroupMeanPredictedStopProb, color = Condition, linetype = `Participants Response`)) + 
    facet_wrap(~Model)+
    geom_point(position = position_dodge(0.3)) + 
    geom_line(position = position_dodge(0.3)) +
    scale_x_continuous(breaks = seq(1, nSteps, 1)) +
    geom_errorbar(data = Summary_SsConditionalStopProb, aes(x = Step, y = ModelGroupMeanPredictedStopProb, ymin = ModelGroupMeanPredictedStopProb - SEModelGroupMeanPredictedStopProb, ymax = ModelGroupMeanPredictedStopProb + SEModelGroupMeanPredictedStopProb, color = Condition, linetype = `Participants Response`),position = position_dodge(0.3), width = 0.2, size = 0.8) + 
    labs(
        x = "Week",
        y = "Predicted Conditional Stopping Probability"
        ) +
    scale_color_brewer(palette = "Dark2") + 
    theme(
        strip.text = element_text(size = 16),
        legend.text = element_text(size = 14),
        plot.margin = unit(c(0.5, 0, 0.5, 0.5), "cm"),
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dashed"),
        plot.title = element_text(size = 24, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 24, color = "black", face = "bold"),
        axis.text = element_text(size = 12, color = "black"), 
        axis.text.x = element_text(size=18),
        axis.text.y = element_text(size=18),
        axis.title.y=element_text(margin=margin(r=10))
    )

ggsave("JAGSModelFitParticipants/results/Figures/PredictedConditionalStoppingProb.png", width = 10, height = 8, dpi = 300)

ggplot(Summary_SsConditionalStopProb, aes(x = Step, y = N, color = Condition, linetype = `Participants Response`))+
    facet_wrap(~Model)+
    geom_point(position = position_dodge(0.3)) + 
    geom_line(position = position_dodge(0.3)) +
    scale_x_continuous(breaks = seq(1, nSteps, 1)) +
    labs(
        x = "Week",
        y = "Number of Participants"
        ) +
    scale_color_brewer(palette = "Dark2") + 
    theme(
        strip.text = element_text(size = 16),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 18),
        legend.subtitle = element_text(size = 16),
        plot.margin = unit(c(0.5, 0, 0.5, 0.5), "cm"),
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dashed"),
        plot.title = element_text(size = 24, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 24, color = "black", face = "bold"),
        axis.text = element_text(size = 12, color = "black"), 
        axis.text.x = element_text(size=18),
        axis.text.y = element_text(size=18),
        axis.title.y=element_text(margin=margin(r=10))
    ) 
ggsave("JAGSModelFitParticipants/results/Figures/CountedParticipantsByModelGroup.png", width = 10, height = 8, dpi = 300)

