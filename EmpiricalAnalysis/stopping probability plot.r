# Retained from stopping probability plot and avg price plot generator.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(dplyr)
library(tidyr)
library(ggplot2)
library(grid)
library(jsonlite)
library(gridExtra)
library(patchwork)
fullSsDataFrame = read.csv("ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv")
nRounds = 50
nSteps = 10

increaseTroughSsList = unique(fullSsDataFrame[fullSsDataFrame$Condition=="increasTrough",]$SubjectID)

increaseTroughSsList = increaseTroughSsList[increaseTroughSsList!="OptimalStrategy_increasTrough" & increaseTroughSsList!="OptimalStrategy_decreasTrough"]

decreasTroughSsList = unique(fullSsDataFrame[fullSsDataFrame$Condition=="decreasTrough",]$SubjectID)

decreasTroughSsList = decreasTroughSsList[decreasTroughSsList!="OptimalStrategy_increasTrough" & decreasTroughSsList!="OptimalStrategy_decreasTrough"]

stoppingProbDFFunc = function(SsList, fullSsDataFrame, nRounds, nSteps){
    stoppingProbability = data.frame(
        SubjectID = character(),
        Condition = character(),
        Step = numeric(),
        ConditionalStoppingProbability = numeric(),
        UnconditionalStoppingProbability = numeric(),
        RT = numeric(),
        NResponse = numeric()
    )
    for (i in 1:length(SsList)) {
        individualSsDF = fullSsDataFrame[fullSsDataFrame$SubjectID==SsList[i],]
        for (j in 1:nSteps){
            individualSsCurrentStepDF = individualSsDF[individualSsDF$Step==j,]
            stoppingProbability = rbind(stoppingProbability, data.frame(
                SubjectID = SsList[i],
                Condition = individualSsDF$Condition[1],
                Step = j,
                ConditionalStoppingProbability = sum(na.omit(individualSsCurrentStepDF$SsChoice=="b"))/length(na.omit(individualSsCurrentStepDF$SsChoice)),
                UnconditionalStoppingProbability = sum(na.omit(individualSsCurrentStepDF$SsChoice=="b"))/sum(na.omit(individualSsDF$SsChoice=="b")),
                RT = mean(na.omit(individualSsCurrentStepDF$RT)),
                NResponse = nrow(individualSsCurrentStepDF)
            ))
        }
    }
    return(stoppingProbability)
}

increaseTroughStoppingProbability = stoppingProbDFFunc(increaseTroughSsList, fullSsDataFrame, nRounds, nSteps)

increaseTroughStoppingProbability$Agent = "Participant"

decreaseTroughStoppingProbability = stoppingProbDFFunc(decreasTroughSsList, fullSsDataFrame, nRounds, nSteps)
decreaseTroughStoppingProbability$Agent = "Participant"

# Figure 4 includes every participant at every week. A participant who never
# reached a week contributes zero to that week's unconditional proportion.
# Keep these complete tables for plotting and export; only the conditional
# plot below removes weeks with no reached decisions (NResponse == 0).

increaseTroughStoppingProbability_optimal = stoppingProbDFFunc("OptimalStrategy_increasTrough", fullSsDataFrame, nRounds, nSteps)
increaseTroughStoppingProbability_optimal$Agent = "Optimal Model"

decreaseTroughStoppingProbability_optimal = stoppingProbDFFunc("OptimalStrategy_decreasTrough", fullSsDataFrame, nRounds, nSteps)
decreaseTroughStoppingProbability_optimal$Agent = "Optimal Model"
createConditionalStoppingProbabilityPlot = function(stoppingProbabilityDF, plot_title, nSteps){
    stoppingProbabilityDF = stoppingProbabilityDF[stoppingProbabilityDF$NResponse!=0 & stoppingProbabilityDF$Step!=nSteps,]
    ggplot(stoppingProbabilityDF, aes(x=Step, y=ConditionalStoppingProbability, fill = Agent, color = Agent, linetype = Agent)) + 
        stat_summary(geom="line", fun=mean, size = 1.3, alpha = 0.8) +
        stat_summary(geom="point", fun=mean, size = 3, alpha = 0.8) +
        stat_summary(geom="errorbar", fun.data = mean_se, width = 0.5, size = 1, linetype="solid", alpha = 0.8) +
        labs(title=plot_title, x="Position", y="P(Accept)")+
        scale_x_continuous(breaks = seq(1, nSteps, by = 1))+
        scale_y_continuous(breaks = seq(0, 1, by = 0.1))+
        scale_linetype_manual(values=c("Optimal Model" = "dashed", "Participant" = "solid", "Best-fitting Model Pred" = "solid"))+
        scale_color_manual(values = c("Participant" = "#1f78b4", "Optimal Model" = "grey30", "Best-fitting Model Pred" = "#ce0404"))+
        ylim(0, 1)+
        theme(
            plot.margin = unit(c(1, 1, 1, 1), "cm"),
            panel.background = element_blank(),
            panel.grid.major.y = element_line(color = "grey", linetype = "dashed"),
            plot.title = element_text(size = 18, face = "plain", hjust = 0.5, margin = margin(b = 15)),
            axis.line = element_line(color = "black"),
            axis.title = element_text(size = 18, color = "black", face = "bold"),
            axis.text = element_text(size = 16, color = "black"),
            axis.text.x = element_text(margin = margin(t = 10)),
            axis.text.y = element_text(size = 16),
            axis.title.y = element_text(margin = margin(r = 10)),
            legend.text=element_text(size=14)
            )
}
createUnconditionalStoppingProbabilityPlot = function(stoppingProbabilityDF, plot_title, nSteps){
    ggplot(stoppingProbabilityDF, aes(
        x=Step, 
        y=UnconditionalStoppingProbability, 
        fill = Agent, 
        color = Agent
        )) + 
        stat_summary(geom="bar", position = position_dodge(0.8), fun=mean, width = 0.8, color = "black") +
        stat_summary(geom="errorbar", position = position_dodge(0.8), fun.data = mean_se, width = 0.5, size = 0.65, linetype="solid", color = "black") +
        labs(title=plot_title, x="Position", y="P(StopHere)")+
        scale_x_continuous(breaks = seq(1, nSteps, by = 1))+
        scale_y_continuous(breaks = seq(0, 1, by = 0.1))+
        scale_linetype_manual(values=c("dashed", "solid"))+
        scale_fill_manual(values = c("Participant" = "#1f78b4", "Optimal Model" = "grey"))+
        ylim(0, 1)+
        theme(
            plot.margin = unit(c(1, 1, 1, 1), "cm"),
            panel.background = element_blank(),
            panel.grid.major.y = element_line(color = "grey", linetype = "dashed"),
            plot.title = element_text(size = 18, face = "plain", hjust = 0.5, margin = margin(b = 15)),
            axis.line = element_line(color = "black"),
            axis.title = element_text(size = 16, color = "black", face = "bold"),
            axis.text = element_text(size = 14, color = "black"),
            axis.text.x = element_text(margin = margin(t = 10)),
            axis.text.y = element_text(size = 14),
            axis.title.y = element_text(margin = margin(r = 10)),
            legend.text=element_text(size=14)
            )
}
conditional_stoppingplot_general_increaseTrough = createConditionalStoppingProbabilityPlot(rbind(na.omit(increaseTroughStoppingProbability), increaseTroughStoppingProbability_optimal), "Late Big Sale", nSteps)
unconditional_stoppingplot_general_increaseTrough = createUnconditionalStoppingProbabilityPlot(rbind(increaseTroughStoppingProbability, increaseTroughStoppingProbability_optimal), "Late Big Sale", nSteps)
conditional_stoppingplot_general_decreaseTrough = createConditionalStoppingProbabilityPlot(rbind(na.omit(decreaseTroughStoppingProbability), decreaseTroughStoppingProbability_optimal), "Early Big Sale", nSteps)
ExpData_with_PredictedStopProb = data.table::fread("JAGSModelFitParticipants/results/ExpData_with_PredictedStopProb.csv")
Summary_SsStoppingProb_byStep = ExpData_with_PredictedStopProb %>%
    group_by(SubjectID, Condition, Step) %>%
    summarise(
        N = n(),
        avgPredictedStopProb = mean(PredictedStopProb)
    ) %>%
    group_by(Condition, Step) %>%
    summarise(
        N = n(),
        MarginalMeanPredictedConditionalStopProb = mean(avgPredictedStopProb),
        SEMarginalMeanPredictedConditionalStopProb = sd(avgPredictedStopProb)/sqrt(n())
    )
conditional_stoppingplot_general_increaseTrough = conditional_stoppingplot_general_increaseTrough +
    geom_point(data = Summary_SsStoppingProb_byStep %>% filter(Condition == "increasTrough") %>% mutate(Agent = "Best-fitting Model Pred"),
               aes(x = Step, y = MarginalMeanPredictedConditionalStopProb, color = Agent), size = 3, alpha = 0.8) +
    geom_line(data = Summary_SsStoppingProb_byStep %>% filter(Condition == "increasTrough") %>% mutate(Agent = "Best-fitting Model Pred"),
              aes(x = Step, y = MarginalMeanPredictedConditionalStopProb, color = Agent), size = 1.3, alpha = 0.8) +
    geom_errorbar(data = Summary_SsStoppingProb_byStep %>% filter(Condition == "increasTrough") %>% mutate(Agent = "Best-fitting Model Pred"),
                  aes(x = Step, y = MarginalMeanPredictedConditionalStopProb, ymin = MarginalMeanPredictedConditionalStopProb - SEMarginalMeanPredictedConditionalStopProb, ymax = MarginalMeanPredictedConditionalStopProb + SEMarginalMeanPredictedConditionalStopProb, color = Agent), width = 0.5, size = 1, alpha = 0.8)

conditional_stoppingplot_general_decreaseTrough = conditional_stoppingplot_general_decreaseTrough +
    geom_point(data = Summary_SsStoppingProb_byStep %>% filter(Condition == "decreasTrough") %>% mutate(Agent = "Best-fitting Model Pred"),
               aes(x = Step, y = MarginalMeanPredictedConditionalStopProb, color = Agent), size = 3, alpha = 0.8) +
    geom_line(data = Summary_SsStoppingProb_byStep %>% filter(Condition == "decreasTrough") %>% mutate(Agent = "Best-fitting Model Pred"),
              aes(x = Step, y = MarginalMeanPredictedConditionalStopProb, color = Agent), size = 1.3, alpha = 0.8) +
    geom_errorbar(data = Summary_SsStoppingProb_byStep %>% filter(Condition == "decreasTrough") %>% mutate(Agent = "Best-fitting Model Pred"),
                  aes(x = Step, y = MarginalMeanPredictedConditionalStopProb, ymin = MarginalMeanPredictedConditionalStopProb - SEMarginalMeanPredictedConditionalStopProb, ymax = MarginalMeanPredictedConditionalStopProb + SEMarginalMeanPredictedConditionalStopProb, color = Agent), width = 0.5, size = 1, alpha = 0.8)

conditional_stoppingplot_general_bothEnv = ggpubr::ggarrange(
    conditional_stoppingplot_general_decreaseTrough,
    conditional_stoppingplot_general_increaseTrough,
    ncol = 2,
    nrow = 1,
    labels = c("A", "B"),
    font.label = list(size = 20, color = "black", face = "bold"),
    common.legend = TRUE,
    legend = "bottom"
)
ggsave("EmpiricalAnalysis/results/Figures/Conditional Stopping Probability - Both Conditions.png", plot = conditional_stoppingplot_general_bothEnv, width = 12, height = 6)
unconditional_stoppingplot_general_decreaseTrough = createUnconditionalStoppingProbabilityPlot(rbind(decreaseTroughStoppingProbability, decreaseTroughStoppingProbability_optimal), "Early Big Sale", nSteps)
Unconditional_stoppingplot_general_bothEnv = ggpubr::ggarrange(
    unconditional_stoppingplot_general_decreaseTrough,
    unconditional_stoppingplot_general_increaseTrough,
    ncol = 2,
    nrow = 1,
    labels = c("A", "B"),
    font.label = list(size = 20, color = "black", face = "bold"),
    common.legend = TRUE,
    legend = "bottom"
)

ggsave("EmpiricalAnalysis/results/Figures/Unconditional Stopping Probability - Both Conditions.png", plot = Unconditional_stoppingplot_general_bothEnv, width = 12, height = 6)

