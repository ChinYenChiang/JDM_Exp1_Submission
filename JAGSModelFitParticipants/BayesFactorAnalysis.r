# Retained from BayesFactor/BayesFactorAnalysis.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
logMarginalDF = data.table::fread("JAGSModelFitParticipants/results/LogMarginalLikelihood_AllModels_AllSubjects_20260701.csv")
logMarginalDF = logMarginalDF %>%
    filter(SsId != "OptimalStrategy_decreasTrough" & SsId != "OptimalStrategy_increasTrough")

fullSsDataFrame = read.csv("ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv")
logMarginalDF$Condition = fullSsDataFrame$Condition[match(logMarginalDF$SsId, fullSsDataFrame$SubjectID)]
logMarginalDF = logMarginalDF %>%
    select(SsId, Condition, everything())

logMarginalDF <- logMarginalDF %>%
    mutate(model = recode(model,
                          "Linear Threshold Model" = "Linear",
                          "Variable Value Model" = "Independent Thres",
                          "Far Future Gist Model" = "Future Gist",
                          "Contaminant Model" = "Contaminant", 
                          "Fixed then Linear Threshold Model with beta Prior" = "Fixed-Linear DBeta",
                          ))

MarginalLongDFConverter = function(logMarginalDF, exclusion_model_list = NULL) {
    MarginalDF_long <- logMarginalDF %>%
        filter(!model %in% exclusion_model_list) %>% # remove fixed-linear model as it's basically the duplicate of fixed-linear Dirichlet
        select(SsId, Condition, model, logMarginalLikelihood_normal) %>%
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
MarginalDF_long_thresholdPlot <- logMarginalDF %>%
    select(SsId, Condition, model, logMarginalLikelihood_normal) %>%
    group_by(SsId) %>%
    mutate(sumML = sum(exp(logMarginalLikelihood_normal))) %>%
    ungroup() %>%
    mutate(probability = exp(logMarginalLikelihood_normal)/sumML)%>%
    group_by(SsId)%>%
    mutate(bestModel = model[which.max(probability)])%>%
    ungroup()

write.csv(MarginalDF_long_thresholdPlot, "JAGSModelFitParticipants/results/ModelProbabilities_forThresholdPlot_20260701.csv", row.names = FALSE)
ModelBubbleplotCreator = function(MarginalDF_long, Plot_A_title = "Plot A", Plot_B_title = "Plot B", Plot_A_Condition = "increasTrough", Plot_B_Condition = "decreasTrough", PosteriorModelProb_Standard = 0.8, showTitle = TRUE) {

    N_models = length(unique(MarginalDF_long$model))
    
    tmp = MarginalDF_long %>% 
        filter(Condition == Plot_A_Condition) %>% 
        group_by(SsId) %>%
        mutate(maxProb = max(probability))

    tmp = tmp[order(tmp$bestModel, -tmp$maxProb), ]

    tmp$PlotOrderId = rep(1:length(unique(tmp$SsId)), each = length(unique(tmp$model)))

    tmp$shapeTypeLevel = ifelse(tmp$probability>PosteriorModelProb_Standard, "substantial", "bare_mention") # Posterior model probability under equal model priors. 

    bbplot_1 = ggplot(tmp, aes(x = factor(PlotOrderId), y = model)) +
            geom_jitter(aes(fill = probability, size = probability, alpha = probability, shape = shapeTypeLevel), color = "black", position = position_dodge(0)) +
            labs(title=ifelse(showTitle, Plot_A_title, ""), x="", y="") +
            scale_shape_manual(
                values = c("substantial" = 21, "bare_mention" = 24),
                name = "Posterior Model Probability",
                labels = c("substantial" = paste0("> ", PosteriorModelProb_Standard), "bare_mention" = paste0("≤ ", PosteriorModelProb_Standard))
            ) +
            scale_alpha_continuous(limits=c(0,1), breaks=seq(0, 1, by=0.25), name = "Probability") +
            scale_fill_gradientn(limits=c(0,1), breaks=seq(0, 1, by=0.25), colors = c("lightgray", "#edf8b1", "#7fcdbb", "#2c7fb8"), values = scales::rescale(c(0, 0.5, 3.2/4.2, 10/11, 1)), name = "Probability") +
            scale_size_continuous(limits=c(0, 1), breaks=seq(0, 1, by=0.25), name = "Probability") +
            scale_x_discrete(breaks = unique(MarginalDF_long$PlotOrderId)) +
            guides(color= guide_legend(), alpha = "none", size = "none") +
            theme(
                legend.position = "none",
                legend.text = element_text(size = 12),
                legend.title = element_text(size = 16),
                plot.margin = unit(c(0.5, 0, 0.5, 0.5), "cm"),
                plot.tag = element_text(size = 20, face = "bold"),
                panel.background = element_blank(),
                plot.title = element_text(size = 18, face = "plain", hjust = 0.5, margin = margin(b = 15)),
                axis.line = element_line(color = "black"),
                axis.title = element_text(size = 16, color = "black", face = "bold"),
                axis.text = element_text(size = 6, color = "black"),
                axis.text.x = element_text(margin = margin(t = 10)),
                axis.text.y = element_text(size = 14),
                axis.title.y = element_text(margin = margin(r = 10))
            )

    tmp = MarginalDF_long %>% 
        filter(Condition == Plot_B_Condition) %>% 
        group_by(SsId) %>%
        mutate(maxProb = max(probability)) %>%
        select(SsId, PlotOrderId, model, probability, bestModel, maxProb)

    tmp = tmp[order(tmp$bestModel, -tmp$maxProb), ]

    tmp$PlotOrderId = rep(1:length(unique(tmp$SsId)), each = length(unique(tmp$model)))
    tmp$shapeTypeLevel = ifelse(tmp$probability>PosteriorModelProb_Standard, "substantial", "bare_mention") 

    bbplot_2 = ggplot(tmp, aes(x = factor(PlotOrderId), y = model)) +
            geom_jitter(aes(fill = probability, size = probability, alpha = probability, shape = shapeTypeLevel), color = "black", position = position_dodge(0)) +
            labs(title=ifelse(showTitle, Plot_B_title, ""), x="Participants", y="") +
            scale_shape_manual(
                values = c("substantial" = 21, "bare_mention" = 24),
                name = "Posterior Model Probability",
                labels = c("substantial" = paste0("> ", PosteriorModelProb_Standard), "bare_mention" = paste0("≤ ", PosteriorModelProb_Standard))
            ) +
            scale_alpha_continuous(limits=c(0,1), breaks=seq(0, 1, by=0.25), name = "Probability") +
            scale_fill_gradientn(limits=c(0,1), breaks=seq(0, 1, by=0.3), colors = c("lightgray", "#edf8b1", "#7fcdbb", "#2c7fb8"), values = scales::rescale(c(0, 0.5, 3.2/4.2, 10/11, 1)), name = "Probability") +
            scale_size_continuous(limits=c(0, 1), breaks=seq(0, 1, by=0.25), name = "Probability") +
            scale_x_discrete(breaks = unique(MarginalDF_long$PlotOrderId)) +
            guides(color= guide_legend(), alpha = "none", size = "none", shape = guide_legend(override.aes = list(size = 5))) +
            theme(
                legend.position = "bottom",
                legend.text = element_text(size = 12),
                legend.title = element_text(size = 16),
                legend.key.size = unit(1, "cm"),
                plot.margin = unit(c(0.5, 0, 0.5, 0.5), "cm"),
                plot.tag = element_text(size = 20, face = "bold"),
                panel.background = element_blank(),
                plot.title = element_text(size = 18, face = "plain", hjust = 0.5, margin = margin(b = 15)),
                axis.line = element_line(color = "black"),
                axis.title = element_text(size = 16, color = "black", face = "bold"),
                axis.text = element_text(size = 6, color = "black"),
                axis.text.x = element_text(margin = margin(t = 10)),
                axis.text.y = element_text(size = 14),
                axis.title.y = element_text(margin = margin(r = 10))
            )
    library(patchwork)
    
    bbplot_all = bbplot_1 / bbplot_2 + plot_annotation(tag_levels = "A")

    return(bbplot_all)
}
MarginalDF_long_bubblePlot = MarginalDF_long

MarginalDF_long_bubblePlot$model = recode(
    MarginalDF_long_bubblePlot$model, 
    "Linear" = "Linear", 
    "Independent Thres" = "Independent", 
    "Future Gist" = "Future Gist", 
    "Contaminant" = "Contaminant", 
    "Fixed-Linear DBeta" = "Fixed-Linear"
)
bbplot_all = ModelBubbleplotCreator(MarginalDF_long_bubblePlot, Plot_A_title = "Early Big Sale", Plot_B_title = "Late Big Sale", Plot_A_Condition = "decreasTrough", Plot_B_Condition = "increasTrough", showTitle = TRUE)
if(!dir.exists("JAGSModelFitParticipants/results/Figures")){
    dir.create("JAGSModelFitParticipants/results/Figures")
}
ggsave("JAGSModelFitParticipants/results/Figures/MarginalLikelihood_BubblePlot_AllParticipants_withConditionTitle.png", plot = bbplot_all, width = 12, height = 8)

# Count selected models without counting the candidate-model rows repeatedly.
best_models <- unique(MarginalDF_long_thresholdPlot[c("SsId", "Condition", "bestModel")])
best_model_counts <- as.data.frame(table(best_models$Condition, best_models$bestModel))
names(best_model_counts) <- c("Condition", "Model", "N")
best_model_counts$Percent <- 100 * best_model_counts$N / 60
write.csv(best_model_counts, "JAGSModelFitParticipants/results/best_model_counts.csv", row.names = FALSE)
