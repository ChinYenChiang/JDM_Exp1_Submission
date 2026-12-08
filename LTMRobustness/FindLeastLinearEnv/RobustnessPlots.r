# Retained from LTMRobustness/FindLeastLinearEnv/SimulationToFindLeastLinearEnv.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
source("vendor/OptimalStoppingAnalyseR_functions.R")
library(dplyr)
Nsteps <- 10
SimData = data.table::fread("LTMRobustness/FindLeastLinearEnv/SimData/SimData.csv")
library(ggplot2)
p_histogram = ggplot(SimData, aes(x = R_squared)) +
    geom_histogram(bins = 100, color = "black") +
    xlim(0, 1) +
    labs(#title = "",
        x = "R-squared of linear",
        y = "Count") +
    theme(
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
        panel.grid.major.x = element_line(color = "grey", linetype = "dotted"),
        plot.title = element_text(size = 12, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 18, color = "black", face = "bold"),
        axis.text = element_text(size = 14, color = "black"),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16, face = "bold")
    )
ggsave("./LTMRobustness/FindLeastLinearEnv/results/Figures/R-squared-histogram.png", plot = p_histogram, width = 8, height = 6)

summary(SimData$BestLTM_Opt_Diff_Percentage)
SimData %>%
    filter(BestLTM_Opt_Diff_Percentage <= 0.02) %>%
    summarise(count = n(), proportion = n() / nrow(SimData))
ggplot(SimData, aes(x = BestLTM_Opt_Diff_Percentage)) +
    geom_histogram(bins = 100, color = "black") +
    labs(#title = "Optimized Linear Threshold Model's Expected Cost Relative to The Optimal Policy",
        # subtitle = paste0("Relative difference = (E[C_BestLTM] - E[C_optimal]) / E[C_optimal]"),
        x = "Relative Difference",
        y = "Count") +
    geom_vline(xintercept = median(SimData$BestLTM_Opt_Diff_Percentage), linetype = "dashed", color = "red") +
    geom_text(aes(x = median(SimData$BestLTM_Opt_Diff_Percentage)+0.15, 
                  y = 5000, 
                  label = paste0("Median = ", round(median(SimData$BestLTM_Opt_Diff_Percentage), 5))),
              vjust = -1, color = "red", size = 5.5) +
    theme(
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
        panel.grid.major.x = element_line(color = "grey", linetype = "dotted"),
        plot.title = element_text(size = 12, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 18, color = "black", face = "bold"),
        axis.text = element_text(size = 14, color = "black"),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16, face = "bold")
    )
ggsave("./LTMRobustness/FindLeastLinearEnv/results/Figures/BestLTM_Opt_Diff_Percentage_histogram.png", width = 8, height = 6)

summary(is.finite(SimData$BestLTM_eff_timing))
p_efficiency = ggplot(SimData %>% filter(is.finite(BestLTM_eff_timing)), aes(x = BestLTM_eff_timing)) +
    geom_histogram(bins = 100, color = "black") +
    scale_x_continuous(limits = c(-1.5, 1.5), oob = scales::squish) +
    labs(#title = "Efficiency of Optimized Linear Threshold Model Relative to Best-Timing Policy",
        #  subtitle = paste0("Efficiency = (E[C_timing] - E[C_BestLTM]) / (E[C_timing] - E[C_optimal]) \nX-axis squished to [-1.5, 1.5] \nInfinite values excluded: ", sum(!is.finite(SimData$BestLTM_eff_timing))),
         x = "Efficiency",
         y = "Count") +
    geom_vline(xintercept = median(SimData %>% filter(is.finite(BestLTM_eff_timing)) %>% pull(BestLTM_eff_timing)), linetype = "dashed", color = "red") +
    geom_text(aes(x = median(SimData %>% filter(is.finite(BestLTM_eff_timing)) %>% pull(BestLTM_eff_timing))-0.5, 
                  y = 5000, 
                  label = paste0("Median = ", round(median(SimData %>% filter(is.finite(BestLTM_eff_timing)) %>% pull(BestLTM_eff_timing)), 4))),
              vjust = -1, color = "red", , size = 5.5) +
    theme(
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
        panel.grid.major.x = element_line(color = "grey", linetype = "dotted"),
        plot.title = element_text(size = 12, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 18, color = "black", face = "bold"),
        axis.text = element_text(size = 14, color = "black"),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16, face = "bold")
    )
ggsave("./LTMRobustness/FindLeastLinearEnv/results/Figures/BestLTM_eff_timing_histogram.png", plot = p_efficiency, width = 8, height = 6)

p_near_optimal = ggplot(SimData, aes(x = Near_Optimal_Percentage)) +
    geom_histogram(bins = 100, color = "black") +
    labs(#title = "Proportion of Model Parameters that Lead the Linear Threshold Model to Near-optimal Expected Buying Price",
        #  subtitle = paste0("Near-optimal expected cost is defined as within 2% higher than the optimal policy's expected cost"),
         x = "Proportion of near-optimal parameters",
         y = "Count") +
    geom_vline(xintercept = median(SimData$Near_Optimal_Percentage), color = "red", linetype = "dashed") +
    geom_text(aes(x = median(SimData$Near_Optimal_Percentage) + 0.15, y = 5000, label = paste0("Median: ", round(median(SimData$Near_Optimal_Percentage), 4))), color = "red", vjust = -1, size = 5.5) +
    theme(
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
        panel.grid.major.x = element_line(color = "grey", linetype = "dotted"),
        plot.title = element_text(size = 12, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 18, color = "black", face = "bold"),
        axis.text = element_text(size = 14, color = "black"),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16, face = "bold")
    )
ggsave("./LTMRobustness/FindLeastLinearEnv/results/Figures/Near_Optimal_Percentage_histogram.png", plot = p_near_optimal, width = 8, height = 6)

p_near_BestLTM = ggplot(SimData, aes(x = Near_BestLTM_Percentage)) +
    geom_histogram(bins = 100, color = "black") +
    labs(#title = "Proportion of parameters that lead to near-BestLTM expected cost",
         #subtitle = paste0("Near-BestLTM expected cost is defined as within 2% higher than the BestLTM policy's expected cost"),
         x = "Proportion of near-BestLTM parameters",
         y = "Count") +
    geom_vline(xintercept = median(SimData$Near_BestLTM_Percentage), color = "red", linetype = "dashed") +
    geom_text(aes(x = median(SimData$Near_BestLTM_Percentage) + 0.15, y = 5000, label = paste0("Median: ", round(median(SimData$Near_BestLTM_Percentage), 4))), color = "red", vjust = -1, size = 5.5) +
    theme(
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
        panel.grid.major.x = element_line(color = "grey", linetype = "dotted"),
        plot.title = element_text(size = 12, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 18, color = "black", face = "bold"),
        axis.text = element_text(size = 14, color = "black"),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16, face = "bold")
    )
ggsave("./LTMRobustness/FindLeastLinearEnv/results/Figures/Near_BestLTM_Percentage_histogram.png", plot = p_near_BestLTM, width = 8, height = 6)
SimDataSorted <- SimData[order(SimData$R_squared), ]

head(SimDataSorted, 10)  # Display the first 10 rows of sorted data

RsquaredIndex = c(0.25, 0.5, 0.75, 0.95)

ggplotDF = data.frame()
library(ggplot2)
library(dplyr)
for(i in seq_along(RsquaredIndex)) {
    RsquaredValue <- RsquaredIndex[i]
    filteredData <- SimDataSorted[SimDataSorted$R_squared >= RsquaredValue, ][1,]
    filteredData[["Mu_Step10"]]
    filteredData = as.data.frame(filteredData)
    MuList = unlist(filteredData[,paste0("Mu_Step", seq_len(Nsteps))])
    SDList = unlist(filteredData[,paste0("SD_Step", seq_len(Nsteps))])
    OptModel = OptimalModel_NormDist_Minimise(
        SeqLen = Nsteps,
        muList = MuList,
        sdnList = SDList
    )
    tmpDF = data.frame(
        Position = seq(1, Nsteps, 1),
        R_squared = rep(round(filteredData$R_squared, digits = 3), Nsteps),
        Mu = MuList[1:(Nsteps)],
        SD = SDList[1:(Nsteps)],
        PearsonR = rep(filteredData$PearsonR, Nsteps),
        optimalThreshold = OptModel$OptimalThreshold[1:(Nsteps)]
    )
    ggplotDF = rbind(ggplotDF, tmpDF)
}
source("ExperimentPrograms/trialGeneration/sineWaveFunctions.R")
Nsteps = 10
Positions = seq(1, Nsteps, 1) 
starting = 1000
increasTroughMuList = increasTroughMuFunc(Positions, seq_len = Nsteps) # Create Mean value at each position
increasTroughMuList = round(increasTroughMuList, 5)
decreasTroughMuList = decreasTroughMuFunc(Positions, seq_len = Nsteps) # Create reverse pattern Mean value at each position
decreasTroughMuList = round(decreasTroughMuList, 5)
increasTroughSDList = rep(max(abs(increasTroughMuList-starting)), Nsteps) # Create standard deviation at each position

decreasTroughSDList = rep(max(abs(decreasTroughMuList-starting)), Nsteps) # Create reverse pattern standard deviation at each position

OptModel <- OptimalModel_NormDist_Minimise(
    SeqLen = Nsteps,
    muList = increasTroughMuList,
    sdnList = increasTroughSDList
)
tmpDF <- data.frame(
    Position = seq(1, Nsteps, 1),
    Mu = increasTroughMuList,
    SD = increasTroughSDList,
    PearsonR = rep(cor.test(
        OptModel[1:(Nsteps-1), "Position"],
        OptModel[1:(Nsteps-1), "OptimalThreshold"]
    )$estimate, Nsteps),
    R_squared = rep(paste0(round(summary(lm(OptModel[1:(Nsteps-1), "OptimalThreshold"] ~ OptModel[1:(Nsteps-1), "Position"]))$r.squared, digits = 3),"-Late Big Sale"), Nsteps),
    optimalThreshold = OptModel$OptimalThreshold[1:(Nsteps)]
)
ggplotDF = rbind(ggplotDF, tmpDF)

OptModel <- OptimalModel_NormDist_Minimise(
    SeqLen = Nsteps,
    muList = decreasTroughMuList,
    sdnList = decreasTroughSDList
)
tmpDF <- data.frame(
    Position = seq(1, Nsteps, 1),
    Mu = decreasTroughMuList,
    SD = decreasTroughSDList,
    PearsonR = rep(cor.test(
        OptModel[1:(Nsteps-1), "Position"],
        OptModel[1:(Nsteps-1), "OptimalThreshold"]
    )$estimate, Nsteps),
    R_squared = rep(paste0(round(summary(lm(OptModel[1:(Nsteps-1), "OptimalThreshold"] ~ OptModel[1:(Nsteps-1), "Position"]))$r.squared, digits = 3),"-Early Big Sale"), Nsteps),
    optimalThreshold = OptModel$OptimalThreshold[1:(Nsteps)]
)
ggplotDF = rbind(ggplotDF, tmpDF)
p_optimalThreshold = ggplot(ggplotDF%>%filter(Position!=Nsteps & R_squared != "0.901-Stationary distribution"), aes(x = Position, y = optimalThreshold, color = as.factor(R_squared))) +
    geom_line(size = 2) +
    labs(#title = "",
         x = "Position",
         y = "Optimal Threshold",
         color = "R-squared Linear Model") +
    scale_color_brewer(palette = "Set1") +
    theme(
        panel.background = element_blank(),
        panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
        panel.grid.major.x = element_line(color = "grey", linetype = "dotted"),
        plot.title = element_text(size = 12, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 18, color = "black", face = "bold"),
        axis.text = element_text(size = 14, color = "black"),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 16, face = "bold")
    )+
    scale_x_continuous(breaks = seq(1, Nsteps, 1)) # +

ggsave("./LTMRobustness/FindLeastLinearEnv/results/Figures/optimal_threshold.png", plot = p_optimalThreshold, width = 8, height = 6)

# Export the threshold examples and numerical summaries used in the manuscript.
# write.csv(ggplotDF, "LTMRobustness/FindLeastLinearEnv/results/figure11a_threshold_curves.csv", row.names = FALSE)
v <- SimData$BestLTM_eff_timing
robustness_summary <- data.frame(N_environments = nrow(SimData),
    median_R_squared = median(SimData$R_squared, na.rm = TRUE),
    n_undefined_R_squared = sum(is.na(SimData$R_squared)),
    median_cost_gap_percent = 100 * median(SimData$BestLTM_Opt_Diff_Percentage),
    median_efficiency_percent_finite_only = 100 * median(v[is.finite(v)]),
    n_nonfinite_efficiencies = sum(!is.finite(v)),
    median_near_optimal_percent = 100 * median(SimData$Near_Optimal_Percentage),
    median_near_best_LTM_percent = 100 * median(SimData$Near_BestLTM_Percentage))
write.csv(robustness_summary, "LTMRobustness/FindLeastLinearEnv/results/robustness_summary.csv", row.names = FALSE)
