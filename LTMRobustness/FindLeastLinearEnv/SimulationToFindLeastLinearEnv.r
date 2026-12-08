# Retained from LTMRobustness/FindLeastLinearEnv/SimulationToFindLeastLinearEnv.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
source("vendor/OptimalStoppingAnalyseR_functions.R")
library(dplyr)
library(dplyr)
Nsteps <- 10
Nsim <- 50000  # Number of simulations
set.seed(42) # for reproducibility
MuUpper <- 1500
MuLower <- 500
SDUpper <- 200
SDLower <- 10
tolerance_opt_DiffPercent <- 0.02
tolerance_BestLTM_DiffPercent <- 0.02
gamma <- 0.03
source("LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/estimate_linear_calculator.R")
source("LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/threshold_functions.R")
source("LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/policy_efficiency_functions.R")
simulate_once <- function(MuUpper, MuLower, SDUpper, SDLower, gamma, tolerance_opt_DiffPercent, tolerance_BestLTM_DiffPercent) {
    MuList <- round(runif(Nsteps, MuLower, MuUpper))
    SDList <- rep(round(runif(1, SDLower, SDUpper)), Nsteps)
    MuDF <- as.data.frame(t(MuList))
    colnames(MuDF) <- paste0("Mu_Step", seq_len(Nsteps))
    SDDF <- as.data.frame(t(SDList))
    colnames(SDDF) <- paste0("SD_Step", seq_len(Nsteps))

    Loss_Eff_DF = comparisonTableCreator(MuList, SDList[1], gamma = gamma)$results
    Timing_Cost = Loss_Eff_DF$cost[Loss_Eff_DF$policy == "timing"]
    BestLTM_Loss_Eff = Loss_Eff_DF[Loss_Eff_DF$policy == "bestEV linear",]
    BestLTM_Opt_Diff_Percentage = BestLTM_Loss_Eff$loss / Loss_Eff_DF$cost[Loss_Eff_DF$policy == "optimal"]
    BestLTM_eff_timing = BestLTM_Loss_Eff$eff_timing

    PecentageDiffResults <- NearOptimalPercentage_Calculator(
      mu = MuList,
      sigma = SDList[1],
      tolerance_opt_DiffPercent = tolerance_opt_DiffPercent,
      tolerance_BestLTM_DiffPercent = tolerance_BestLTM_DiffPercent,
      SURFACE_PLOT = FALSE,
      PLOTPATH = "LTMRobustness/FindLeastLinearEnv/Cost_Efficiency_Function/example",
      ConditionName = "Example"
    )
    Tolerable_BestLTM_Diff_Percentage = PecentageDiffResults$Near_BestLTM_Percentage
    Tolerable_Optimal_Diff_Percentage = PecentageDiffResults$Near_Optimal_Percentage

    OptModel <- OptimalModel_NormDist_Minimise(
        SeqLen = Nsteps,
        muList = MuList,
        sdnList = SDList
    )

    PearsonR <- cor.test(
    OptModel[1:(Nsteps-1), "Position"],
    OptModel[1:(Nsteps-1), "OptimalThreshold"]
    )$estimate
    PearsonRDf <- as.data.frame(t(PearsonR))
    colnames(PearsonRDf) <- "PearsonR"

    Rsquared = summary(lm(OptModel[1:(Nsteps-1), "OptimalThreshold"] ~ OptModel[1:(Nsteps-1), "Position"]))$r.squared

    RsquaredDf <- as.data.frame(t(Rsquared))
    colnames(RsquaredDf) <- "R_squared"

    Delta_OptimalThreshold <- diff(OptModel$OptimalThreshold[1:(Nsteps-1)])
    mean_Delta <- mean(Delta_OptimalThreshold)
    sd_Delta <- sd(Delta_OptimalThreshold)
    CV_Delta <- abs(sd_Delta / mean_Delta)

    cbind(RsquaredDf, CV_Delta, Timing_Cost, PecentageDiffResults, BestLTM_Opt_Diff_Percentage, BestLTM_eff_timing, MuDF, SDDF, PearsonRDf)
}
SimList <- replicate(Nsim, simulate_once(MuUpper, MuLower, SDUpper, SDLower,  gamma, tolerance_opt_DiffPercent, tolerance_BestLTM_DiffPercent), simplify = FALSE)
SimData <- do.call(rbind, SimList)
if(!dir.exists("./LTMRobustness/FindLeastLinearEnv/SimData")) {
  dir.create("./LTMRobustness/FindLeastLinearEnv/SimData", recursive = TRUE)
}
data.table::fwrite(SimData, "./LTMRobustness/FindLeastLinearEnv/SimData/SimData.csv")
