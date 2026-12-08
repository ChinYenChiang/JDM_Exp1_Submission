# Run from JDM_Exp1_Submission in a fresh R session: Rscript reproduce.R
# Outputs are written by each script to its functional folder (see README.md).
# Deterministic analyses and seeded simulations run below in dependency order.
# Unseeded estimation calls remain commented out and use the supplied fit results.

# Stimulus generation had no recorded seed. Retain the actual experimental prices;
# uncommenting this call creates NEW prices and replaces generateTrials_sineWave.js.
# source("ExperimentPrograms/trialGeneration/stoppingTrials_sineWave.R")
source("ExperimentPrograms/trialGeneration/pricePatternViolinPlot.R")

# Raw task exports -> trial JSON -> decision-level analysis data and optimal agents.
source("ExpDataCleaning/DataCleaning.r")
source("ExpDataCleaning/SsDataCleaner.r")
source("DemographicSummary/Demographics.r")

# This script also sources empirical price summary.r; its random-agent baseline
# uses set.seed(42), so it is regenerated rather than treated as an optional stage.
source("EmpiricalAnalysis/mean purchase price plot.r")

# Empirical JAGS chains had no recorded chain-specific RNG seeds. Use the supplied
# SuperBigPosteriorSample_20260701.csv; a new fit will have Monte Carlo variation.
# source("JAGSModelFitParticipants/JAGS_Model_Run.r")
source("JAGSModelFitParticipants/ConvergenceCheck.r")

# Bridge sampling has no fixed worker RNG seeds. Use the supplied empirical
# LogMarginalLikelihood_AllModels_AllSubjects_20260701.csv for model comparisons.
# source("JAGSModelFitParticipants/logMarginalLikelihood_Run.r")
source("JAGSModelFitParticipants/BayesFactorAnalysis.r")
source("JAGSModelFitParticipants/MarginalLikelihood_Threshold_Plots_Creator.r")
source("EmpiricalAnalysis/stopping probability plot.r")

# The 50,000-environment robustness simulation uses set.seed(42). This is a long
# computation and runs by default, followed by its figures and numerical summaries.
source("LTMRobustness/FindLeastLinearEnv/SimulationToFindLeastLinearEnv.r")
source("LTMRobustness/FindLeastLinearEnv/RobustnessPlots.r")

# Recovery generation uses set.seed(42) AND the supplied empirical posterior file from JAGSModelFitParticipants.
# Keep that input fixed when comparing generated data with the supplied decisions.
source("ModelRecovery/modelRecovery_fakeDataGenerator.r")

# Recovery JAGS chains had no recorded chain-specific RNG seeds. Use the completed
# SuperBigPosteriorSample_20261208_FullRun.csv from the author's current rerun.
# source("ModelRecovery/modelRecovery_JAGS_Model_Run.r")

# These deterministic stages require that completed posterior file. They cannot
# run while it is missing or still being written (see the current status in README).
source("ModelRecovery/modelRecovery_ConvergenceCheck.r")
source("ModelRecovery/modelRecovery_dataPrep_BeforeRunLogMarginalLikelihood.r")

# Recovery bridge sampling has no fixed worker RNG seeds. Use the completed
# LogMarginalLikelihood_AllModels_FakeData_2026-12-08.csv from the current rerun.
# source("ModelRecovery/modelRecovery_logMarginalLikelihood_Run.r")
source("ModelRecovery/modelRecovery_BayesFactorAnalysis.r")
