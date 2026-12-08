# Data and code archive for article in prepared: People set near-optimal buying price thresholds when the price is likely to be good: a computational modeling analysis of optimal stopping in complex, changing environments

Chin-Yen Chiang, Simon Farrell, and Zach Howard

## Run the analyses

Use R 4.4.2 or a compatible version. Install the packages used by the default analyses:

```r
install.packages(c("jsonlite", "dplyr", "tidyr", "data.table", "ggplot2",
                   "patchwork", "ggpubr", "gridExtra", "coda", "scales", "truncnorm"))
```

Set the working directory to `JDM_Exp1_Submission`, start a fresh R session, and run `source("reproduce.R")`, or run `Rscript reproduce.R` from that directory. Scripts write tables and figures to the locations below and replace existing outputs. There are no command-line options or separate optional launcher.

`reproduce.R` sources the necessary scripts in dependency order. It repeats deterministic analyses and simulations with recorded seeds: the 10,000-agent random baseline, recovery-data generation, and the 50,000-environment robustness simulation all use `set.seed(42)`. 

<!-- Figure 2 (i.e., the experiment trial demonstration plot) is a retained task screenshot rather than an analysis-generated figure. -->

The empirical and recovery JAGS fits have no recorded random seeds, and their bridge-sampling programs have no fixed random seeds. Therefore, theses programs' `source()` calls are retained but commented out, with reasons and the saved inputs used instead. Re-running these estimates can change posterior samples, marginal likelihoods, model selection, and derived summaries. The stimulus (i.e., prices in experiment) generator is not run automatically, as the current archive includes the price sequences actually used in the experiment. Simulations with fixed random seeds are rerun using the supplied data. These include the model recovery simulation, which uses the saved posterior samples from models fitted to participants’ data. Reproducing these simulations requires the same code, input data, and compatible software.

To run a commented estimation step, uncomment its call and run the subsequent stages in order. This additionally requires JAGS and the R packages `rjags`, `doParallel`, `foreach`, `bridgesampling`, `benchmarkme`, and `pryr`. Estimation may require considerable time, RAM, and disk space.

**Current recovery status (8 December 2026):** the author is rerunning the recovery fits. The downstream recovery calls expect the completed `ModelRecovery/results/SuperBigPosteriorSample_20261208_FullRun.csv` and `LogMarginalLikelihood_AllModels_FakeData_2026-12-08.csv`. These files must be complete before running the recovery section. Missing results cause the corresponding `source()` call to stop; the entry point does not silently skip that analysis. The revised recovery pipeline has not yet been verified end to end.

## Folders and scripts

All paths below are relative to this folder. Shared helper functions are sourced by the scripts that need them.

| Folder | Contents and script functions |
|---|---|
| `jatos_results_data/` | Raw data for the 120 participants we recruited from Prolific, an online experiment platform, which was exported from our JATOS Server. |
| `ExpDataCleaning/` | `DataCleaning.r` converts the raw exports into participant trial records in `jsonData/`; `SsDataCleaner.r` expands them into the decision table and adds optimal policy agents and predictors in `results/CleanedData/`. |
| `DemographicData/` | De-identified age, sex, and country-of-residence observations. The original data exported from Prolific is stored in private github repo. The `Time taken` column was taken out to avoid potential linkage between participants' demographic data exported from Prolific and experiment raw data exported from JATOS|
| `DemographicSummary/` | `Demographics.r` writes demographic summaries to `tables/`. |
| `EmpiricalAnalysis/` | `empirical price summary.r` summarizes purchase prices; `mean purchase price plot.r` sources that summary and regenerates the seeded random baseline and Figure 3; `stopping probability plot.r` produces Figures 4-5 and their plotting tables. Outputs: `results/` and `results/Figures/`. |
| `JAGSModelFitParticipants/` | `JAGS_Model_Run.r` fits the participant models; `ConvergenceCheck.r` summarizes stored posterior samples; `logMarginalLikelihood_Run.r` estimates model evidence; `BayesFactorAnalysis.r` compares models; `MarginalLikelihood_Threshold_Plots_Creator.r` reconstructs thresholds and predictions for Figures 7-10. `log_posterior_functions.r` supplies the bridge-sampling densities. Outputs and retained estimates: `results/`; figures: `results/Figures/`. |
| `ModelRecovery/` | `modelRecovery_fakeDataGenerator.r` generates decisions and parameters in `SimData/`; `modelRecovery_JAGS_Model_Run.r` fits them; `modelRecovery_ConvergenceCheck.r` summarizes the fits; `modelRecovery_dataPrep_BeforeRunLogMarginalLikelihood.r` prepares per-agent bridge inputs; `modelRecovery_logMarginalLikelihood_Run.r` estimates evidence; `modelRecovery_BayesFactorAnalysis.r` exports confusion tables. Estimation outputs: `results/`. |
| `LTMRobustness/FindLeastLinearEnv/` | `SimulationToFindLeastLinearEnv.r` generates and evaluates 50,000 environments; `RobustnessPlots.r` produces Figure 11 and summary tables. `Cost_Efficiency_Function/` supplies threshold, expected-cost, optimization, and grid calculations. This folder currently stores `SimData.csv`, numerical exports, and figures alongside the scripts. |
| `ExperimentPrograms/` | Task instructions, fixed price sequences, assets, and experiment materials. `trialGeneration/pricePatternViolinPlot.R` regenerates Figure 1 and its highlighted task variants here; `stoppingTrials_sineWave.R` is the unseeded price generator; `sineWaveFunctions.R` defines the experimental distributions. |
| `jagsModels/` | The five fitted model definitions. |
| `vendor/` | The required optimal-stopping function from `OptimalStoppingAnalyseR`. |
| `ManuscriptFigures/` | Retained manuscript images; generated outputs are written to the analysis folders above. |

## Experiment Programs

Participants recruited through Prolific accessed the experiment via a link to our JATOS server. The experiment consisted of four components, presented in the following order:

1. Informed consent: `ExperimentPrograms/consent/consent.html`
2. Condition assignment: `ExperimentPrograms/assignCondition.html`
3. Main task: `ExperimentPrograms/experiment.html`
4. Debriefing: `ExperimentPrograms/debrief/debrief.html`

The `ExperimentPrograms/ImageMaterials/` folder contains animated icons created by Freepik (Flaticon). The PNG files whose names begin with `PricePatternViolinPlot` show the price distribution for each week. In these filenames, `decreasTrough` and `DecreasAmplitude` refer to the **early-big-sale** condition; `increasTrough` and `IncreasAmplitude` refer to the **late-big-sale** condition.

## Observed data and variable definitions

`decreasTrough` means **early-big-sale**; `increasTrough` means **late-big-sale**. Prices and thresholds use hypothetical ticket-price units; response times use milliseconds. There are 50 fixed sequences per condition and 10 weeks per sequence. Sequence identity and presentation order are different variables.

### Raw task exports and intermediate trial records

`jatos_results_data/study_result_*/comp-result_*/data.txt` contains a JSON array of jsPsych events. These exports preserve task observations preceding the analysis-table filtering. Consent components and recruitment identifiers are excluded. The fields needed to interpret the retained observations and the cleaning scripts are:

| Field | Meaning |
|---|---|
| `studyResultId` | Pseudonymous task-record identifier assigned by JATOS, used as `SubjectID`. |
| `problem_id`, `trial_number` | Fixed sequence identifier and its presentation order to each participant (1-50). |
| `current_step`, `current_price` | Zero-based week (0-9) and displayed price on a decision event. |
| `response`, `rt` | `b` = buy, `c` = continue, null = no response or a non-decision event; response time in milliseconds. |
| `resList`, `rtList`, `trialPriceList` | Feedback-event lists of that trial's decisions, response times, and presented prices, consumed by the data cleaner. |
| `trial_type`, `trial_index`, `time_elapsed` | Event type, event index, and cumulative task-component time in milliseconds; distinguish instructions, decisions, and feedback. |
| `stimulus`, `success`, `timeout` | Displayed HTML and event/completion metadata; interpreted together with the event type. |

`ExpDataCleaning/jsonData/<SubjectID>.json` has one instruction record followed by 50 trial records. `roundOrder` is `instruction` or presentation order 1-50; `SubjectID`, `condition`, and `problemID` identify the record; `RTList`, `choiceList`, and `trialPriceList` preserve the within-trial observations; `StopWeek` and `StopPrice` are the final presented week and price. The instruction row's `RTList` stores instruction-completion elapsed time.

### Main decision table

`ExpDataCleaning/results/CleanedData/fullSsDataFrame.csv` is the primary analysis dataset. One row is one observed decision, keyed by `SubjectID + Condition + ProblemID + Step`. It contains human observations and two constructed optimal reference agents. It removes rows without a human response and adds derived predictors, so it is a cleaned analysis table rather than a lossless raw export. The final week is forced and is excluded from model likelihoods.

| Column | Meaning |
|---|---|
| `SubjectID` | Participant identifier; IDs beginning `OptimalStrategy_` identify constructed reference agents following the optimal policy, not participants. |
| `Condition`, `ProblemID` | Experimental condition and fixed price-sequence identifier. |
| `Price`, `Step`, `SsChoice`, `RT` | Displayed price, one-based week (1-10), buy/continue response (`b`/`c`), and response time. |
| `problemOrder` | Sequence presentation order (1-50); missing for optimal agents. |
| `OptimalThreshold`, `OptimalChoice`, `isSsChoiceOptimal` | Optimal policy's buying threshold, implied decision, and agreement with the observed response. Human final-week normative values can be missing because purchase is forced. |
| `BestFutureDistEV` | Lowest price-generating distribution mean among future weeks. |
| `BestFutureDistDistance`, `MaxBestFutureDistDistance` | Distance to the nearest/latest future week with that minimum mean; the FGM uses the `MaxBestFutureDistDistance`. Undefined when no future week remains. |
| `Mu`, `SD` | Price-generating distribution mean and standard deviation for this condition and week. |

`DemographicData/prolific_export_de-identification.csv` contains one approved participant per row: `Age` is age in years, `Sex` is the reported category, and `Country of residence` is reported residence. It has no participant-level join to the task IDs. In `DemographicSummary/tables/`, `demographics_age.csv` contains `N`, `mean_age`, `sd_age`, `min_age`, and `max_age`; `demographics_sex.csv` and `demographics_residence.csv` contain category `Var1` and count `Freq`.

## Analysis outputs and table keys

The tables below describe saved inputs and regenerated outputs. `NA`/`NaN` denotes an undefined or missing value. An SE is across participants unless stated otherwise. Original column spelling and capitalization are retained.

### EmpiricalAnalysis/results/

| Table | Row/key and columns |
|---|---|
| `summaryTable.csv` | One condition per row: `Condition`, participant mean purchase price `MeanAcceptPrice`, and between-participant SD `SDAcceptPrice`. |


### JAGSModelFitParticipants/results/

| Table | Row/key and columns |
|---|---|
| `SuperBigPosteriorSample_20260701.csv` | One posterior draw, keyed by `SsId + Chain + Steps`. `Condition` identifies the environment; the remaining columns are model parameters defined below. `Steps` is the saved draw index, not the experimental week. The `Preview` file is only the first 30,000 rows and is not the analysis input. |
| `ParamConvergenceSummary.csv` | Key: `SsId + parameter` (with `condition`). `MAP` is the marginal kernel-density mode, not a joint MAP vector; `posterior_mean` is the posterior mean; `X2.5.`, `X25.`, `X50.`, `X75.`, and `X97.5.` are posterior quantiles; `GR_point_estimate`, `GR_upper_CI`, and `ESS` are coda Gelman-Rubin diagnostics and effective sample size. |
| `LogMarginalLikelihood_AllModels_AllSubjects_20260701.csv` | Key: `SsId + model`. `logMarginalLikelihood_normal` and `_warp3` are medians of three bridge estimates; the corresponding `_min`, `_max`, and `_IQR` fields are the bridge package's error summaries. Model comparison uses the normal-method estimate. |
| `ModelProbabilities_forThresholdPlot_20260701.csv` | Key: `SsId + model`. `Condition` identifies the environment; `logMarginalLikelihood_normal` is model evidence on the log scale; `sumML` is the within-participant sum of exponentiated evidences; `probability` is model probability under equal model priors; `bestModel` identifies its maximum. |
| `ExpData_with_PredictedStopProb.csv` | One reached human decision, keyed as in the main decision table, excluding week 10 and contaminant-selected participants. It retains `SubjectID`, `Condition`, `ProblemID`, `Price`, `Step`, `SsChoice`, `OptimalThreshold`, and `OptimalChoice`, and adds selected `Model`, `SigmoidBeta`, `Threshold`, and model-predicted buying probability `PredictedStopProb`. |

Parameter names retain their original code labels: `VVM` denotes ITM; `Far_FGM` denotes FGM; `F_LTM_dbeta` denotes F-LTM.

| Parameter column(s) | Meaning |
|---|---|
| `LTM_beta`, `VVM_beta`, `Far_FGM_beta`, `F_LTM_dbeta_beta` | Positive logistic response sensitivity, called gamma in the manuscript. |
| `LTM_initialThreshold`, `LTM_slopeofThreshold` | LTM first-week threshold and weekly threshold increase. |
| `VVMtau[1]`-`VVMtau[9]` | Independent buying thresholds for weeks 1-9. |
| `Far_FGM_slope` | FGM adjustment per week of distance to the latest best future distribution. |
| `F_LTM_dbeta_initialThreshold`, `F_LTM_dbeta_slopeofThreshold` | F-LTM initial threshold and increase after its change point. |
| `F_LTM_dbeta_period` | Change-point proportion; critical week = `1 + 8 * period` for the ten-week task. |
| `ContaminantTau` | Constant buying probability; it is not a price threshold. |

### ModelRecovery/SimData/ and ModelRecovery/results/

`SimData/ModelParameterForSimulation.csv` has one generating agent per row, identified by `FakeDataId`; its parameter columns use the definitions above. Each `SimData/FakeData_<model>.csv` has one retained simulated decision per row, keyed by `FakeDataId + Condition + SequenceId + Step`.

| Simulated-decision column | Meaning |
|---|---|
| `FakeDataId`, `Condition`, `SequenceId`, `Step`, `Price` | Generating agent, environment, fixed sequence, one-based week, and displayed price. |
| `Threshold`, `Deterministic` | Generating threshold and logistic sensitivity, where applicable. |
| `P_Stop`, `RandomDecision` | Generating buying probability and sampled `b`/`c` response; final-week purchase is forced. |
| `FirstStopStep`, `BeforeFirstStopStep` | First buy week within the sequence and indicator used to retain rows through that purchase. |
| `SourceModelName` | Generating strategy label. |
| `BestFutureEV`, `MaxBestFutureDistance` | Minimum future distribution mean and distance to its latest occurrence. |

In `results/`, `SuperBigPosteriorSample_20261208_FullRun.csv`, `fakeData_ParamConvergenceSummary.csv`, and `LogMarginalLikelihood_AllModels_FakeData_2026-12-08.csv` use the posterior, diagnostic, and evidence schemas above, with simulated-agent IDs. `jagsDataList/JagsData_SsId_<id>.rds` stores each agent's likelihood inputs (`response` as 1 = buy/0 = continue, `Price`, `Step`, `nSteps`, `NDecisions`, `PriceMin`, `PriceMax`, `BestFutureDistEV`, `MaxBestFutureDistDistance`); `EachSsPosteriorSampleStorage/PostParam_SsId_<id>.rds` stores that agent's posterior rows for bridge sampling.

`ConfusionMatrix_SourceModel_BestModel_{EarlyBigSale,LateBigSale}_20261208.csv` has one generating model per row (`SourceModel`). `Recover_LTM`, `Recover_F-LTM`, `Recover_FGM`, `Recover_ITM`, and `Recover_Contaminant` contain agent counts, not proportions; `SourceModelTotal` is their row sum. These outputs are pending the current recovery rerun.

### LTMRobustness/FindLeastLinearEnv/

`SimData.csv` in the `SimData` folder has one simulated environment per row; no explicit environment-ID column is stored. Its columns are:

| Column(s) | Meaning |
|---|---|
| `Mu_Step1`-`Mu_Step10`, `SD_Step1`-`SD_Step10` | Generating means and SDs; SD is constant within an environment. |
| `R_squared`, `PearsonR` | R-squared and signed correlation of optimal thresholds with week, excluding the forced final week. |
| `CV_Delta` | Absolute SD/mean ratio of successive optimal-threshold changes. |
| `Timing_Cost`, `Optimal_Cost`, `BestLTM_Cost` | Expected price for a buy-at-minimum-mean-week policy, the optimal policy using the distributional information to calculate threshold in each week, and the grid/multistart optimized linear policy. |
| `Opt_DiffPercent_Tolerance`, `BestLTM_DiffPercent_Tolerance` | Relative-loss tolerances for the near-optimal and near-best-linear parameter grids. |
| `Near_Optimal_Percentage`, `Near_BestLTM_Percentage` | Proportions of the evaluated parameter grid within those tolerances; stored on the 0-1 scale. |
| `BestLTM_Opt_Diff_Percentage`, `BestLTM_eff_timing` | Relative loss versus optimal cost and efficiency versus the timing policy, from the separate single-start fixed-bound linear optimizer. These use a different linear fit from `BestLTM_Cost`; relative loss is stored as a fraction. |

<!-- `figure11a_threshold_curves.csv` contains plotted example curves: `Position` is week, `R_squared` is the curve label, `Mu`/`SD` define its environment, `PearsonR` is its threshold-week correlation, and `optimalThreshold` is its threshold. A curve label plus `Position` identifies a plotted point. -->

`robustness_summary.csv` has one summary row: `N_environments`; `median_R_squared` and `n_undefined_R_squared`; `median_cost_gap_percent`; `median_efficiency_percent_finite_only` and `n_nonfinite_efficiencies`; `median_near_optimal_percent`; and `median_near_best_LTM_percent`. Undefined R-squared values are excluded from its median; non-finite efficiencies are excluded from the efficiency median. Fields ending `_percent` in this summary are percentage (i.e.,multiplied by 100).
