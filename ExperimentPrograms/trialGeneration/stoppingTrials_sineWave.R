library(jsonlite)

## Load the sine wave functions
source("ExperimentPrograms/trialGeneration/sineWaveFunctions.R")

nTrials = 50 # number of trials for experiment
# nTrials = 5 # number of trials for testing

nSteps = 10 # number of position

Positions = (1:nSteps)

starting = 1000

increasTroughMuList = increasTroughMuFunc(Positions, seq_len = nSteps) # Create Mean value at each position

decreasTroughMuList = decreasTroughMuFunc(Positions, seq_len = nSteps) # Create reverse pattern Mean value at each position

increasTroughSDList = rep(max(abs(increasTroughMuList-starting)), nSteps) # Create standard deviation at each position

decreasTroughSDList = rep(max(abs(decreasTroughMuList-starting)), nSteps) # Create reverse pattern standard deviation at each position

acc_min = 300
acc_max = 1600

conditions <- c("increasTrough","decreasTrough")

outj <- {}
outj$increasTrough <- {}
outj$decreasTrough <- {}

# Generate trials: decrease trough trial are derived from the increase trough trial by swapping the prices of 3rd|4th and 7th|8th positions

for (trial in 1:nTrials){
  OK = FALSE
  while (!OK){
    increasTroughPriceList = rnorm(nSteps, increasTroughMuList, increasTroughSDList)
    increasTroughPriceList = round(increasTroughPriceList, 2)
    
    decreasTroughPriceList = rnorm(nSteps, decreasTroughMuList, decreasTroughSDList)
    decreasTroughPriceList = round(decreasTroughPriceList, 2)

    decreasTroughPriceList = increasTroughPriceList
    decreasTroughPriceList[c(3,4,7,8)] = increasTroughPriceList[c(7,8,3,4)]

    if (all(increasTroughPriceList<acc_max) && all(increasTroughPriceList>acc_min) && all(decreasTroughPriceList<acc_max) && all(decreasTroughPriceList>acc_min)){
      OK = TRUE
      outj$increasTrough[[trial]] = list(
        problem_id = paste0(conditions[1],"_", trial),
        priceList = increasTroughPriceList
      )

      outj$decreasTrough[[trial]] = list(
        problem_id = paste0(conditions[2],"_", trial),
        priceList = decreasTroughPriceList
      )
    }
  }
}

outtxt = toJSON(outj,pretty=T)

write(paste0("allseqs = ",outtxt), file="ExperimentPrograms/generateTrials_sineWave.js")
