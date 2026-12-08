# Functions to generate sine wave Mu for tiralGeneration

# Used in 3 files: 1) pricePatternPlot.R, 2) stoppingTrials_sineWave.R, and 3) pricePatternViolinPlot.R,  .

increasTroughMuFunc <- function(x, seq_len){
  starting <- 1000
  Nstage <- ceiling(seq_len / 4)
  stage <- ceiling((x - 0.5) / 4)
  drift <- 100 * sin((x - 0.5) / 2 * pi)
  drift <- ifelse(drift < 0, drift * stage, drift)
  y <- starting + drift
  return(y)
} # function of sine wave

decreasTroughMuFunc <- function(x, seq_len){
  starting <- 1000
  Nstage <- ceiling(seq_len / 4)
  stage <- ceiling((x - 0.5) / 4)
  drift <- 100 * sin((x - 0.5) / 2 * pi)
  drift <- ifelse(drift < 0, drift * (Nstage - stage), drift)
  y <- starting + drift
  return(y)
} # function of reverse sine wave