# Retained from BayesFactor/log_posterior_functions.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
LTM_param_list = c("LTM_beta", "LTM_initialThreshold", "LTM_slopeofThreshold")

lb_LTM = c(
    LTM_beta = 0,
    LTM_initialThreshold = 300,
    LTM_slopeofThreshold = 0
)
ub_LTM = c(
    LTM_beta = Inf,
    LTM_initialThreshold = 1600,
    LTM_slopeofThreshold = Inf
)
log_posterior_LTM = function(params, data){

    LTM_beta <- params["LTM_beta"]
    LTM_initialThreshold <- params["LTM_initialThreshold"]
    LTM_slopeofThreshold <- params["LTM_slopeofThreshold"]
    Price <- data$Price # length = number of responses
    Step <- data$Step # length = number of responses
    response <- data$response # length = number of responses
    PriceMin <- data$PriceMin # a numeric value
    PriceMax <- data$PriceMax # a numeric value
    BestFutureDistEV <- data$BestFutureDistEV # length = number of response
    BestFutureDistDistance <- data$BestFutureDistDistance # length = number of response
    MaxBestFutureDistDistance <- data$MaxBestFutureDistDistance # length = number of response
    MissedBestPrice <- data$MissedBestPrice # length = number of response
    nSteps <- data$nSteps # a numeric value
    InfoRatio = data$InfoRatio # length = number of response
    minInfoRatio = data$minInfoRatio # a numeric value
    maxInfoRatio = data$maxInfoRatio # a numeric value

    LTMtau <- LTM_initialThreshold + LTM_slopeofThreshold * (0:(nSteps-2)) 
    
    acceptProb <- 1 / (1 + exp(-LTM_beta * (LTMtau[Step] - Price))) # `Step` is a vector indicate the position that each decision is made at
    acceptProb <- pmin(pmax(acceptProb, 0.01), 0.99) # match JAGS bounds
    
    log_lik <- sum(dbinom(response, size = 1, prob = acceptProb, log = TRUE))

    log_prior_beta <- log(truncnorm::dtruncnorm(LTM_beta, a = 0, b = Inf, mean = 0, sd = 0.1)) 

    log_prior_initial <- ifelse(
        LTM_initialThreshold >= PriceMin & LTM_initialThreshold <= PriceMax,
        dunif(LTM_initialThreshold, min = PriceMin, max = PriceMax, log = TRUE),
        -Inf
    )

    log_prior_slope <- log(truncnorm::dtruncnorm(LTM_slopeofThreshold, a = 0, b = Inf, mean = 0, sd = 100))

    log_post <- log_lik + log_prior_beta + log_prior_initial + log_prior_slope

    return(log_post)
        
}
VVM_param_list = c("VVM_beta", paste0("VVMtau[", 1:9, "]"))
lb_VVM = c(
    VVM_beta = 0,
    rep(300, 9)
)
ub_VVM = c(
    VVM_beta = Inf,
    rep(1600, 9)
)
names(lb_VVM) = VVM_param_list
names(ub_VVM) = VVM_param_list
log_posterior_VVM = function(params, data){

    Price <- data$Price
    Step <- data$Step
    response <- data$response
    PriceMin <- data$PriceMin
    PriceMax <- data$PriceMax
    BestFutureDistEV <- data$BestFutureDistEV
    BestFutureDistDistance <- data$BestFutureDistDistance
    MaxBestFutureDistDistance <- data$MaxBestFutureDistDistance
    MissedBestPrice <- data$MissedBestPrice
    nSteps <- data$nSteps
    InfoRatio = data$InfoRatio
    minInfoRatio = data$minInfoRatio
    maxInfoRatio = data$maxInfoRatio

    VVM_beta <- params["VVM_beta"]
    VVM_tau <- params[paste0("VVMtau[", 1:(nSteps-1), "]" )]

    VVMtau <- VVM_tau

    acceptProb <- 1 / (1 + exp(-VVM_beta * (VVMtau[Step] - Price)))
    acceptProb <- pmin(pmax(acceptProb, 0.01), 0.99) # match JAGS bounds
    log_lik <- sum(dbinom(response, size = 1, prob = acceptProb, log = TRUE))

    log_prior_beta <- log(truncnorm::dtruncnorm(VVM_beta, a = 0, b = Inf, mean = 0, sd = 0.1))
    log_prior_threshold <- ifelse(
        all(VVMtau >= PriceMin) & all(VVMtau <= PriceMax), # check if all thresholds are within bounds, shouldn't happen but just in case
        sum(dunif(VVMtau, min = PriceMin, max = PriceMax, log = TRUE)),
        -Inf
    )

    log_post <- log_lik + log_prior_beta + log_prior_threshold

    return(log_post)
}

Far_FGM_param_list = c("Far_FGM_beta", "Far_FGM_slope")
lb_Far_FGM = c(
    Far_FGM_beta = 0,
    Far_FGM_slope = -Inf
)
ub_Far_FGM = c(
    Far_FGM_beta = Inf,
    Far_FGM_slope = 0
)
log_posterior_Far_FGM = function(params, data){
    Price <- data$Price
    Step <- data$Step
    response <- data$response
    PriceMin <- data$PriceMin
    PriceMax <- data$PriceMax
    BestFutureDistEV <- data$BestFutureDistEV
    BestFutureDistDistance <- data$BestFutureDistDistance
    MaxBestFutureDistDistance <- data$MaxBestFutureDistDistance
    MissedBestPrice <- data$MissedBestPrice
    nSteps <- data$nSteps
    InfoRatio = data$InfoRatio
    minInfoRatio = data$minInfoRatio
    maxInfoRatio = data$maxInfoRatio

    Far_FGM_beta <- params["Far_FGM_beta"]
    Far_FGM_slope <- params["Far_FGM_slope"]

    Far_FGMtau <- BestFutureDistEV + Far_FGM_slope * MaxBestFutureDistDistance

    acceptProb <- 1 / (1 + exp(-Far_FGM_beta * (Far_FGMtau - Price)))
    acceptProb <- pmin(pmax(acceptProb, 0.01), 0.99) # match JAGS bounds
    
    log_lik <- sum(dbinom(response, size = 1, prob = acceptProb, log = TRUE))

    log_prior_beta <- log(truncnorm::dtruncnorm(Far_FGM_beta, a = 0, b = Inf, mean = 0, sd = 0.1))
    
    log_prior_slope <-log(truncnorm::dtruncnorm(Far_FGM_slope, a = -Inf, b = 0, mean = 0, sd = 100))
    
    log_post <- log_lik + log_prior_beta + log_prior_slope

    return(log_post)
}
ContaminantModel_param_list = c("ContaminantTau")
lb_ContaminantModel = c(
    ContaminantTau = 0
)
ub_ContaminantModel = c(
    ContaminantTau = 1
)
log_posterior_ContaminantModel = function(params, data){

    Price <- data$Price
    Step <- data$Step
    response <- data$response
    PriceMin <- data$PriceMin
    PriceMax <- data$PriceMax
    BestFutureDistEV <- data$BestFutureDistEV
    BestFutureDistDistance <- data$BestFutureDistDistance
    MaxBestFutureDistDistance <- data$MaxBestFutureDistDistance
    MissedBestPrice <- data$MissedBestPrice
    nSteps <- data$nSteps
    InfoRatio = data$InfoRatio
    minInfoRatio = data$minInfoRatio
    maxInfoRatio = data$maxInfoRatio

    ContaminantTau <- params["ContaminantTau"]

    acceptProb <- ContaminantTau
    acceptProb <- pmin(pmax(acceptProb, 0.01), 0.99) # match JAGS bounds
    
    log_lik <- sum(dbinom(response, size = 1, prob = acceptProb, log = TRUE))

    log_prior_tau <- dbeta(ContaminantTau, 4, 1, log = TRUE)

    log_post <- log_lik + log_prior_tau

    return(log_post)
}
F_LTM_dbeta_param_list = c("F_LTM_dbeta_beta", "F_LTM_dbeta_initialThreshold", "F_LTM_dbeta_slopeofThreshold", "F_LTM_dbeta_period") 

lb_F_LTM_dbeta = c(
    F_LTM_dbeta_beta = 0,
    F_LTM_dbeta_initialThreshold = 300,
    F_LTM_dbeta_slopeofThreshold = 0,
    F_LTM_dbeta_period = 0
)

ub_F_LTM_dbeta = c(
    F_LTM_dbeta_beta = Inf,
    F_LTM_dbeta_initialThreshold = 1600,
    F_LTM_dbeta_slopeofThreshold = Inf,
    F_LTM_dbeta_period = 1
)

names(lb_F_LTM_dbeta) = F_LTM_dbeta_param_list[1:4]
names(ub_F_LTM_dbeta) = F_LTM_dbeta_param_list[1:4]

log_posterior_F_LTM_dbeta = function(params, data){

    Price <- data$Price
    Step <- data$Step
    response <- data$response
    PriceMin <- data$PriceMin
    PriceMax <- data$PriceMax
    BestFutureDistEV <- data$BestFutureDistEV
    BestFutureDistDistance <- data$BestFutureDistDistance
    MaxBestFutureDistDistance <- data$MaxBestFutureDistDistance
    MissedBestPrice <- data$MissedBestPrice
    nSteps <- data$nSteps
    InfoRatio = data$InfoRatio
    minInfoRatio = data$minInfoRatio
    maxInfoRatio = data$maxInfoRatio

    F_LTM_dbeta_beta <- params["F_LTM_dbeta_beta"]
    F_LTM_dbeta_initialThreshold <- params["F_LTM_dbeta_initialThreshold"]
    F_LTM_dbeta_slopeofThreshold <- params["F_LTM_dbeta_slopeofThreshold"]
    F_LTM_dbeta_period <- params["F_LTM_dbeta_period"]
    F_LTM_dbeta_CriticalStep = 1 + (nSteps-2) * F_LTM_dbeta_period

    F_LTM_dbeta_tau = F_LTM_dbeta_initialThreshold + 
    (c(1:(nSteps-1)) > F_LTM_dbeta_CriticalStep) * (c(1:(nSteps-1)) - F_LTM_dbeta_CriticalStep) * F_LTM_dbeta_slopeofThreshold

    acceptProb <- 1 / (1 + exp(-F_LTM_dbeta_beta * (F_LTM_dbeta_tau[Step] - Price)))
    acceptProb <- pmin(pmax(acceptProb, 0.01), 0.99) # match JAGS bounds

    log_lik <- sum(dbinom(response, size = 1, prob = acceptProb, log = TRUE))

    log_prior_beta <- log(truncnorm::dtruncnorm(F_LTM_dbeta_beta, a = 0, b = Inf, mean = 0, sd = 0.1))

    log_prior_initial <- ifelse(
        F_LTM_dbeta_initialThreshold >= PriceMin & F_LTM_dbeta_initialThreshold <= PriceMax,
        dunif(F_LTM_dbeta_initialThreshold, min = PriceMin, max = PriceMax, log = TRUE),
        -Inf
    ) # Bridge sampling does not support discrete priors, so we use a uniform prior for the initial threshold instead(the prior is dcat() in JAGS)

    log_prior_slope <- log(truncnorm::dtruncnorm(F_LTM_dbeta_slopeofThreshold, a = 0, b = Inf, mean = 0, sd = 100))

    log_prior_period <- dbeta(F_LTM_dbeta_period, shape1 = 1, shape2 = 1, log = TRUE) # log_prior_period is always 0 with this prior distribution as it's uniform. 

    log_post <- log_lik + log_prior_beta + log_prior_initial + log_prior_slope + log_prior_period

    return(log_post)
}

