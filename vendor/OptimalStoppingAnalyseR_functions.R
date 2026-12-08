# Exported unchanged in behavior from the installed OptimalStoppingAnalyseR namespace.
# Version 0.0.0.9000; Git commit a41e3bf4947c30f2cbd1bd5ba4af9e1d027df14b.
# Only the function required by the manuscript analyses is retained.
OptimalModel_NormDist_Minimise <- function (SeqLen, muList, sdnList) 
{
    stepSeq = 1:SeqLen
    mu_Rev = rev(muList)
    sdn_Rev = rev(sdnList)
    ExpectedSearchReward_Rev = rep(0, SeqLen)
    OptimThreshold_Rev = rep(0, SeqLen)
    OptimThreshold_Rev[1] = Inf
    ExpectedSearchReward_Rev[1] = mu_Rev[1]
    Mixed_Var_Rev = rep(0, SeqLen)
    Mixed_Var_Rev[1] = sdn_Rev[1]^2
    OptimalAccept_Var_Rev = rep(NA, SeqLen)
    OptimalSearch_Var_Rev = rep(NA, SeqLen)
    for (Posit_Rev in 2:SeqLen) {
        OptimThreshold_Rev[Posit_Rev] = ExpectedSearchReward_Rev[Posit_Rev - 
            1]
        pAccept = pnorm(OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], 
            sdn_Rev[Posit_Rev], lower.tail = TRUE)
        pSearch = pnorm(OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], 
            sdn_Rev[Posit_Rev], lower.tail = FALSE)
        EV_Accept = truncnorm::etruncnorm(-Inf, OptimThreshold_Rev[Posit_Rev], 
            mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev])
        EV_Search = OptimThreshold_Rev[Posit_Rev]
        Var_Accept = truncnorm::vtruncnorm(-Inf, OptimThreshold_Rev[Posit_Rev], 
            mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev])
        Var_Search = Mixed_Var_Rev[Posit_Rev - 1]
        ExpectedSearchReward_Rev[Posit_Rev] = pAccept * EV_Accept + 
            pSearch * EV_Search
        Mixed_Var_Rev[Posit_Rev] = pAccept * Var_Accept + pSearch * 
            Var_Search + pAccept * pSearch * (EV_Accept - EV_Search)^2
        OptimalAccept_Var_Rev[Posit_Rev] = Var_Accept
        OptimalSearch_Var_Rev[Posit_Rev] = Var_Search
    }
    return(data.frame(Position = stepSeq, mu = rev(mu_Rev), sdn = rev(sdn_Rev), 
        OptimalThreshold = rev(OptimThreshold_Rev), Mixed_Var = rev(Mixed_Var_Rev), 
        OptimalAccept_Var = rev(OptimalAccept_Var_Rev), OptimalSearch_Var = rev(OptimalSearch_Var_Rev)))
}
