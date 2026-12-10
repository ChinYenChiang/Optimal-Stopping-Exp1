OptimalModel_NormDist_Maxmimise <- function(SeqLen, muList, sdnList){
  # recursively calculated from the last position
  library(truncnorm)
  stepSeq = 1:SeqLen
  # posSeq = rev(stepSeq)
  mu_Rev = rev(muList)
  sdn_Rev = rev(sdnList)
  ExpectedSearchReward_Rev = rep(0, SeqLen)
  OptimThreshold_Rev = rep(0, SeqLen)
  OptimThreshold_Rev[1] = -Inf
  ExpectedSearchReward_Rev[1] = mu_Rev[1]
  
  for (Posit_Rev in 2:SeqLen){
    OptimThreshold_Rev[Posit_Rev] = ExpectedSearchReward_Rev[Posit_Rev-1]
    ExpectedSearchReward_Rev[Posit_Rev] = etruncnorm(OptimThreshold_Rev[Posit_Rev], Inf, mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev])*
      pnorm(OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev], lower.tail = FALSE) + 
      OptimThreshold_Rev[Posit_Rev] * pnorm(OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev])
  }
  
  
  return(data.frame(Position = stepSeq,
                    mu = rev(mu_Rev),
                    sdn = rev(sdn_Rev),
                    OptimalThreshold = rev(OptimThreshold_Rev)
                    # ExpectedSearchReward = rev(ExpectedSearchReward_Rev)
  )
  )
}

## Optimal model - minimising Expected Value

OptimalModel_NormDist_Min <- function(SeqLen, muList, sdnList){
  # recursively calculated from the last position
  library(truncnorm)
  stepSeq = 1:SeqLen
  # posSeq = rev(stepSeq)
  mu_Rev = rev(muList)
  sdn_Rev = rev(sdnList)
  ExpectedSearchReward_Rev = rep(0, SeqLen)
  OptimThreshold_Rev = rep(0, SeqLen)
  OptimThreshold_Rev[1] = Inf
  ExpectedSearchReward_Rev[1] = mu_Rev[1]
  
  for (Posit_Rev in 2:SeqLen){
    OptimThreshold_Rev[Posit_Rev] = ExpectedSearchReward_Rev[Posit_Rev-1]
    ExpectedSearchReward_Rev[Posit_Rev] = etruncnorm(-Inf, OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev])*
      pnorm(OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev], lower.tail = TRUE) + 
      OptimThreshold_Rev[Posit_Rev] * pnorm(OptimThreshold_Rev[Posit_Rev], mu_Rev[Posit_Rev], sdn_Rev[Posit_Rev], lower.tail = FALSE)
  }
  
  
  return(data.frame(Position = stepSeq,
                    mu = rev(mu_Rev),
                    sdn = rev(sdn_Rev),
                    OptimalThreshold = rev(OptimThreshold_Rev)
                    # ExpectedSearchReward = rev(ExpectedSearchReward_Rev)
  )
  )
}
