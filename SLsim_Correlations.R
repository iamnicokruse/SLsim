################################################################################
#______________________Predictor/Prediction Correlations_______________________#
################################################################################

## load packages and parameters
library(nlme)
library(corrplot)
library(tidyverse)
library(purrr)


source("MLsim-main/utils/setParameters.R")

## Correlations between Predictors and dgp-relevant effects (reliability = 1, N = 1000)
testList <- get(load("testList.rda"))

# dgp = "inter"
predsInter <- as.data.frame(testList[[2]]$X_int[, c("Var1", "Var2", "Var3", "Var4", 
                                                     "Var1:Var2", "Var1:Var4", "Var2:Var3", 
                                                     "Var3:Var4")])
corInter <- cor(predsInter)
corrplot(corInter, title = "inter", method = "number")

# dgp = "pwlinear"
predsPw <- as.data.frame(testList[[4]]$X_int[, c("Var1", "Var2", "Var3", "Var4", 
                                                 "Var5", "Var6", "Var7")])
corPw <- cor(predsPw)
corrplot(corPw, title = "pw", method = "number")

# dgp = "nonlinear3"
predsNl3 <- as.data.frame(testList[[6]]$X_int[, c("Var1", "Var2", "Var3", "Var4", 
                                                  "Var5", "Var6", "Var7")])
corNl3 <- cor(predsNl3)
corrplot(corNl3, title = "nl3", method = "number")
# corMatrices for pwlinear and nonlinear3 are identical. Correlations of linear predictors
# for dgp inter are different



## Correlations between Predictions within each condition combination

# Function to calculate condition combination specific prediction correlations
getPredCorrelations <- function(dgp = c("inter", "pwlinear", "nonlinear3"), 
                                N = c(100, 1000, 3000), 
                                reliability = c(0.7, 1), 
                                R2sim = c(0.2, 0.5, 0.8), 
                                lin_effect = c(0.0, 0.5, 1.0), 
                                corrPlot = FALSE
                                ) {
  
  match.arg(dgp)
  if (!N %in% c(100, 1000, 3000)) stop("Invalid N")
  if (!reliability %in% c(0.7, 1)) stop("Invalid reliability")
  if (!R2sim %in% c(0.2, 0.5, 0.8)) stop("Invalid R2sim")
  if (!lin_effect %in% c(0.0, 0.5, 1.0)) stop("Invalid lin_effect")
  
  blockVec <- c(1:10) # set to 1 so we can average across first 10 samples 
                   # as averaging across all data is too much data
  
  for(iBlock in blockVec) {
  filePath <- paste0("results/", dgp, "/", iBlock, "/")
  start <- (iBlock - 1) * 10 + 1
  end   <- min(iBlock * 10, 100)
  sampleVec <- start:end
  
  for(iSample in sampleVec) {
  fileName <- paste0("res_", dgp, "_N", N, "_rel", reliability, "_sample", iSample, ".rda")
  
  tmp <- get(load(paste0(filePath, fileName)))
  
  if (lin_effect == 0.0) {
    lin_inter = "lin_inter0.0_1.0"
  } else if (lin_effect == 0.5) {
    lin_inter = "lin_inter0.5_0.5" 
    } else if (lin_effect == 1.0) {
      lin_inter = "lin_inter1.0_0.0" 
    }
  
  cond <- paste0("R2", R2sim, lin_inter)
  if(iSample == "1") {
  tmpDF <- as.data.frame(tmp[[dgp]][[cond]]$sl_algorithm_nnls$test_predictions) %>%
    mutate("sl_nnls_pred" = pred) %>%
    mutate(pred = NULL) %>%
    rename_with(~ str_replace_all(.x, "_pred", paste0(iSample))) 
  } else {
    tmpDF2 <- as.data.frame(tmp[[dgp]][[cond]]$sl_algorithm_nnls$test_predictions) %>%
      mutate("sl_nnls_pred" = pred) %>%
      mutate(pred = NULL) %>%
      rename_with(~ str_replace_all(.x, "_pred", paste0(iSample))) 
    
    tmpDF <- cbind(tmpDF, tmpDF2)
    rm(tmpDF2)
    gc()
  }
   } # end of for Loop Sample
  } # end of for-Loop Block
  
  tmpDFavgSamples = tmpDF %>%
    mutate(
      gbm = rowMeans(select(., starts_with("gbm"))),
      rf = rowMeans(select(., starts_with("rf"))),
      glmnet = rowMeans(select(., starts_with("glmnet"))),
      rpart = rowMeans(select(., starts_with("rpart"))),
      nnet = rowMeans(select(., starts_with("nnet"))),
      sl_nnls = rowMeans(select(., starts_with("sl_nnls")))
    ) %>%
    select(gbm, rf, glmnet, rpart, nnet, sl_nnls)
  corMatrix <- cor(tmpDFavgSamples)

  if (corrPlot == TRUE) {
  corrPlot = corrplot(corMatrix, method = "number")
    }
  return(list(
    corMatrix = corMatrix,
    tmpDF = tmpDF,
    tmpDFavgSamples = tmpDFavgSamples
  ))
}

# create list-Object with correlation matrices for all condition combinations
corrGrid <- expand.grid(dgp = c("inter", "pwlinear", "nonlinear3"), 
                        N = c(100, 1000, 3000), 
                        reliability = c(1), 
                        R2sim = c(0.2, 0.5, 0.8), 
                        lin_effect = c(0.5),
                        stringsAsFactors = FALSE)

corList <- pmap(corrGrid, getPredCorrelations)


# list number in predCorrList matches row number in corrGrid which might be useful
# for further analysis

# naming list number according to row-specific condition combination
names(corList) <- apply(corrGrid, 1, function(row) {
  paste(names(row), row, sep = "=", collapse = "_")
})

# save(corList, file = "results/prediction_correlations_allSamples.rda")

# investigating lin_inter0.5_0.5 prediction correlations
getPredCorrelations(dgp = ,
                    N = ,
                    reliability = ,
                    R2sim = ,
                    lin_effect = ,
                    corrPlot = TRUE)


# investigating Weights for 50:50 conditions
corList_conds50_50 <- corList[ grepl("lin_effect=0.5", names(corList))] # was needed before, when
                                                                        # when corrGrid included all
                                                                        # effect compositions

for(iCond in seq_along(corList_conds50_50)) {
  tmp <- as.data.frame(corList_conds50_50[[iCond]][["corMatrix"]])
  
  if (iCond == "1") {
  corGBMxRFvec <- c(tmp$gbm[2])
  } else { corGBMxRFvec <- c(corGBMxRFvec, tmp$gbm[2])}
}

corrGrid_conds50_50 <- subset(corrGrid, lin_effect == "0.5")
corrGBMxRF_Allsamples <- cbind(corrGrid_conds50_50, as.data.frame(corGBMxRFvec))
View(corrGBMxRF_Allsamples)
mean(corrGBMxRF_Allsamples$corGBMxRFvec[corrGBMxRF_Allsamples$reliability == "1"])
hist(corrGBMxRF_Allsamples$corGBMxRFvec[corrGBMxRF_Allsamples$reliability == "1"])
sd(corrGBMxRF_Allsamples$corGBMxRFvec[corrGBMxRF_Allsamples$reliability == "1"])


# calculate Correlations of Predictions within in each sample within each condition
# than average across all samples within each conditions to get average prediction
# correlations across samples instead of above's correlation of average predictions
# as the latter is less informative
CorMatrixList <- list()

for(iCond in seq_along(corList_conds50_50)) {
  CorMatrixList[[iCond]] <- list()
  sampleVec <- c(1:100)
  for(iSample in sampleVec) {
  sampleData <- corList_conds50_50[[iCond]][["tmpDF"]] %>%
    select(all_of(paste0(c("glmnet", "rpart", "gbm", "rf", "nnet", "sl_nnls"), iSample)))
  
  names(sampleData) <- c("glmnet", "rpart", "gbm", "rf", "nnet", "sl_nnls")

  CorMatrixList[[iCond]][[iSample]]<- cor(sampleData)
  }
}
  
names(CorMatrixList) <- apply(corrGrid_conds50_50, 1, function(row) {
  paste(names(row), row, sep = "=", collapse = "_")
})

meanCorrelationsList <- list()
for(iCond in seq_along(corList_conds50_50)) {
  sampleVec <- c(1:100)
  
  for(iSample in sampleVec) {
    if (iSample == 1) {
      tmp = as.data.frame(CorMatrixList[[iCond]][[iSample]])  
    } else {
      tmp2 = as.data.frame(CorMatrixList[[iCond]][[iSample]])
      tmp = tmp + tmp2
    }
    
    if (iSample == 100) {
      meanCorrelationsList[[iCond]] <- tmp/100
    }
  }
}

names(meanCorrelationsList) <- apply(corrGrid_conds50_50, 1, function(row) {
  paste(names(row), row, sep = "=", collapse = "_")
})

# calculate mean correlation across all 50:50 conditions.
# for(iCond in seq_along(corList_conds50_50)) {
#   tmp <- meanCorrelationsList[[iCond]]
#   
#   if (iCond == "1") {
#     corDF <- tmp
#   } else { corDF <- corDF + tmp }
# }
# 
# corDF / 54 


RFxGBMdf <- data.frame("Cond" = names(meanCorrelationsList),
                       "RFxGBcor" = rep(NA_real_, 54))

for(iCond in seq_along(meanCorrelationsList)) {
  RFxGBMdf$RFxGBcor[iCond] =  meanCorrelationsList[[iCond]]$gbm[4] # 4th cor = cor with RF
}




