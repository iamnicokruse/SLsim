###############################################################################
#____________________________join data for analysis___________________________#
###############################################################################

# Condition grid
#   3 sample size (100, 1000, 3000) - N
# x 2 reliability (0.7, 1.0)
# x 3 data generating processes (inter, pwlinear, nonlinear3) - dgp
# x 3 effect distribution (50:50, 0:100, 100:0) - linear vs. dgp
# x 3 Rsquared (0.2, 0.5, 0.8)
# x 4 meta model of super learner (nnls, glm, glmnet, ranger)

# there are performance measures (train and test), meta model weights 
# (+ standardized), tuned hyperparameters for base and meta learner for each
# of the 648 combination -> there are 100 samples for each condition

# each rda-file contains one sample for all combinations within a combination
# of sample size, reliability and dgp 

# import files
source("MLsim-main/utils/setParameters.R")

# folder to save restructured data
resFolder <- paste0("results")

# join data across iterations (1800 files into 18 files)
dgpVec <- c("inter", "pwlinear", "nonlinear3")
condGrid <- expand.grid(data = dgpVec,
                        N = setParam$dgp$N,
                        reliability = setParam$dgp$reliability
                        )  
  
for (iDGP in dgpVec) {
  # generate folder to save new rda files
  depMeasures = paste0(resFolder, "/", iDGP, "/dependentMeasures")
  if (!file.exists(depMeasures)){
    dir.create(depMeasures)
  }

    subGrid <- condGrid[which(condGrid$data == iDGP),]
    performPerSample <- list()

  for(iSim in seq_len(nrow(subGrid))) {
    sampleVec <- c(1:100)

    for (iFolder in 1:10){
      resFilePath <- paste0("results/", iDGP, "/", iFolder, "/")

      for(iSample in 1:10){
        sampleNumber <- sampleVec[10 * iFolder - 10 + iSample] # used to extract the files according to sample
        resFileName <- paste0("res_", iDGP, "_N", subGrid[iSim, "N"], "_rel", subGrid[iSim,"reliability"],
                          "_sample", sampleNumber, ".rda")

        tmp <- get(load(paste0(resFilePath,resFileName)))

        # the extracted list can now be used to save several outcomes of each list into new
        # lists/dataframes whioch can then be saved as rda files, as well

        if(iFolder == 1 & iSample == 1) {
          CondVec <- names(tmp[[1]])
        }

        for (iCond in CondVec) {
          performPerSample[[iCond]][[sampleNumber]] <- tmp[[iDGP]][[iCond]]
        }
      }
    }
    file_name <- paste0(depMeasures, "/res_", iDGP, "_N", subGrid[iSim, "N"], "_rel",
                        subGrid[iSim,"reliability"], "_6x9_all_iter.rda")
    save(performPerSample, file = file_name)
    print("done")
    gc()
  }
}

# now there are 18 files, each containing all samples of all combinations within a
# combination of sample size, reliability and dgp.


# lDGP - Loop makes lists for performance data frames for all conditions
# (currently as comments using #) and lists for scaled weight extraction for
# glmnet as super learner algorithm (currently active)

for (lDGP in dgpVec) {
  subGrid <- condGrid[which(condGrid$data == lDGP),]
  filePath <- paste0(resFolder, "/", lDGP, "/dependentMeasures/")
  
  # trainPerf_allCond <- list()
  # testPerf_allCond <- list()
  trainWeights_sl_nnls <- list()
  testWeights_sl_nnls <- list()
  
  for (iFile in 1:6) {
    fileName <- paste0("res_", lDGP, "_N", subGrid[iFile, "N"], "_rel",
                       subGrid[iFile, "reliability"], "_6x9_all_iter.rda")
    
    tmp <- get(load(paste0(filePath, fileName)))
    CondVec <- names(tmp)
    
    for(iCond in CondVec) {
      metamodelVec <- setParam$modfit$superlearner
      
      for(iMetamodel in metamodelVec) {
        idxN <- paste0("N", subGrid[iFile, "N"])
        idxMetamodel <- paste0("sl_algorithm_", iMetamodel)
        
        if (subGrid[iFile, "reliability"] == 0.7) {
          idxRel = "0.7"
        } else {idxRel = "1"}
        
        for(iSample in 1:100) {
          # trainPerf_allCond[[lDGP]][[idxRel]][[iCond]][[idxN]][[idxMetamodel]] <- c(
          #   trainPerf_allCond[[lDGP]][[idxRel]][[iCond]][[idxN]][[idxMetamodel]],
          #   tmp[[iCond]][[iSample]][[idxMetamodel]]$train_perf
          # )
          # testPerf_allCond[[lDGP]][[idxRel]][[iCond]][[idxN]][[idxMetamodel]] <- c(
          #   testPerf_allCond[[lDGP]][[idxRel]][[iCond]][[idxN]][[idxMetamodel]],
          #   tmp[[iCond]][[iSample]][[idxMetamodel]]$test_perf
          # )
          if(iMetamodel == "nnls") {
            trainWeights_sl_nnls[[lDGP]][[idxRel]][[iCond]][[idxN]] <- c(
              trainWeights_sl_nnls[[lDGP]][[idxRel]][[iCond]][[idxN]],
              tmp[[iCond]][[iSample]][[idxMetamodel]]$scaled_weights
            )
            testWeights_sl_nnls[[lDGP]][[idxRel]][[iCond]][[idxN]] <- c(
              testWeights_sl_nnls[[lDGP]][[idxRel]][[iCond]][[idxN]],
              tmp[[iCond]][[iSample]][[idxMetamodel]]$scaled_weights
            )
          }
          
          # if needed, weights (scaled) and hyperparameters can be 
          # summarized this way, as well
          
        }
      }  
    }
  }
  depMeasures = paste0(resFolder, "/", lDGP, "/dependentMeasures")
  
  # trainPerfFile_allCond <- paste0(depMeasures, "/res_train_perf_allCond_", lDGP, ".rda")
  # save(trainPerf_allCond, file = trainPerfFile_allCond)
  # 
  # testPerfFile_allCond <- paste0(depMeasures, "/res_test_perf_allCond_", lDGP, ".rda")
  # save(testPerf_allCond, file = testPerfFile_allCond)
  
  trainWeightsFile_sl_nnls <- paste0(depMeasures, "/res_train_scaledWeightsNNLS_", lDGP, ".rda")
  save(trainWeights_sl_nnls, file = trainWeightsFile_sl_nnls)

  testWeightsFile_sl_nnls <- paste0(depMeasures, "/res_test_scaledWeightsNNLS_", lDGP, ".rda")
  save(testWeights_sl_nnls, file = testWeightsFile_sl_nnls)

  print("done")
  gc()
}

### performance data frame
# next loop will use new lists to put them into data frames

# for (mDGP in dgpVec) {
#   filePath <- paste0(filePath <- paste0(resFolder, "/", mDGP, "/dependentMeasures/"))
#   perfVec <- c("train", "test")
#   
#   for (iPerf in perfVec) {
#     fileName <- paste0("res_", iPerf, "_perf_allCond_", mDGP, ".rda")
#     tmp <- get(load(paste0(filePath, fileName)))
#     relVec <- c("0.7", "1")
#     
#     for (iRel in relVec) {
#       CondVec <- names(tmp[[mDGP]][[iRel]])
#       
#       for(iCond in CondVec) {
#         nVec <- c("N100", "N1000", "N3000")
#         
#         for (iN in nVec) {
#           slVec <- c("sl_algorithm_nnls", "sl_algorithm_gbm", "sl_algorithm_mean")
#           
#           for (iSL in slVec) {
#             if (iN == "N100" & iRel == "0.7" & iCond == CondVec[1] & iSL == "sl_algorithm_nnls") {
#               nRow <- length(tmp[[mDGP]][[iRel]][[iCond]][[iN]][[iSL]])/4
#               PerfDF_allCond <- data.frame(matrix(nrow = nRow, ncol = 0))
#             }
#             metricVec <- c("RMSE", "MAE", "Rsquared")
#             
#             for (iMetric in metricVec) {
#               algoVec <- c("glmnet", "rpart", "gbm", "ranger", "avNNet", "ensemble")
#               
#               for(iAlgo in algoVec) {
#                 if (iPerf == "train") {
#                   idxMetric <- paste0("Train", iMetric)
#                 } else if (iPerf == "test") {
#                   idxMetric = paste0("Test", iMetric)
#                 }
#                 idxValue <- which(algoVec == iAlgo)
#                 
#                 valueVec <- c()
#                 value <- NULL
#                 for (iValues in seq_len(length(tmp[[mDGP]][[iRel]][[iCond]][[iN]][[iSL]]))) { 
#                   if (names(tmp[[mDGP]][[iRel]][[iCond]][[iN]][[iSL]][iValues]) == idxMetric) {
#                     value = tmp[[mDGP]][[iRel]][[iCond]][[iN]][[iSL]][[iValues]][idxValue]
#                     valueVec <- c(valueVec, value)
#                   }
#                 }
#                 if(iAlgo == "ensemble") {
#                   iAlgo <- paste0(iSL)
#                 }
#                 PerfDF_allCond[(paste0(iRel, "_", iCond, "_", iN, "_", iMetric, "_", iAlgo))] <- valueVec
#               }
#             }
#           }
#         }
#       }
#     }
#     depMeasures = paste0(resFolder, "/", mDGP, "/dependentMeasures")
#     dfName <- paste0(depMeasures, "/res_", mDGP, "_df_allCond_",iPerf ,".rda")
#     save(PerfDF_allCond, file = dfName)
#   }
#   print("done")
#   gc()
# }

### weight data frame
# this loop creates data frame of weights given to base learner in each super learner
# in all conditions

for (nDGP in dgpVec) {
  filePath <- paste0(filePath <- paste0(resFolder, "/", nDGP, "/dependentMeasures/"))
  perfVec <- c("train", "test")

  for (iPerf in perfVec) {
    fileName <- paste0("res_", iPerf, "_scaledWeightsNNLS_", nDGP, ".rda")
    tmp <- get(load(paste0(filePath, fileName)))
    relVec <- c("0.7", "1")

    for (iRel in relVec) {
      CondVec <- names(tmp[[nDGP]][[iRel]])

      for(iCond in CondVec) {
        nVec <- c("N100", "N1000", "N3000")

        for (iN in nVec) {
          if (iN == "N100" & iRel == "0.7" & iCond == CondVec[1]) {
            nRow <- length(tmp[[nDGP]][[iRel]][[iCond]][[iN]])/5
            scaledWeightsDF_nnls <- data.frame(matrix(nrow = nRow, ncol = 0))
          }

          weightVec <- c("intercept", "rpart", "ranger", "gbm", "nnet", "glmnet")

          for(iWeight in weightVec) {
            valueVec <- c()
            value <- NULL
            for (iValues in seq_len(length(tmp[[nDGP]][[iRel]][[iCond]][[iN]]))) {
              if (names(tmp[[nDGP]][[iRel]][[iCond]][[iN]][iValues]) == iWeight) {
                value = tmp[[nDGP]][[iRel]][[iCond]][[iN]][[iValues]]
                valueVec <- c(valueVec, value)
              }
            }
            scaledWeightsDF_nnls[(paste0(iRel, "_", iCond, "_", iN, "_", iWeight))] <- valueVec
          }
        }
      }
    }
    depMeasures = paste0(resFolder, "/", nDGP, "/dependentMeasures")
    dfName <- paste0(depMeasures, "/res_", nDGP, "_df_scaledWeightsNNLS_",iPerf ,".rda")
    save(scaledWeightsDF_nnls, file = dfName)
  }
  print("done")
  gc()
}
