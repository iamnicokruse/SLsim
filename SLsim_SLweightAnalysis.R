################################################################################
#_____________________________Investigating weights____________________________#
################################################################################

## load packages
library(ggplot2)
library(ggh4x)
library(tidyverse)

## get parameter values and utility functions 
source("MLsim-main/utils/setParameters.R")
dgpVec <- c("inter", "pwlinear", "nonlinear3")

## restructuring data to long format 
for (iDGP in dgpVec) {
  dataVec = c("train", "test") # weights for train and test must be similar
  for(iData in dataVec) {   
    
    filePath <- paste0("results/", iDGP, "/dependentMeasures/")
    fileName <- paste0("res_", iDGP, "_df_scaledWeightsNNLS_", iData, ".rda")
    
    tmp <- get(load(paste0(filePath, fileName)))
    
    if(iData == "train") {
      tmp_long <- pivot_longer(tmp,
                               cols = everything(),      
                               names_to = "ID",
                               values_to = "scaled_weight_train")
      
      tmp_long <- separate(tmp_long, ID, into = c("rel", "R2_tmp", "lin_inter_tmp",
                                                  "lin_inter_tmp2", "N", "baselearner"), 
                           sep = "_") %>%
        mutate(R2 = as.factor(sub("R2([0-9.]+)lin", "\\1", R2_tmp))) %>%
        mutate(lin_inter = as.factor(paste("lin", lin_inter_tmp, lin_inter_tmp2, 
                                           sep = "_")))
      
      tempCols <- c("R2_tmp", "lin_inter_tmp", "lin_inter_tmp2")
      tmp_long <- tmp_long[, !names(tmp_long) %in% tempCols]
      tmp_long$dgp <- iDGP
      tmp_long <- tmp_long[, order(colnames(tmp_long))]
      
      baselearnerVec <- c("rpart", "ranger", "gbm", "glmnet", "nnet")
      
      for(iBase in baselearnerVec) {
      
        tmp_df <- subset(tmp_long, baselearner == iBase) %>%
          group_by(dgp, lin_inter, baselearner, N, R2, rel) %>%
          mutate(sample_no = seq_len(n())) %>%
          ungroup() %>%
          mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE)) %>%
          rename(!!paste0(iData, "_", iBase) := !!sym(paste0("scaled_weight_train")))
        tmp_df$baselearner <- NULL
        tmp_df$sample_no <- NULL
        
        tmp_df_name <- "tmp_df"
        baselearner_name <- paste0("tmp_", iBase)
        assign(baselearner_name, get(tmp_df_name))
      }
      
      tmp_final = left_join(tmp_rpart, tmp_ranger, by = c("dgp", "lin_inter", 
                                                          "N", "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, tmp_gbm, by = c("dgp", "lin_inter", "N", 
                                                       "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, tmp_glmnet, by = c("dgp", "lin_inter", 
                                                          "N", "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, tmp_nnet, by = c("dgp", "lin_inter", 
                                                          "N", "R2", "rel", "ID"))
      tmp_final <- tmp_final[, order(colnames(tmp_final))]
      
    } else if (iData == "test") {
      tmp_long <- pivot_longer(tmp,
                               cols = everything(),      
                               names_to = "ID",
                               values_to = "scaled_weight_test")
      
      tmp_long <- separate(tmp_long, ID, into = c("rel", "R2_tmp", "lin_inter_tmp",
                                                  "lin_inter_tmp2", "N", "baselearner"), 
                           sep = "_") %>%
        mutate(R2 = as.factor(sub("R2([0-9.]+)lin", "\\1", R2_tmp))) %>%
        mutate(lin_inter = as.factor(paste("lin", lin_inter_tmp, lin_inter_tmp2, 
                                           sep = "_")))
      
      tempCols <- c("R2_tmp", "lin_inter_tmp", "lin_inter_tmp2")
      tmp_long <- tmp_long[, !names(tmp_long) %in% tempCols]
      tmp_long$dgp <- iDGP
      tmp_long <- tmp_long[, order(colnames(tmp_long))]
      
      baselearnerVec <- c("rpart", "ranger", "gbm", "glmnet", "nnet")
      
      for (iBase in baselearnerVec) {
        tmp_df <- subset(tmp_long, baselearner == iBase) %>%
          group_by(dgp, lin_inter, baselearner, N, R2, rel) %>%
          mutate(sample_no = seq_len(n())) %>%
          ungroup() %>%
          mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE)) %>%
          rename(!!paste0(iData, "_", iBase) := !!sym(paste0("scaled_weight_test")))
        tmp_df$baselearner <- NULL
        tmp_df$sample_no <- NULL
        
        tmp_df_name <- "tmp_df"
        baselearner_name <- paste0("tmp_", iBase)
        assign(baselearner_name, get(tmp_df_name))
      }
      
      tmp_final = left_join(tmp_rpart, tmp_ranger, by = c("dgp", "lin_inter",
                                                          "N", "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, tmp_gbm, by = c("dgp", "lin_inter", "N",
                                                       "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, tmp_glmnet, by = c("dgp", "lin_inter", "N",
                                                          "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, tmp_nnet, by = c("dgp", "lin_inter", "N",
                                                          "R2", "rel", "ID"))
      tmp_final <- tmp_final[, order(colnames(tmp_final))]
    }
    if (iData == "train") {
      train <- tmp_final
    } else if (iData == "test") {
      test <- tmp_final
      scaledWeightsNNLSdfWide_dgpSpec <- left_join(train, test,
                                                     by = c("dgp", "lin_inter",
                                                            "N", "R2", "rel", "ID"),
                                                     suffix = c("", ""))
    }
  }
  
  if (iDGP == "inter") {
    scaledWeightsNNLSdfWide <- scaledWeightsNNLSdfWide_dgpSpec
  } else {
    scaledWeightsNNLSdfWide <- rbind(scaledWeightsNNLSdfWide, 
                                       scaledWeightsNNLSdfWide_dgpSpec)
  }
}

# focus lies on lin_inter_50:50 conditions
scaledWeights_0.5_0.5_conds <- subset(scaledWeightsNNLSdfWide, 
                                      lin_inter == "lin_inter0.5_0.5")

# check if weights always add up to 1
# (rowSums(scaledWeights_0.5_0.5_conds[, c(12,13,14,15,16)], na.rm = TRUE))
# where rowSum = 0 -> weights are NaN (convergence issue with model)

# scaledWeights_0.5_0.5_condsDescriptives <- scaledWeights_0.5_0.5_conds %>%
#   group_by(N, R2, dgp, rel) %>%
#   summarise(
#     times_chosen_rpart = sum(test_rpart > 0, na.rm = TRUE),
#     M_rpart  = mean(test_rpart, na.rm = TRUE),
#     SD_rpart = sd(test_rpart, na.rm = TRUE),
#     SE_rpart = SD_rpart / sqrt(n()),
#     
#     times_chosen_ranger = sum(test_ranger > 0, na.rm = TRUE),
#     M_ranger  = mean(test_ranger, na.rm = TRUE),
#     SD_ranger = sd(test_ranger, na.rm = TRUE),
#     SE_ranger = SD_ranger / sqrt(n()),
#     
#     times_chosen_gbm = sum(test_gbm > 0, na.rm = TRUE),
#     M_gbm  = mean(test_gbm, na.rm = TRUE),
#     SD_gbm = sd(test_gbm, na.rm = TRUE),
#     SE_gbm = SD_gbm / sqrt(n()),
#     
#     times_chosen_glmnet = sum(test_glmnet > 0, na.rm = TRUE),
#     M_glmnet  = mean(test_glmnet, na.rm = TRUE),
#     SD_glmnet = sd(test_glmnet, na.rm = TRUE),
#     SE_glmnet = SD_glmnet / sqrt(n()),
#     
#     times_chosen_nnet = sum(test_nnet > 0, na.rm = TRUE),
#     M_nnet  = mean(test_nnet, na.rm = TRUE),
#     SD_nnet = sd(test_nnet, na.rm = TRUE),
#     SE_nnet = SD_nnet / sqrt(n()),
#     
#     .groups = "drop"
#   )

# # as weights are expected differently for different dgps they should be investigated
# # separately
# weightDescriptives_inter <- subset(scaledWeights_0.5_0.5_condsDescriptives, 
#                                    dgp == "inter")
# weightDescriptives_pw <- subset(scaledWeights_0.5_0.5_condsDescriptives, 
#                                 dgp == "pwlinear")
# weightDescriptives_nl3 <- subset(scaledWeights_0.5_0.5_condsDescriptives, 
#                                  dgp == "nonlinear3")


## weight distribution as violin plot
# full data is needed for each dgp
rmCols <- c("train_gbm", "train_glmnet", "train_ranger", "train_rpart", "train_nnet")
scaledWeights_0.5_0.5_conds <- scaledWeights_0.5_0.5_conds[, !names(scaledWeights_0.5_0.5_conds)
                                                           %in% rmCols]

# dgp = inter
scaledWeights_0.5_0.5_inter <- subset(scaledWeights_0.5_0.5_conds, dgp == "inter" & rel == "0.7")
  
vPlotData_inter <-  pivot_longer(scaledWeights_0.5_0.5_inter,
                             cols = c(test_gbm, test_glmnet, test_ranger, test_rpart, test_nnet),     
                             names_to = "baselearner",
                             values_to = "scaled_weight")

vPlotData_inter <- vPlotData_inter %>%
  mutate(
    baselearner = gsub("test_", "", baselearner),
    baselearner = recode(
      baselearner,
      "glmnet" = "ENET",
      "rpart" = "CART",
      "ranger" = "RF",
      "gbm" = "GBM",
      "nnet" = "NNET"
    ),
    baselearner = as.factor(baselearner)
  )

# dgp = pwlinear
scaledWeights_0.5_0.5_pw <- subset(scaledWeights_0.5_0.5_conds, dgp == "pwlinear" & rel == "0.7")

vPlotData_pw <-  pivot_longer(scaledWeights_0.5_0.5_pw,
                                 cols = c(test_gbm, test_glmnet, test_ranger, test_rpart, test_nnet),     
                                 names_to = "baselearner",
                                 values_to = "scaled_weight")
vPlotData_pw <- vPlotData_pw %>%
  mutate(
    baselearner = gsub("test_", "", baselearner),
    baselearner = recode(
      baselearner,
      "glmnet" = "ENET",
      "rpart" = "CART",
      "ranger" = "RF",
      "gbm" = "GBM",
      "nnet" = "NNET"
    ),
    baselearner = as.factor(baselearner)
  )


# dgp = nonlinear3
scaledWeights_0.5_0.5_nl3 <- subset(scaledWeights_0.5_0.5_conds, dgp == "nonlinear3" & rel == "0.7")

vPlotData_nl3 <-  pivot_longer(scaledWeights_0.5_0.5_nl3,
                                 cols = c(test_gbm, test_glmnet, test_ranger, test_rpart, test_nnet),     
                                 names_to = "baselearner",
                                 values_to = "scaled_weight")
vPlotData_nl3 <- vPlotData_nl3 %>%
  mutate(
    baselearner = gsub("test_", "", baselearner),
    baselearner = recode(
      baselearner,
      "glmnet" = "ENET",
      "rpart" = "CART",
      "ranger" = "RF",
      "gbm" = "GBM",
      "nnet" = "NNET"
    ),
    baselearner = as.factor(baselearner)
  )

  


## Plot functions
modelColors <- c("#9467BD", "#2CA02C", "#FF7F0E", "#1F77B4", "#D62728")
R2simColors <- c("#999999", "#555555", "#222222")
NlevelColors <- c("#F9E79F", "#F4C542", "#D49A16")

violin_plot <- function(data, scaledWeights, title = "", yLabel = "") {
  ggplot(data, 
         aes(x = baselearner, y = scaledWeights, 
             group = baselearner, color = baselearner)) +
    scale_color_manual(values = modelColors) +
    geom_violin() +
    facet_grid2(R2 ~ N,
                strip = strip_themed(
                  background_y = list(element_rect(fill = alpha(R2simColors[1], 0.4)),
                                      element_rect(fill = alpha(R2simColors[2], 0.4)),
                                      element_rect(fill = alpha(R2simColors[3], 0.4))),
                  background_x = list(element_rect(fill = alpha(NlevelColors[1], 0.4)),
                                      element_rect(fill = alpha(NlevelColors[2], 0.4)),
                                      element_rect(fill = alpha(NlevelColors[3], 0.4))))) +
    ylab("Scaled Weights") +
    xlab("") +
    guides(colour = "none", shape = "none")
  }

# boxplotCustom <- function(data, scaledWeights, title = "", yLabel = "") {
#   ggplot(data, 
#          aes(x = baselearner, y = scaledWeights, 
#              group = baselearner, color = baselearner)) +
#   geom_boxplot(width = 0.1, outlier.shape = NA) +
#   facet_grid2(R2 ~ N)
# }

violin_themeFunction <- function(plotObject){
  pTmp <- plotObject + theme(
    panel.grid.major = element_line(linewidth = 0.15, linetype = 'solid', color = "lightgrey"), 
    panel.grid.minor = element_line(linewidth = 0.1, linetype = 'solid', color = "lightgrey"),
    panel.background = element_rect(color = "white", fill = "white"),
    plot.title = element_text(size = 15, face = "bold"),
    axis.text.y = element_text(size = 25),
    axis.text.x = element_text(size = 25),
    axis.title.x = element_text(size = 25),
    axis.title.y = element_text(size = 25),
    strip.text.x = element_text(size = 15),
    strip.text.y = element_text(size = 15)
  )
}

# 
vPlot_inter <- violin_plot(vPlotData_inter, scaledWeights = vPlotData_inter$scaled_weight)
(vPlot_inter <- violin_themeFunction(vPlot_inter))
# bPlot_inter <- boxplotCustom(vPlotData_inter, scaledWeights = vPlotData_inter$scaled_weight)
# (bPlot_inter <- violin_themeFunction(bPlot_inter))

vPlot_pw <- violin_plot(vPlotData_pw, scaledWeights = vPlotData_pw$scaled_weight)
(vPlot_pw <- violin_themeFunction(vPlot_pw))
# bPlot_pw <- boxplotCustom(vPlotData_pw, scaledWeights = vPlotData_pw$scaled_weight)
# (bPlot_pw <- violin_themeFunction(bPlot_pw))

vPlot_nl3 <- violin_plot(vPlotData_nl3, scaledWeights = vPlotData_nl3$scaled_weight)
(vPlot_nl3 <- violin_themeFunction(vPlot_nl3))
# bPlot_nl3 <- boxplotCustom(vPlotData_nl3, scaledWeights = vPlotData_nl3$scaled_weight)
# (bPlot_nl3 <- violin_themeFunction(bPlot_nl3))

# saving final plots
# ggplot2::ggsave(filename = paste0("plots/violinPlot_inter_rel0.7.png"),
#                 plot = vPlot_inter,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")

# ggplot2::ggsave(filename = paste0("plots/boxPlot_inter_rel1.png"),
#                 plot = bPlot_inter,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
 
# ggplot2::ggsave(filename = paste0("plots/violinPlot_pw_rel0.7.png"),
#                 plot = vPlot_pw,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")

# ggplot2::ggsave(filename = paste0("plots/boxPlot_pw_rel1.png"),
#                 plot = bPlot_pw,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
 
# ggplot2::ggsave(filename = paste0("plots/violinPlot_nl3_rel0.7.png"),
#                 plot = vPlot_nl3,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")

# ggplot2::ggsave(filename = paste0("plots/boxPlot_nl3_rel1.png"),
#                 plot = bPlot_nl3,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")

### Diagnosis of weight distribution GBM vs. RF ###

# hist(scaledWeights_0.5_0.5_conds$test_gbm)
# hist(scaledWeights_0.5_0.5_conds$test_ranger)
# 
# hist(scaledWeights_0.5_0.5_inter$test_gbm)
# hist(scaledWeights_0.5_0.5_inter$test_ranger)
# 
# hist(scaledWeights_0.5_0.5_pw$test_gbm)
# hist(scaledWeights_0.5_0.5_pw$test_ranger)
# 
# hist(scaledWeights_0.5_0.5_nl3$test_gbm)
# hist(scaledWeights_0.5_0.5_nl3$test_ranger)

# load("results/anova/aov_data.rda")

# TrainRMSEdelta = aov_data$train_rmse[aov_data$Model == "gbm"] - aov_data$train_rmse[aov_data$Model == "ranger"]
# 
# sum(TrainRMSEdelta < 0, na.rm = TRUE) # in 15174 cases GBM has better RMSE (RMSE negative as GBM has lower error)
# sum(TrainRMSEdelta > 0, na.rm = TRUE) # in 1026 cases RF has better RMSE (RMSE positive as RF has lower error)
