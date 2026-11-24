###############################################################################
#___________________________________Analysis__________________________________#
###############################################################################

## load packages and parameters

library(afex) # for aov_ez()
library(effectsize) # for efect size calculation; generalized eta²
library(emmeans)
library(ggplot2)
library(tidyverse)
library(cowplot)
library(purrr)

source("MLsim-main/utils/setParameters.R")
source("SLtools.R") # included plot functions from MLsim-Project

## load and restructure data to match expected data frame for anova 
dgpVec <- c("inter", "pwlinear", "nonlinear3")

for (iDGP in dgpVec) {
  dataVec = c("train", "test")
  for(iData in dataVec) {
    
    filePath <- paste0("results/", iDGP, "/dependentMeasures/")
    fileName <- paste0("res_", iDGP, "_df_allCond_", iData, ".rda")
    
    tmp <- get(load(paste0(filePath, fileName)))
    if(iData == "train") {
      tmp_long <- pivot_longer(tmp,
                          cols = everything(),      
                          names_to = "ID",
                          values_to = "train_Value")
      
      tmp_long <- separate(tmp_long, ID, into = c("rel", "R2_tmp", "lin_inter_tmp",
                                                  "lin_inter_tmp2", "N", "Metric", 
                                                  "Model_tmp", "ens1", "ens2"), 
                           sep = "_") %>%
        mutate(R2 = as.factor(sub("R2([0-9.]+)lin", "\\1", R2_tmp))) %>%
        mutate(Model = case_when(Model_tmp == "sl" ~ paste(Model_tmp, ens1, ens2, 
                                                           sep = "_"),
                                 Model_tmp != "sl" ~ Model_tmp)) %>%
        mutate(lin_inter = as.factor(paste("lin", lin_inter_tmp, lin_inter_tmp2, 
                                           sep = "_")))
      
      tempCols <- c("R2_tmp", "lin_inter_tmp", "lin_inter_tmp2", "Model_tmp", 
                    "ens1", "ens2")
      tmp_long <- tmp_long[, !names(tmp_long) %in% tempCols]
      tmp_long$dgp <- iDGP
      tmp_long <- tmp_long[, order(colnames(tmp_long))]
      
      rmse <- subset(tmp_long, Metric == "RMSE") %>%
        group_by(dgp, lin_inter, Model, N, R2, rel) %>%
        mutate(sample_no = seq_len(n())) %>%
        ungroup() %>%
        mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE)) %>%
        rename(!!paste0(iData, "_rmse") := !!sym(paste0(iData, "_Value")))
      rmse$Metric <- NULL
      rmse$sample_no <- NULL
      
      mae  <- subset(tmp_long, tmp_long$Metric == "MAE") %>%
        group_by(dgp, lin_inter, Model, N, R2, rel) %>%
        mutate(sample_no = seq_len(n())) %>%
        ungroup() %>%
        mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE))%>%
        rename(!!paste0(iData, "_mae") := !!sym(paste0(iData, "_Value")))
      mae$Metric <- NULL
      mae$sample_no <- NULL
      
      rsq  <- subset(tmp_long, tmp_long$Metric == "Rsquared") %>%
        group_by(dgp, lin_inter, Model, N, R2, rel) %>%
        mutate(sample_no = seq_len(n())) %>%
        ungroup() %>%
        mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE)) %>%
        rename(!!paste0(iData, "_rsquared") := !!sym(paste0(iData, "_Value")))
      rsq$Metric <- NULL
      rsq$sample_no <- NULL
      
      tmp_final = left_join(rmse, mae, by = c("dgp", "lin_inter", "Model", "N", "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, rsq, by = c("dgp", "lin_inter", "Model", "N", "R2", "rel", "ID"))
      tmp_final <- tmp_final[, order(colnames(tmp_final))]
      
    } else if (iData == "test") {
      tmp_long <- pivot_longer(tmp,
                               cols = everything(),      
                               names_to = "ID",
                               values_to = "test_Value")
      
      tmp_long <- separate(tmp_long, ID, into = c("rel", "R2_tmp", "lin_inter_tmp",
                                                  "lin_inter_tmp2", "N", "Metric", 
                                                  "Model_tmp", "ens1", "ens2"), 
                           sep = "_") %>%
        mutate(R2 = as.factor(sub("R2([0-9.]+)lin", "\\1", R2_tmp))) %>%
        mutate(Model = case_when(Model_tmp == "sl" ~ paste(Model_tmp, ens1, ens2, 
                                                           sep = "_"),
                                 Model_tmp != "sl" ~ Model_tmp)) %>%
        mutate(lin_inter = as.factor(paste("lin", lin_inter_tmp, lin_inter_tmp2, 
                                           sep = "_")))
      
      tempCols <- c("R2_tmp", "lin_inter_tmp", "lin_inter_tmp2", "Model_tmp", 
                    "ens1", "ens2")
      tmp_long <- tmp_long[, !names(tmp_long) %in% tempCols]
      tmp_long$dgp <- iDGP
      tmp_long <- tmp_long[, order(colnames(tmp_long))]
      
      rmse <- subset(tmp_long, Metric == "RMSE") %>%
        group_by(dgp, lin_inter, Model, N, R2, rel) %>%
        mutate(sample_no = seq_len(n())) %>%
        ungroup() %>%
        mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE)) %>%
        rename(!!paste0(iData, "_rmse") := !!sym(paste0(iData, "_Value")))
      rmse$Metric <- NULL
      rmse$sample_no <- NULL
      
      mae  <- subset(tmp_long, tmp_long$Metric == "MAE") %>%
        group_by(dgp, lin_inter, Model, N, R2, rel) %>%
        mutate(sample_no = seq_len(n())) %>%
        ungroup() %>%
        mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE))%>%
        rename(!!paste0(iData, "_mae") := !!sym(paste0(iData, "_Value")))
      mae$Metric <- NULL
      mae$sample_no <- NULL
      
      rsq  <- subset(tmp_long, tmp_long$Metric == "Rsquared") %>%
        group_by(dgp, lin_inter, Model, N, R2, rel) %>%
        mutate(sample_no = seq_len(n())) %>%
        ungroup() %>%
        mutate(ID = interaction(dgp, lin_inter, N, R2, rel, sample_no, drop = TRUE)) %>%
        rename(!!paste0(iData, "_rsquared") := !!sym(paste0(iData, "_Value")))
      rsq$Metric <- NULL
      rsq$sample_no <- NULL
      
      tmp_final = left_join(rmse, mae, by = c("dgp", "lin_inter", "Model", "N", "R2", "rel", "ID"))
      tmp_final = left_join(tmp_final, rsq, by = c("dgp", "lin_inter", "Model", "N", "R2", "rel", "ID"))
      tmp_final <- tmp_final[, order(colnames(tmp_final))]
    }
 
    if (iData == "train") {
    train <- tmp_final
    } else if (iData == "test") {
      test <- tmp_final
      aov_dgpSpec <- left_join(train, test,
                               by = c("dgp", "lin_inter", "Model", "N", "R2", "rel", "ID"),
                               suffix = c("", ""))
    }
  }
  
  if (iDGP == "inter") {
    aov_data <- aov_dgpSpec
  } else {
    aov_data <- rbind(aov_data, aov_dgpSpec)
  }
}


# turn all predictors to factors
aov_data <- aov_data %>%
  mutate(
    dgp = factor(dgp),
    N = factor(N),
    rel = factor(rel),
    Model = factor(Model)
  ) %>%
  mutate(across(everything(), ~replace_na(.x, 0)))

# dir.create("results/anova")
# save(aov_data, file = "results/anova/aov_data.rda")

## aov_data for anova w/ 
# ... between: 3 x 2 x 3 x 3 x 3  
#   N         (3)   {100, 1000, 3000}
#   rel       (2)   {0.7, 1}
#   R2        (3)   {0.2, 0.5, 0.8}
#   lin_inter (3)   {0.0_1.0, 0.5_0.5, 1.0_0.0}
#   dgp       (3)   {inter, pwlinear, nonlinear3}
# ... within:
# base model {glmnet, rpart, gbm, ranger, ensemble}
# meta model {nnls, glm, glmnet, ranger}

   # 
aov_rmse <- aov_ez(id = "ID",
                   dv = "test_rmse",
                   data = aov_data,
                   between = c("dgp", "lin_inter", "N", "R2", "rel"),
                   within = "Model")
# 
# aov_mae <- aov_ez(id = "ID",
#                    dv = "test_mae",
#                    data = aov_data,
#                    between = c("dgp", "lin_inter", "N", "R2", "rel"),
#                    within = "Model")

aov_rsquared <- aov_ez(id = "ID",
                   dv = "test_rsquared",
                   data = aov_data,
                   between = c("dgp", "lin_inter", "N", "R2", "rel"),
                   within = "Model")

# saving results of anova in list
 aov_results <- list() 
 aov_results[["rmse"]][["aov"]] <- aov_rmse
# aov_results[["mae"]][["aov"]] <- aov_mae
 aov_results[["rsquared"]][["aov"]] <- aov_rsquared


## calculate effect sizes (generalized eta_squared)

eta2rmse <- eta_squared(
  aov_rmse, # fitted model
  partial = FALSE, # not partial!
  generalized = TRUE, # generalized eta squared
  ci = 0.95,
  verbose = TRUE)

eta2rmse_ordered <- eta2rmse[order(eta2rmse$Eta2_generalized, decreasing = T),]
# 
# eta2mae <- eta_squared(
#   aov_mae, # fitted model
#   partial = FALSE, # not partial!
#   generalized = TRUE, # generalized eta squared
#   ci = 0.95,
#   verbose = TRUE)
# 
# eta2mae_ordered <- eta2mae[order(eta2mae$Eta2_generalized, decreasing = T),]

eta2rsquared <- eta_squared(
  aov_rsquared, # fitted model
  partial = FALSE, # not partial!
  generalized = TRUE, # generalized eta squared
  ci = 0.95,
  verbose = TRUE)

eta2rsquared_ordered <- eta2rsquared[order(eta2rsquared$Eta2_generalized, decreasing = T),]


# adding generalized eta2 results to list 
aov_results[["rmse"]][["eta2"]] <- eta2rmse
# aov_results[["mae"]][["eta2"]] <- eta2mae
aov_results[["rsquared"]][["eta2"]] <- eta2rsquared

aov_results[["rmse"]][["eta2_ordered"]] <- eta2rmse_ordered
# aov_results[["mae"]][["eta2_ordered"]] <- eta2mae_ordered
aov_results[["rsquared"]][["eta2_ordered"]] <- eta2rsquared_ordered

# save(aov_results, file = "results/anova/aov_results.rda")

## estimated marginal means (post hoc)
# interpretation: the higher the emmean-value the better the average performance
#                 of the according  condition of the factor of interest across 
#                 all other factors

# main effects
emmDGP <- emmeans(aov_rsquared, ~ dgp)

emmLin_inter <- emmeans(aov_rsquared, ~ lin_inter)

emmN <- emmeans(aov_rsquared, ~ N)

emmR2 <- emmeans(aov_rsquared, ~ R2)

emmRel <- emmeans(aov_rsquared, ~ rel)

emmModel <- emmeans(aov_rsquared, ~ Model)


# interactions of interest
emmR2xModel <- emmeans(aov_rsquared, ~ "Model", by = "R2")
emmRelxModel <- emmeans(aov_rsquared, ~ "Model", by = "rel")
emmlin_interxModel <- emmeans(aov_rsquared, ~ "Model", by = "lin_inter")
emmNxModel <- emmeans(aov_rsquared, ~ "Model", by = "N")
emmDGPxModel <- emmeans(aov_rsquared, ~ "Model", by = "dgp")
emmDGPxModelxlin_inter <- emmeans(aov_rsquared, ~ "Model", by = c("dgp", "lin_inter"))
emmDGPxModelxrel <- emmeans(aov_rsquared, ~ "Model", by = c("dgp", "rel"))
emmDGPxModelxN <- emmeans(aov_rsquared, ~ "Model", by = c("dgp", "N"))
emmDGPxModelxR2 <- emmeans(aov_rsquared, ~ "Model", by = c("dgp", "R2"))
emmDGPxModelxR2xNxlin_inter <- emmeans(aov_rsquared, ~ "Model", by = c("dgp", "R2", "N", "lin_inter"))

emmR2xRel <- emmeans(aov_rsquared, ~ "rel", by = "R2")
emmR2xlin_inter <- emmeans(aov_rsquared, ~ "lin_inter", by = "R2")
emmRelxlin_inter <- emmeans(aov_rsquared, ~ "lin_inter", by = "rel")

# save marginal means of interest
df_emmR2xModel <- as.data.frame(emmR2xModel)
df_emmDGPxModel <- as.data.frame(emmDGPxModel)
df_emmlin_interxModel <- as.data.frame(emmlin_interxModel)
df_emmR2xRel <- as.data.frame(emmR2xRel)
df_emmR2xlin_inter <- as.data.frame(emmR2xlin_inter)
df_emmRelxlin_inter <- as.data.frame(emmRelxlin_inter)
df_emmNxModel <- as.data.frame(emmNxModel)
df_emmRelxModel <- as.data.frame(emmRelxModel)

save(df_emmR2xModel, df_emmDGPxModel, df_emmlin_interxModel, df_emmNxModel,
     df_emmRelxModel, df_emmR2xRel, df_emmR2xlin_inter, df_emmRelxlin_inter, 
     file = "results/anova/mixedANOVA_postHocEMMs.rda")

## plot interaction of N and model performance using R2 as dependent measure
# load("~/SLsim/results/anova/mixedANOVA_postHocEMMs.rda")
colRamp <- colorRampPalette(c("#6f9c3d", "#b8c36b", "#ffb366", "#ff8829", "#fe6b40"))(n = 200)
limit.bias <- 1

df_emmR2xModel$Model <- factor(df_emmR2xModel$Model,
                              levels = c("gbm", "ranger", "glmnet", "rpart", 
                                         "avNNet", "sl_algorithm_gbm",
                                         "sl_algorithm_nnls", "sl_algorithm_mean"), 
                              labels = c("GBM", "RF", "ENET", "CART", 
                                         "NNET", "sl_gbm",
                                         "sl_nnls", "sl_mean"))

df_emmR2xModel$R2 <- factor(df_emmR2xModel$R2, 
                              levels = c("0.2", "0.5", "0.8"), 
                              labels = c("0.2", "0.5", "0.8")) 



# plot with legend to see if colour coding is accurate
(plot4guide <- ggplot(df_emmR2xModel, 
                      aes(x = R2, y = Model, fill = emmean)) + 
    geom_tile() +
    geom_text(aes(x = R2, y = Model, label = round(emmean, 2)), 
              color="black", size=rel(5)) +
    scale_fill_gradientn("",
                         colours = colRamp[length(colRamp):1],
                         values = scales::rescale(
                           # limited do +/- limit.bias
                           x = seq(from = 0,
                                   to = limit.bias, length.out = 200),
                           from = c(0, limit.bias)),
                         limits = c(0, limit.bias))) 

(plot4guide <- themeFunction(plot4guide))

# heatmap of R2xModel interaction
(pR2xModel <- plotHeatmap(df_emmR2xModel, df_emmR2xModel$R2, df_emmR2xModel$Model,
                         xLabel = expression(R[sim]^2), yLabel = "Model"))
(pR2xModel <- themeFunction(pR2xModel))

# heatmap of DGPxModel interaction
df_emmDGPxModel$Model <- factor(df_emmDGPxModel$Model,
                               levels = c("gbm", "ranger", "glmnet", "rpart", 
                                          "avNNet", "sl_algorithm_gbm",
                                          "sl_algorithm_nnls", "sl_algorithm_mean"), 
                               labels = c("GBM", "RF", "ENET", "CART", 
                                          "NNET", "sl_gbm",
                                          "sl_nnls", "sl_mean"))

df_emmDGPxModel$dgp <- factor(df_emmDGPxModel$dgp,
                                levels = c("inter", "pwlinear", "nonlinear3"), 
                                labels = c("inter", "piecewise", "stepwise"))

(pDGPxModel <- plotHeatmap(df_emmDGPxModel, df_emmDGPxModel$dgp, df_emmDGPxModel$Model,
                          xLabel = "DGP", yLabel = "Model"))
(pDGPxModel <- themeFunction(pDGPxModel))

# heatmap of lin_interxModel interaction
df_emmlin_interxModel$Model <- factor(df_emmlin_interxModel$Model,
                                levels = c("gbm", "ranger", "glmnet", "rpart", 
                                           "avNNet", "sl_algorithm_gbm",
                                           "sl_algorithm_nnls", "sl_algorithm_mean"), 
                                labels = c("GBM", "RF", "ENET", "CART", 
                                           "NNET", "sl_gbm",
                                           "sl_nnls", "sl_mean"))

df_emmlin_interxModel$lin_inter <- factor(df_emmlin_interxModel$lin_inter, 
                                       levels = c("lin_inter0.0_1.0", "lin_inter0.5_0.5", "lin_inter1.0_0.0"),
                                       labels = c("0:100", "50:50", "100:0"))

(plin_interxModel <- plotHeatmap(df_emmlin_interxModel, df_emmlin_interxModel$lin_inter, df_emmlin_interxModel$Model,
                           xLabel = "lin_inter", yLabel = "Model"))
(plin_interxModel <- themeFunction(plin_interxModel))

# heatmap of R2xRel interaction
df_emmR2xRel$R2 <- factor(df_emmR2xRel$R2, 
                          levels = c("0.2", "0.5", "0.8"), 
                          labels = c("0.2", "0.5", "0.8")) 

df_emmR2xRel$rel <- factor(df_emmR2xRel$rel, 
                            levels = c("0.7", "1"), 
                            labels = c("0.7", "1")) 

(pR2xRel <- plotHeatmap(df_emmR2xRel, df_emmR2xRel$R2, df_emmR2xRel$rel,
                          xLabel = expression(R[sim]^2), yLabel = "Reliability"))
(pR2xRel <- themeFunction(pR2xRel))

# heatmap of R2xlin_inter interaction
df_emmR2xlin_inter$R2 <- factor(df_emmR2xlin_inter$R2, 
                          levels = c("0.2", "0.5", "0.8"), 
                          labels = c("0.2", "0.5", "0.8")) 

df_emmR2xlin_inter$lin_inter <- factor(df_emmR2xlin_inter$lin_inter, 
                                       levels = c("lin_inter0.0_1.0", "lin_inter0.5_0.5", "lin_inter1.0_0.0"),
                                       labels = c("0:100", "50:50", "100:0"))

(pR2xlin_inter <- plotHeatmap(df_emmR2xlin_inter, df_emmR2xlin_inter$R2, df_emmR2xlin_inter$lin_inter,
                        xLabel = expression(R[sim]^2), yLabel = "lin_inter"))
(pR2xlin_inter <- themeFunction(pR2xlin_inter))

# heatmap of Relxlin_inter interaction
df_emmRelxlin_inter$rel <- factor(df_emmRelxlin_inter$rel, 
                           levels = c("0.7", "1"), 
                           labels = c("0.7", "1")) 

df_emmRelxlin_inter$lin_inter <- factor(df_emmRelxlin_inter$lin_inter, 
                                       levels = c("lin_inter0.0_1.0", "lin_inter0.5_0.5", "lin_inter1.0_0.0"),
                                       labels = c("0:100", "50:50", "100:0"))

(pRelxlin_inter <- plotHeatmap(df_emmRelxlin_inter, df_emmRelxlin_inter$rel, df_emmRelxlin_inter$lin_inter,
                              xLabel = "Reliability", yLabel = "lin_inter"))
(pRelxlin_inter <- themeFunction(pRelxlin_inter))
