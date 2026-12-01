###############################################################################
#____________________________Ploting R2 and Overfit___________________________#
###############################################################################

## load packages for plotting
library(ggplot2)
library(ggh4x)
library(tidyverse)

## get parameter values and utility functions 
source("MLsim-main/utils/setParameters.R")
source("MLsim-main/utils/analysisTools.R")

## create plot folder
plotFolder <- "plots"
if (!file.exists(plotFolder)){
  dir.create(plotFolder)
}

## get data
load("results/anova/aov_data.rda")
rmCols <- c("train_mae", "test_mae", "train_rmse", "test_rmse", "train_rsquared", "ID")
plot_data <- aov_data[, !names(aov_data) %in% rmCols]


performanceStats <- plot_data %>%
  group_by(lin_inter, Model, N, R2, rel, dgp) %>%
  summarise(
    M  = mean(test_rsquared, na.rm = TRUE),
    SD = sd(test_rsquared, na.rm = TRUE),
    SE = SD / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(
    Model = recode(
      Model,
      "glmnet" = "ENET",
      "rpart" = "CART",
      "ranger" = "RF",
      "gbm" = "GBM",
      "avNNet" = "NNET",
      "sl_algorithm_mean" = "MEAN-SL",
      "sl_algorithm_nnls" = "NNLS-SL",
      "sl_algorithm_gbm" = "GBM-SL"
    )
  ) %>%
  mutate(
    lin_inter = recode(
      lin_inter,
      "lin_inter0.0_1.0" = "EC 0:100",
      "lin_inter0.5_0.5" = "EC 50:50",
      "lin_inter1.0_0.0" = "EC 100:0"
    )
  ) %>%
  mutate(
    dgp = recode(
      dgp,
      "inter" = "interactions",
      "pwlinear" = "piecewise-linear",
      "nonlinear3" = "stepwise"
    )
  )

## Illustration specifications
modelLineColors <- c("#1F77B4", "#FF7F0E", "#2CA02C" ,"#D62728" ,"#9467BD",
                     "#8C564B", "#E377C2", "#17BECF")
modelPointShapes <- c(18, 1, 3, 4, 15, 16, 17, 8)

lin_interPanelColors <- c("#F44336", "#9C27B0", "#1565C0")
relColValues <- c("#999999", "#444444") # rel = 0.7, rel = 1
R2ColValues <- c("#999999", "#555555", "#222222")
linetypeVec <- c("dotted", "dashed", "solid")

# Function to plot R2 similar to MLsim
plotR2_likeMLsim <- function(data, plotMeasure, title = "", yLabel = "",
                             yMin = NULL, yMax = NULL){
  ggplot(data,
         aes(x = N, y = plotMeasure, 
             group = interaction(R2, Model), linetype = R2, color = Model)) +
    geom_line(linewidth = 1, alpha = 0.4) +
    geom_point(aes(shape = Model), size = 3) +
    scale_linetype_manual(name = expression(R[sim]^2), values = linetypeVec,
                          guide = guide_legend(override.aes = list(size = 2, alpha = 0.8))) +
    scale_color_manual(values = modelLineColors) +
    scale_shape_manual(values = modelPointShapes) +
    scale_y_continuous(limits = c(yMin, yMax), breaks=seq(
      ifelse(yMin %% 0.2 == 0, yMin, yMin + 0.1), yMax, 0.2)) +
    geom_hline(aes(yintercept = 0)) +
    facet_grid2(lin_inter ~ rel,
                strip = strip_themed(
                  background_y = list(element_rect(fill = alpha(lin_interPanelColors[1], 0.4)),  # [1] must be set to [3]
                                      element_rect(fill = alpha(lin_interPanelColors[2], 0.4)),  # when creating plots
                                      element_rect(fill = alpha(lin_interPanelColors[3], 0.4))), # for EC 100:0
                  background_x = list(element_rect(fill = alpha(relColValues[2], 0.4)),
                                      element_rect(fill = alpha(relColValues[1], 0.4))))) +
    geom_hline(yintercept = setParam$dgp$Rsquared[1], col = "black",
               alpha = 0.4, linetype = linetypeVec[1]) +
    geom_hline(yintercept = setParam$dgp$Rsquared[2], col = "black",
               alpha = 0.4, linetype = linetypeVec[2]) +
    geom_hline(yintercept = setParam$dgp$Rsquared[3], col = "black",
               alpha = 0.4, linetype = linetypeVec[3]) +
    ylab(yLabel) +
    xlab("") +
    ggtitle(title) +
    guides(colour = "none", shape = "none")
}

themeFunction <- function(plotObject, guides = T){
  pTmp <- plotObject + theme(
    panel.grid.major = element_line(linewidth = 0.15, linetype = 'solid', color = "lightgrey"), 
    panel.grid.minor = element_line(linewidth = 0.1, linetype = 'solid', color = "lightgrey"),
    panel.background = element_rect(color = "white", fill = "white"),
    plot.title = element_text(size = 15, face = "bold"),
    axis.text.y = element_text(size = 25),
    axis.text.x = element_text(size = 25),
    axis.title.x = element_text(size = 25),
    axis.title.y = element_text(size = 25),
    strip.text.x = element_text(size = 20),
    strip.text.y = element_text(size = 20),
    #legend.position = c(.85, .39), 
    legend.position = "bottom", 
    legend.title = element_text(size = 25),
    legend.text = element_text(size = 20),
    legend.key.width = unit(2, "cm"),
    legend.box = "horizontal")
  if (guides == F) {
    pTmp <- pTmp + guides(color = "none", shape = "none", linetype = "none")
  }
  return(pTmp)
}

# # separate data sets to plot dgp specific data 
# subFig_inter <- subset(performanceStats, dgp == "inter") 
# #subFig_inter$Model <- gsub("algorithm_", "", subFig_inter$Model)
# subFig_pw    <- subset(performanceStats, dgp == "pwlinear")
# #subFig_pw$Model <- gsub("algorithm_", "", subFig_pw$Model)
# subFig_nl3   <- subset(performanceStats, dgp == "nonlinear3")
# #subFig_nl3$Model <- gsub("algorithm_", "", subFig_nl3$Model)
# 
# 
# 
# # create plots
# fig_inter <- plotR2_likeMLsim(subFig_inter, plotMeasure = subFig_inter$M, title = "", yLabel = expression(R[test]^2),
#                     yMin = 0, yMax = 0.9)
# (fig_inter <- themeFunction(fig_inter))
# (fig_inter <- fig_inter + geom_text(
#   data = subFig_inter[which(subFig_inter$N == "N1000" &
#                             subFig_inter$R2 == "0.8"),],
#   aes(x = N, y = 0.85, label = Model, color = Model), position = position_dodge(3)))
# 
# fig_pw <- plotR2_likeMLsim(subFig_pw, plotMeasure = subFig_pw$M, title = "", yLabel = expression(R[test]^2),
#                     yMin = 0, yMax = 0.9)
# (fig_pw <- themeFunction(fig_pw))
# (fig_pw <- fig_pw + geom_text(
#   data = subFig_pw[which(subFig_pw$N == "N1000" &
#                               subFig_pw$R2 == "0.8"),],
#   aes(x = N, y = 0.85, label = Model, color = Model), position = position_dodge(3)))
# 
# fig_nl3 <- plotR2_likeMLsim(subFig_nl3, plotMeasure = subFig_nl3$M, title = "", yLabel = expression(R[test]^2),
#                     yMin = 0, yMax = 0.9)
# (fig_nl3 <- themeFunction(fig_nl3))
# (fig_nl3 <- fig_nl3 + geom_text(
#   data = subFig_nl3[which(subFig_nl3$N == "N1000" &
#                               subFig_nl3$R2 == "0.8"),],
#   aes(x = N, y = 0.85, label = Model, color = Model), position = position_dodge(3)))
# 
# # saving final plots
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_inter.png"),
#                 plot = fig_inter,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_pwlinear.png"),
#                 plot = fig_pw,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_nonlinear3.png"),
#                 plot = fig_nl3,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")


## Plots but with only NNLS-SL and baselearners
performanceStats_oneSL_DGPincluded <- subset(performanceStats, Model %in% c("GBM", 
                                                                "ENET", 
                                                                "CART",
                                                                "RF",
                                                                "NNET",
                                                                "NNLS-SL"
                                                                ))

                                                                
## Plots for EC 50:50 and EC 0:100                                                                                                                                ))
# dgp = inter
subFig_inter_oneSL_DGPincluded <- subset(performanceStats_oneSL_DGPincluded, dgp == "interactions" & lin_inter != "EC 100:0")
#subFig_inter_oneSL_DGPincluded$Model <- gsub("algorithm_", "", subFig_inter_oneSL_DGPincluded$Model)

fig_inter_oneSL_DGPincluded <- plotR2_likeMLsim(subFig_inter_oneSL_DGPincluded,
                                    plotMeasure = subFig_inter_oneSL_DGPincluded$M, 
                                    title = "", yLabel = expression(R[test]^2),
                                    yMin = 0, yMax = 0.9)
(fig_inter_oneSL_DGPincluded <- themeFunction(fig_inter_oneSL_DGPincluded))
(fig_inter_oneSL_DGPincluded <- fig_inter_oneSL_DGPincluded + 
    geom_point(
      data = subFig_inter_oneSL_DGPincluded[which(subFig_inter_oneSL_DGPincluded$N == "N1000" &
                                        subFig_inter_oneSL_DGPincluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = subFig_inter_oneSL_DGPincluded[which(subFig_inter_oneSL_DGPincluded$N == "N1000" &
                                        subFig_inter_oneSL_DGPincluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))
# dgp = pwlinear
subFig_pw_oneSL_DGPincluded <- subset(performanceStats_oneSL_DGPincluded, dgp == "piecewise" & lin_inter != "EC 100:0")
#subFig_pw_oneSL_DGPincluded$Model <- gsub("algorithm_", "", subFig_pw_oneSL_DGPincluded$Model)

fig_pw_oneSL_DGPincluded <- plotR2_likeMLsim(subFig_pw_oneSL_DGPincluded,
                                    plotMeasure = subFig_pw_oneSL_DGPincluded$M, 
                                    title = "", yLabel = expression(R[test]^2),
                                    yMin = 0, yMax = 0.9)
(fig_pw_oneSL_DGPincluded <- themeFunction(fig_pw_oneSL_DGPincluded))
(fig_pw_oneSL_DGPincluded <- fig_pw_oneSL_DGPincluded + 
    geom_point(
      data = subFig_pw_oneSL_DGPincluded[which(subFig_pw_oneSL_DGPincluded$N == "N1000" &
                                     subFig_pw_oneSL_DGPincluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = subFig_pw_oneSL_DGPincluded[which(subFig_pw_oneSL_DGPincluded$N == "N1000" &
                                     subFig_pw_oneSL_DGPincluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))
# dgp = nonlinear3
subFig_nl3_oneSL_DGPincluded <- subset(performanceStats_oneSL_DGPincluded, dgp == "stepwise" & lin_inter != "EC 100:0")
#subFig_nl3_oneSL_DGPincluded$Model <- gsub("algorithm_", "", subFig_nl3_oneSL_DGPincluded$Model)

fig_nl3_oneSL_DGPincluded <- plotR2_likeMLsim(subFig_nl3_oneSL_DGPincluded,
                                    plotMeasure = subFig_nl3_oneSL_DGPincluded$M, 
                                    title = "", yLabel = expression(R[test]^2),
                                    yMin = 0, yMax = 0.9)
(fig_nl3_oneSL_DGPincluded <- themeFunction(fig_nl3_oneSL_DGPincluded))
(fig_nl3_oneSL_DGPincluded <- fig_nl3_oneSL_DGPincluded + 
    geom_point(
      data = subFig_nl3_oneSL_DGPincluded[which(subFig_nl3_oneSL_DGPincluded$N == "N1000" &
                                      subFig_nl3_oneSL_DGPincluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = subFig_nl3_oneSL_DGPincluded[which(subFig_nl3_oneSL_DGPincluded$N == "N1000" &
                                      subFig_nl3_oneSL_DGPincluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_inter_oneSL_DGPincluded.png"),
#                 plot = fig_inter_oneSL_DGPincluded,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_pw_oneSL_DGPincluded.png"),
#                 plot = fig_pw_oneSL_DGPincluded,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_nl3_oneSL_DGPincluded.png"),
#                 plot = fig_nl3_oneSL_DGPincluded,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")



## Plots for EC 100:0

performanceStats_oneSL_DGPexcluded <- subset(performanceStats, Model %in% c("GBM", 
                                                                            "ENET", 
                                                                            "CART",
                                                                            "RF",
                                                                            "NNET",
                                                                            "NNLS-SL"
))

# dgp = inter
subFig_inter_oneSL_DGPexcluded <- subset(performanceStats_oneSL_DGPexcluded, dgp == "interactions" & lin_inter == "EC 100:0")
#subFig_inter_oneSL_DGPexcluded$Model <- gsub("algorithm_", "", subFig_inter_oneSL_DGPexcluded$Model)

fig_inter_oneSL_DGPexcluded <- plotR2_likeMLsim(subFig_inter_oneSL_DGPexcluded,
                                                plotMeasure = subFig_inter_oneSL_DGPexcluded$M, 
                                                title = "", yLabel = expression(R[test]^2),
                                                yMin = 0, yMax = 0.9)
(fig_inter_oneSL_DGPexcluded <- themeFunction(fig_inter_oneSL_DGPexcluded))
(fig_inter_oneSL_DGPexcluded <- fig_inter_oneSL_DGPexcluded + 
    geom_point(
      data = subFig_inter_oneSL_DGPexcluded[which(subFig_inter_oneSL_DGPexcluded$N == "N1000" &
                                                    subFig_inter_oneSL_DGPexcluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = subFig_inter_oneSL_DGPexcluded[which(subFig_inter_oneSL_DGPexcluded$N == "N1000" &
                                                    subFig_inter_oneSL_DGPexcluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))
# dgp = pwlinear
subFig_pw_oneSL_DGPexcluded <- subset(performanceStats_oneSL_DGPexcluded, dgp == "piecewise" & lin_inter == "EC 100:0")
#subFig_pw_oneSL_DGPexcluded$Model <- gsub("algorithm_", "", subFig_pw_oneSL_DGPexcluded$Model)

fig_pw_oneSL_DGPexcluded <- plotR2_likeMLsim(subFig_pw_oneSL_DGPexcluded,
                                             plotMeasure = subFig_pw_oneSL_DGPexcluded$M, 
                                             title = "", yLabel = expression(R[test]^2),
                                             yMin = 0, yMax = 0.9)
(fig_pw_oneSL_DGPexcluded <- themeFunction(fig_pw_oneSL_DGPexcluded))
(fig_pw_oneSL_DGPexcluded <- fig_pw_oneSL_DGPexcluded + 
    geom_point(
      data = subFig_pw_oneSL_DGPexcluded[which(subFig_pw_oneSL_DGPexcluded$N == "N1000" &
                                                 subFig_pw_oneSL_DGPexcluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = subFig_pw_oneSL_DGPexcluded[which(subFig_pw_oneSL_DGPexcluded$N == "N1000" &
                                                 subFig_pw_oneSL_DGPexcluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))
# dgp = nonlinear3
subFig_nl3_oneSL_DGPexcluded <- subset(performanceStats_oneSL_DGPexcluded, dgp == "stepwise" & lin_inter == "EC 100:0")
#subFig_nl3_oneSL_DGPexcluded$Model <- gsub("algorithm_", "", subFig_nl3_oneSL_DGPexcluded$Model)

fig_nl3_oneSL_DGPexcluded <- plotR2_likeMLsim(subFig_nl3_oneSL_DGPexcluded,
                                              plotMeasure = subFig_nl3_oneSL_DGPexcluded$M, 
                                              title = "", yLabel = expression(R[test]^2),
                                              yMin = 0, yMax = 0.9)
(fig_nl3_oneSL_DGPexcluded <- themeFunction(fig_nl3_oneSL_DGPexcluded))
(fig_nl3_oneSL_DGPexcluded <- fig_nl3_oneSL_DGPexcluded + 
    geom_point(
      data = subFig_nl3_oneSL_DGPexcluded[which(subFig_nl3_oneSL_DGPexcluded$N == "N1000" &
                                                  subFig_nl3_oneSL_DGPexcluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = subFig_nl3_oneSL_DGPexcluded[which(subFig_nl3_oneSL_DGPexcluded$N == "N1000" &
                                                  subFig_nl3_oneSL_DGPexcluded$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_inter_oneSL_DGPexcluded.png"),
#                 plot = fig_inter_oneSL_DGPexcluded,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_pw_oneSL_DGPexcluded.png"),
#                 plot = fig_pw_oneSL_DGPexcluded,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_nl3_oneSL_DGPexcluded.png"),
#                 plot = fig_nl3_oneSL_DGPexcluded,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")


# similar plots but with only SLs with different metalearners and subset of 
# data (dgp = "inter")
# plotR2_likeMLsim_onlySL <- function(data, plotMeasure, title = "", yLabel = "",
#                              yMin = NULL, yMax = NULL){
#   ggplot(data,
#          aes(x = N, y = plotMeasure,
#              group = interaction(R2, Model), linetype = R2, color = Model)) +
#     geom_line(linewidth = 1, alpha = 0.4) +
#     geom_point(aes(shape = Model), size = 3) +
#     scale_linetype_manual(name = expression(R[sim]^2), values = linetypeVec,
#                           guide = guide_legend(override.aes = list(size = 2, alpha = 0.8))) +
#     scale_color_manual(values = modelLineColors[5:8]) +
#     scale_shape_manual(values = modelPointShapes[5:8]) +
#     scale_y_continuous(limits = c(yMin, yMax), breaks=seq(
#       ifelse(yMin %% 0.2 == 0, yMin, yMin + 0.1), yMax, 0.2)) +
#     geom_hline(aes(yintercept = 0)) +
#     facet_grid2(lin_inter ~ rel,
#                 strip = strip_themed(
#                   background_y = list(element_rect(fill = alpha(lin_interPanelColors[1], 0.4)),
#                                       element_rect(fill = alpha(lin_interPanelColors[2], 0.4)),
#                                       element_rect(fill = alpha(lin_interPanelColors[3], 0.4))),
#                   background_x = list(element_rect(fill = alpha(relColValues[2], 0.4)),
#                                       element_rect(fill = alpha(relColValues[1], 0.4))))) +
#     geom_hline(yintercept = setParam$dgp$Rsquared[1], col = "black",
#                alpha = 0.4, linetype = linetypeVec[1]) +
#     geom_hline(yintercept = setParam$dgp$Rsquared[2], col = "black",
#                alpha = 0.4, linetype = linetypeVec[2]) +
#     geom_hline(yintercept = setParam$dgp$Rsquared[3], col = "black",
#                alpha = 0.4, linetype = linetypeVec[3]) +
#     ylab(yLabel) +
#     xlab("Sample Size (N)") +
#     ggtitle(title) +
#     guides(colour = "none", shape = "none")
# }
#
# performanceStats_onlySL <- subset(performanceStats, Model %in% c("NNLS-SL",
#                                                                  "GMB-SL",
#                                                                  "MEAN-SL"
#                                                                  ))

# subFig_inter_onlySL <- subset(performanceStats_onlySL, dgp == "inter")
# subFig_inter_onlySL$Model <- gsub("algorithm_", "", subFig_inter_onlySL$Model)
# 
# fig_inter_onlySL <- plotR2_likeMLsim_onlySL(subFig_inter_onlySL,
#                                             plotMeasure = subFig_inter_onlySL$M,
#                                             title = "dgp = inter", yLabel = expression(R[test]^2),
#                                             yMin = 0, yMax = 0.9)
# (fig_inter_onlySL <- themeFunction(fig_inter_onlySL))
# (fig_inter_onlySL <- fig_inter_onlySL + geom_text(
#   data = subFig_inter_onlySL[which(subFig_inter_onlySL$N == "N1000" &
#                                     subFig_inter_onlySL$R2 == "0.8"),],
#   aes(x = N, y = 0.85, label = Model, color = Model), position = position_dodge(3)))
# 
# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_inter_onlySL.png"),
#                 plot = fig_inter_onlySL,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")


### compare best baselearners to Super Learners ###

# data
performanceStats_SLBL <- subset(performanceStats, Model %in% c("GBM", 
                                                               "ENET",
                                                               "MEAN-SL",
                                                               "NNLS-SL",
                                                               "GBM-SL")
                                & rel %in% c("1")
)

# Graphic specifications
DGPColValues <- c("#228833", "#EECC66", "#D55E00")
modelLineColors2 <- c("#FF7F0E", "#2CA02C", "#E377C2", "#17BECF", "#8C564B")
modelPointShapes2 <- c(1, 3, 17, 8, 16)

# plot R2 similar to MLsim
plotR2_SLBL <- function(data, title = "", yLabel = "",
                        yMin = NULL, yMax = NULL){
  
  data <- data %>%
    filter(
      (dgp == "interactions" & Model %in% c("ENET", "MEAN-SL", "NNLS-SL", "GBM-SL")) |
        (dgp != "interactions" & lin_inter == "lin_inter 100:0" & Model %in% c("ENET", "MEAN-SL", "NNLS-SL", "GBM-SL")) |
        (dgp != "interactions" & lin_inter != "lin_inter 100:0" & Model %in% c("GBM", "MEAN-SL", "NNLS-SL", "GBM-SL"))
    ) %>%
    mutate(
      dgp = factor(dgp, levels = c(
        "interactions",
        "piecewise-linear",
        "stepwise"
      ))
    )
  
  ggplot(data,
         aes(x = N, y = M,
             group = interaction(R2, Model), linetype = R2, color = Model)) +
    geom_line(linewidth = 1, alpha = 0.4) +
    geom_point(aes(shape = Model), size = 3) +
    scale_linetype_manual(name = expression(R[sim]^2), values = linetypeVec,
                          guide = guide_legend(override.aes = list(size = 2, alpha = 0.8))) +
    scale_color_manual(values = modelLineColors2) +
    scale_shape_manual(values = modelPointShapes2) +
    scale_y_continuous(limits = c(yMin, yMax), breaks=seq(
      ifelse(yMin %% 0.2 == 0, yMin, yMin + 0.1), yMax, 0.2)) +
    geom_hline(aes(yintercept = 0)) +
    facet_grid2(lin_inter ~ dgp,
                strip = strip_themed(
                  background_y = list(element_rect(fill = alpha(lin_interPanelColors[1], 0.4)),
                                      element_rect(fill = alpha(lin_interPanelColors[2], 0.4)),
                                      element_rect(fill = alpha(lin_interPanelColors[3], 0.4))),
                  background_x = list(element_rect(fill = alpha(DGPColValues[3], 0.4)),
                                      element_rect(fill = alpha(DGPColValues[2], 0.4)),
                                      element_rect(fill = alpha(DGPColValues[1], 0.4))))) +
    geom_hline(yintercept = setParam$dgp$Rsquared[1], col = "black",
               alpha = 0.4, linetype = linetypeVec[1]) +
    geom_hline(yintercept = setParam$dgp$Rsquared[2], col = "black",
               alpha = 0.4, linetype = linetypeVec[2]) +
    geom_hline(yintercept = setParam$dgp$Rsquared[3], col = "black",
               alpha = 0.4, linetype = linetypeVec[3]) +
    ylab(yLabel) +
    xlab("") +
    ggtitle(title) +
    guides(colour = "none", shape = "none")
}



fig_allDGPs_SLBL <- plotR2_SLBL(performanceStats_SLBL,
                         title = "", yLabel = expression(R[test]^2),
                         yMin = 0, yMax = 0.9)

(fig_allDGPs_SLBL <- themeFunction(fig_allDGPs_SLBL))
(fig_allDGPs_SLBL <- fig_allDGPs_SLBL + 
    geom_point(
      data = performanceStats_SLBL[which(performanceStats_SLBL$N == "N1000" &
                                     performanceStats_SLBL$R2 == "0.8"), ],
      aes(x = N, y = 0.85, color = Model, shape = Model),
      position = position_dodge(2.5),
      size = 2
    ) +
    geom_text(
      data = performanceStats_SLBL[which(performanceStats_SLBL$N == "N1000" &
                                     performanceStats_SLBL$R2 == "0.8"), ],
      aes(x = N, y = 0.85, label = Model, color = Model),
      position = position_dodge(2.5),
      hjust = -0.25
    ))

# ggplot2::ggsave(filename = paste0(plotFolder, "/performancePlot_allDGPs_rel1SLBL.png"),
#                 plot = fig_allDGPs_SLBL,
#                 width = 18.30,
#                 height = 13.00,
#                 units = "in")
# 
