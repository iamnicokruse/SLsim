###############################################################################
#__________________________Comparing SLs performance__________________________#
###############################################################################

## load packages and data 
library(dplyr)
library(ggplot2)
library(tidyverse)

load("~/SLsim/results/anova/mixedANOVA_postHocEMMs.rda")

## develop data frame with EMMS of SLs across simulation conditions
df_SL <- bind_rows(
  df_emmNxModel %>%
    mutate(Factor = "N",
           Condition = as.character(N)),
  
  df_emmR2xModel %>%
    mutate(Factor = "Signal strength",
           Condition = as.character(R2)),
  
  df_emmRelxModel %>%
    mutate(Factor = "Reliability",
           Condition = as.character(rel)),
  
  df_emmlin_interxModel %>%
    mutate(Factor = "lin_inter",
          Condition = recode(
             as.character(lin_inter),
             "lin_inter1.0_0.0" = "100:0",
             "lin_inter0.5_0.5" = "50:50",
             "lin_inter0.0_1.0" = "0:100"
           )
    ),
  
  df_emmDGPxModel %>%
    mutate(Factor = "DGP",
           Condition = recode(
        as.character(dgp),
        "inter" = "interactions",
        "pwlinear" = "piecewise",
        "nonlinear3" = "stepwise"
      )
    )
) %>%
  filter(as.character(Model) %in% c(
    "sl_algorithm_mean",
    "sl_algorithm_nnls",
    "sl_algorithm_gbm"
  )) %>%
  mutate(
    Model = factor(
      as.character(Model),
      levels = c(
        "sl_algorithm_mean",
        "sl_algorithm_nnls",
        "sl_algorithm_gbm"
      ),
      labels = c("Mean", "NNLS", "GBM")
    )
  )

# turn variables to factors and set order of conditions
df_SL <- df_SL %>%
  mutate(
    Condition = factor(
      Condition,
      levels = c(
        "0.2", "0.5", "0.8",
        "N100", "N1000", "N3000",
        "0.7", "1",
        "0:100", "50:50", "100:0",
        "interactions", "piecewise", "stepwise"
      )
    ),
    Factor = factor(
      Factor,
      levels = c(
        "Signal strength",
        "N",
        "Reliability",
        "lin_inter",
        "DGP"
      )
    )
  )

# Function for illustration
pSL <- ggplot(
  df_SL,
  aes(
    x = Condition,
    y = emmean,
    color = Model,
    group = Model
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  facet_wrap(
    ~ Factor,
    scales = "free_x",
    ncol = 3,
    labeller = as_labeller(
      function(x) {
        x[x == "Signal strength"] <- "R[sim]^2"
        x
      },
      default = label_parsed
    )
  ) +
  labs(
    x = NULL,
    y = expression("Estimated marginal mean of " * R[test]^2),
    color = "Metalearner"
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey95"),
    panel.grid.minor = element_blank()
  )

pSL

# ggplot2::ggsave(filename = "plots/SLcomparison.png",
#                 plot = pSL,
#                 width = 14.30,
#                 height = 10.00,
#                 units = "in")

# Calculate mean differences of different metalearners within each simulation
# condition across all 100 simulation samples

load("results/anova/aov_data.rda")

aov_data <- aov_data %>%
  filter(Model %in% c(
    "sl_algorithm_mean",
    "sl_algorithm_nnls",
    "sl_algorithm_gbm"
  )) %>%
  select(
    c(
      "dgp",
      "ID",
      "lin_inter",
      "Model",
      "N",
      "R2",
      "rel",
      "test_rsquared"
    ))

meanPerf <- aov_data %>%
  group_by(lin_inter, Model, N, R2, rel, dgp) %>%
  summarise(
    mean_R2  = mean(test_rsquared, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = "Model",
    values_from = "mean_R2"
  )

slComp <- meanPerf %>%
  mutate(
    `NNLS - Mean` =
      sl_algorithm_nnls - sl_algorithm_mean,
    `NNLS - GBM` =
      sl_algorithm_nnls - sl_algorithm_gbm,
    `Mean - GBM` =
      sl_algorithm_mean - sl_algorithm_gbm
  )

as.data.frame(slComp %>%
  summarise(
    across(
      c(`NNLS - Mean`, `NNLS - GBM`, `Mean - GBM`),
      list(
        Mean = ~mean(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE),
        Positive = ~mean(.x > 0, na.rm = TRUE) * 100
        )
      )
    )
  )
