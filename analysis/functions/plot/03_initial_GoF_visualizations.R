# Visualizing GoF metrics from initial GoF attainment
# The objectives of this file is to visualize the GoF metrics of each sampling
# method for each of the 3 target model outputs

## Loading in libraries and source code

library(tidyverse)
library(here)
library(patchwork)


## Loading in csv files

allGoFNesting <- read_csv(here("analysis/data/derived_data/all_gof_nesting.csv"))

allGoFEmerged <- read_csv(here("analysis/data/derived_data/all_gof_emerged.csv"))

allGoFCellSum <- read_csv(here("analysis/data/derived_data/all_gof_cellSum.csv"))



## Making the loaded dfs into long-form dfs

allGoFNestingLong <- allGoFNesting %>%
  pivot_longer(
    cols = c(nrmse, nmae, me, rsr),
    names_to = "GoF",
    values_to = "value")
allGoFEmergedLong <- allGoFEmerged %>%
  pivot_longer(
    cols = c(nrmse, nmae, me, rsr),
    names_to = "GoF",
    values_to = "value"
  )
allGoFCellSumLong<- allGoFCellSum %>%
  pivot_longer(
    cols = c(nrmse, nmae, me, rsr),
    names_to = "GoF",
    values_to = "value"
  )


## Creating the plots -> GoF metric performance for each output, comparing sampling methods

### Nesting bees

nrmseNestingGraph <- ggplot(allGoFNestingLong |> filter(GoF == "nrmse")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "NRMSE",
       title = "Comparison of NRMSE values between sampling methods
       for daily nesting bees")
nrmseNestingGraph

nmaeNestingGraph <- ggplot(allGoFNestingLong |> filter(GoF == "nmae")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "NMAE",
       title = "Comparison of NMAE values between sampling methods
       for daily nesting bees")
nmaeNestingGraph

meNestingGraph <- ggplot(allGoFNestingLong |> filter(GoF == "me")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "ME",
       title = "Comparison of ME values between sampling methods
       for daily nesting bees")
meNestingGraph

rsrNestingGraph <- ggplot(allGoFNestingLong |> filter(GoF == "rsr")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "RSR",
       title = "Comparison of RSR values between sampling methods
       for daily nesting bees")
rsrNestingGraph


### Emerged bees

nrmseEmergedGraph <- ggplot(allGoFEmergedLong |> filter(GoF == "nrmse")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "NRMSE",
       title = "Comparison of NRMSE values between sampling methods
       for daily emerged bees")
nrmseEmergedGraph

nmaeEmergedGraph <- ggplot(allGoFEmergedLong |> filter(GoF == "nmae")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "NMAE",
       title = "Comparison of NMAE values between sampling methods
       for daily emerged bees")
nmaeEmergedGraph

meEmergedGraph <- ggplot(allGoFEmergedLong |> filter(GoF == "me")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "ME",
       title = "Comparison of ME values between sampling methods
       for daily emerged bees")
meEmergedGraph

rsrEmergedGraph <- ggplot(allGoFEmergedLong |> filter(GoF == "rsr")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "RSR",
       title = "Comparison of RSR values between sampling methods
       for daily emerged bees")
rsrEmergedGraph


## Daily cell sums

nrmseCellSumGraph <- ggplot(allGoFCellSumLong |> filter(GoF == "nrmse")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "NRMSE",
       title = "Comparison of NRMSE values between sampling methods
       for daily cell sums ")
nrmseCellSumGraph

nmaeCellSumGraph <- ggplot(allGoFCellSumLong |> filter(GoF == "nmae")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "NMAE",
       title = "Comparison of NMAE values between sampling methods
       for daily cell sums")
nmaeCellSumGraph

meCellSumGraph <- ggplot(allGoFCellSumLong |> filter(GoF == "me")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "ME",
       title = "Comparison of ME values between sampling methods
       for daily cell sums")
meCellSumGraph

rsrCellSumGraph <- ggplot(allGoFCellSumLong |> filter(GoF == "rsr")) +
  geom_boxplot(aes(x = factor(samplingMethod, levels = c("near perfect",
                                                         "realistic",
                                                         "not ideal")),
                   y = value,
                   fill = samplingMethod)) +
  scale_fill_viridis_d(option = "D") +
  theme_minimal() +
  labs(x = "Sampling Method",
       y = "RSR",
       title = "Comparison of RSR values between sampling methods
       for daily cell sums")
rsrCellSumGraph
