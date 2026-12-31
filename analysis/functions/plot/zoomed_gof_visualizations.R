## Loading in libraries, source code, and csvs

library(tidyverse)
library(here)
library(patchwork)

allGofZoomedNesting <- read_csv(here("analysis/data/derived_data/all_gof_nesting_zoomed.csv"))
allGofZoomedEmerged <- read_csv(here("analysis/data/derived_data/all_gof_emerged_zoomed.csv"))
allGofZoomedCellSum <- read_csv(here("analysis/data/derived_data/all_gof_cellSum_zoomed.csv"))

source(here("analysis/functions/plot/03_initial_GoF_visualizations.R"))

# Creating plots for each of the GoFs with zoomed in data, then comparing them to the
# original GoF visualizations


## Making the loaded dfs into long-form dfs

allGoFNestingZoomedLong <- allGofZoomedNesting %>%
  pivot_longer(
    cols = c(nrmse, nmae, me, rsr),
    names_to = "GoF",
    values_to = "value")
allGoFEmergedZoomedLong <- allGofZoomedEmerged %>%
  pivot_longer(
    cols = c(nrmse, nmae, me, rsr),
    names_to = "GoF",
    values_to = "value"
  )
allGoFCellSumZoomedLong<- allGofZoomedCellSum %>%
  pivot_longer(
    cols = c(nrmse, nmae, me, rsr),
    names_to = "GoF",
    values_to = "value"
  )


## Creating the plots -> GoF metric performance for each output, comparing sampling methods

### Nesting bees

nrmseNestingGraphZoomed <- ggplot(allGoFNestingZoomedLong |> filter(GoF == "nrmse")) +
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
       for daily nesting bees with zoomed activity times")
nrmseNestingGraphZoomed

nmaeNestingGraphZoomed <- ggplot(allGoFNestingZoomedLong |> filter(GoF == "nmae")) +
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
       for daily nesting bees with zoomed activity times")
nmaeNestingGraphZoomed

meNestingGraphZoomed <- ggplot(allGoFNestingZoomedLong |> filter(GoF == "me")) +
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
       for daily nesting bees with zoomed activity times")
meNestingGraphZoomed

rsrNestingGraphZoomed <- ggplot(allGoFNestingZoomedLong |> filter(GoF == "rsr")) +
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
       for daily nesting bees with zoomed activity times")
rsrNestingGraphZoomed


### Emerged bees

nrmseEmergedGraphZoomed <- ggplot(allGoFEmergedZoomedLong |> filter(GoF == "nrmse")) +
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
       for daily emerged bees with zoomed activity times")
nrmseEmergedGraphZoomed

nmaeEmergedGraphZoomed <- ggplot(allGoFEmergedZoomedLong |> filter(GoF == "nmae")) +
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
       for daily emerged bees with zoomed activity times")
nmaeEmergedGraphZoomed

meEmergedGraphZoomed <- ggplot(allGoFEmergedZoomedLong |> filter(GoF == "me")) +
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
       for daily emerged bees with zoomed activity times")
meEmergedGraphZoomed

rsrEmergedGraphZoomed <- ggplot(allGoFEmergedZoomedLong |> filter(GoF == "rsr")) +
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
       for daily emerged bees with zoomed activity times")
rsrEmergedGraphZoomed


## Daily cell sums

nrmseCellSumGraphZoomed <- ggplot(allGoFCellSumZoomedLong |> filter(GoF == "nrmse")) +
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
       for daily cell sums with zoomed activity times")
nrmseCellSumGraphZoomed

nmaeCellSumGraphZoomed <- ggplot(allGoFCellSumZoomedLong |> filter(GoF == "nmae")) +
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
       for daily cell sums with zoomed activity times")
nmaeCellSumGraphZoomed

meCellSumGraphZoomed <- ggplot(allGoFCellSumZoomedLong |> filter(GoF == "me")) +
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
       for daily cell sums with zoomed activity times")
meCellSumGraphZoomed

rsrCellSumGraphZoomed <- ggplot(allGoFCellSumZoomedLong |> filter(GoF == "rsr")) +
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
       for daily cell sums with zoomed activity times")
rsrCellSumGraphZoomed


## Comparisons to the non zoomed data

### Nesting
nrmseNestingGraphZoomed + nrmseNestingGraph & scale_y_continuous(limits = c(0,1))

nmaeNestingGraphZoomed + nmaeNestingGraph & scale_y_continuous(limits = c(0,1))

meNestingGraphZoomed + meNestingGraph & scale_y_continuous(limits = c(0,1))

rsrNestingGraphZoomed + rsrNestingGraph & scale_y_continuous(limits = c(0,1))


### Emerged

nrmseEmergedGraphZoomed + nrmseEmergedGraph & scale_y_continuous(limits = c(0,1))

nmaeEmergedGraphZoomed + nmaeEmergedGraph & scale_y_continuous(limits = c(0,1))

meEmergedGraphZoomed + meEmergedGraph & scale_y_continuous(limits = c(0,1))

rsrEmergedGraphZoomed + rsrEmergedGraph & scale_y_continuous(limits = c(0,1))


### Cell Sums

nrmseCellSumGraphZoomed + nrmseCellSumGraph & scale_y_continuous(limits = c(0,1))

nmaeCellSumGraphZoomed + nmaeCellSumGraph & scale_y_continuous(limits = c(0,1))

meCellSumGraphZoomed + meCellSumGraph & scale_y_continuous(limits = c(0,1))

rsrCellSumGraphZoomed + rsrCellSumGraph & scale_y_continuous(limits = c(0,1))



