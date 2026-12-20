

  # Visualizations from sampling frequency analysis

  ## Loading in libraries

library(tidyverse)
library(here)
library(patchwork)



## Loading in csv files


sampleFreqNestingComb <- read_csv(here("analysis/data/derived_data/sample_freq_nesting.csv"))
sampleFreqEmergedComb<- read_csv(here("analysis/data/derived_data/sample_freq_emerged.csv"))
sampleFreqCellSumComb<- read_csv(here("analysis/data/derived_data/sample_freq_cellSum.csv"))



## boxplots, scatter plots, and violin plots for each GoF and each output

### NRMSE

#### Nesting bees per day sample analysis



nestingSampleFreqGraphNRMSE <- ggplot(sampleFreqNestingComb |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sample frequencies for
       nesting bees per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
nestingSampleFreqGraphNRMSE


nestingRawSampleFreqNRMSE <- ggplot(sampleFreqNestingComb |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sample frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleFreqNRMSE


nestingVioSampleFreqNRMSE <- ggplot(sampleFreqNestingComb |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sampling frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleFreqNRMSE




#### Emerged bees per year sample analysis


emergedSampleFreqGraphNRMSE <- ggplot(sampleFreqEmergedComb |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sample frequencies for
       emerged bees", fill = "Sampling Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSampleFreqGraphNRMSE


emergedRawSampleFreqNRMSE <- ggplot(sampleFreqEmergedComb |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sample frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleFreqNRMSE


emergedVioSampleFreqNRMSE <- ggplot(sampleFreqEmergedComb |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sampling frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleFreqNRMSE



#### Cell sum per day sample analysis


cellSumSampleFreqGraphNRMSE <- ggplot(sampleFreqCellSumComb |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sample frequencies for
       cell sum per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
cellSumSampleFreqGraphNRMSE


cellSumRawSampleFreqNRMSE <- ggplot(sampleFreqCellSumComb |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sample frequencies for daily cell sums", fill = "Sample Interval") +
  theme(legend.position = "none")
cellSumRawSampleFreqNRMSE


cellSumVioSampleFreqNRMSE <- ggplot(sampleFreqCellSumComb |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NRMSE", title = "NRMSE values of different sampling frequencies for daily cell sums", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleFreqNRMSE




### NMAE

#### Nesting bees per day sample analysis


nestingSampleFreqGraphNMAE <- ggplot(sampleFreqNestingComb |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sample frequencies for
       nesting bees per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
nestingSampleFreqGraphNMAE


nestingRawSampleFreqNMAE <- ggplot(sampleFreqNestingComb |> filter(Gof == "nmae")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sample frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleFreqNMAE


nestingVioSampleFreqNMAE <- ggplot(sampleFreqNestingComb |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sampling frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleFreqNMAE



#### Emerged bees per year sample analysis


emergedSampleFreqGraphNMAE <- ggplot(sampleFreqEmergedComb |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sample frequencies for
       emerged bees", fill = "Sampling Interval") +
  theme(legend.position = "none")
emergedSampleFreqGraphNMAE


emergedRawSampleFreqNMAE <- ggplot(sampleFreqEmergedComb |> filter(Gof == "nmae")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sample frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleFreqNMAE


emergedVioSampleFreqNMAE <- ggplot(sampleFreqEmergedComb |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sampling frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleFreqNMAE


#### Cell sum per day sample analysis


cellSumSampleFreqGraphNMAE <- ggplot(sampleFreqCellSumComb |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sample frequencies for
       cell sum per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
cellSumSampleFreqGraphNMAE


cellSumRawSampleFreqNMAE <- ggplot(sampleFreqCellSumComb |> filter(Gof == "nmae")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sample frequencies for daily cell sums", fill = "Sample Interval") +
  theme(legend.position = "none")
cellSumRawSampleFreqNMAE


cellSumVioSampleFreqNMAE <- ggplot(sampleFreqCellSumComb |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "NMAE", title = "NMAE values of different sampling frequencies for daily cell sums", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleFreqNMAE


### ME

#### Nesting bees per day sample analysis


nestingSampleFreqGraphME <- ggplot(sampleFreqNestingComb |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sample frequencies for
       nesting bees per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
nestingSampleFreqGraphME


nestingRawSampleFreqME <- ggplot(sampleFreqNestingComb |> filter(Gof == "me")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sample frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleFreqME


nestingVioSampleFreqME <- ggplot(sampleFreqNestingComb |> filter(Gof == "me")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sampling frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleFreqME



#### Emerged bees per year sample analysis


emergedSampleFreqGraphME <- ggplot(sampleFreqEmergedComb |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sample frequencies for
       emerged bees", fill = "Sampling Interval") +
  theme(legend.position = "none")
emergedSampleFreqGraphME



emergedRawSampleFreqME <- ggplot(sampleFreqEmergedComb |> filter(Gof == "me")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sample frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleFreqME


emergedVioSampleFreqME <- ggplot(sampleFreqEmergedComb |> filter(Gof == "me")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sampling frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleFreqME



#### Cell sum per day sample analysis


cellSumSampleFreqGraphME <- ggplot(sampleFreqCellSumComb |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sample frequencies for
       cell sum per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
cellSumSampleFreqGraphME


cellSumRawSampleFreqME <- ggplot(sampleFreqCellSumComb |> filter(Gof == "me")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sample frequencies for daily cell sums", fill = "Sample Interval") +
  theme(legend.position = "none")
cellSumRawSampleFreqME


cellSumVioSampleFreqME <- ggplot(sampleFreqCellSumComb |> filter(Gof == "me")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "ME", title = "ME values of different sampling frequencies for daily cell sums", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleFreqME



### RSR

#### Nesting bees per day sample analysis


nestingSampleFreqGraphRSR <- ggplot(sampleFreqNestingComb |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sample frequencies for
       nesting bees per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
nestingSampleFreqGraphRSR



nestingRawSampleFreqRSR <- ggplot(sampleFreqNestingComb |> filter(Gof == "rsr")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sample frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleFreqRSR


nestingVioSampleFreqRSR <- ggplot(sampleFreqNestingComb |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sampling frequencies for nesting bees per day", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleFreqRSR




#### Emerged bees per year sample analysis


emergedSampleFreqGraphRSR <- ggplot(sampleFreqEmergedComb |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sample frequencies for
       emerged bees", fill = "Sampling Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSampleFreqGraphRSR


emergedRawSampleFreqRSR <- ggplot(sampleFreqEmergedComb |> filter(Gof == "rsr")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sample frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleFreqRSR


emergedVioSampleFreqRSR <- ggplot(sampleFreqEmergedComb |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sampling frequencies for emerged bees", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleFreqRSR



#### Cell sum per day sample analysis


cellSumSampleFreqGraphRSR <- ggplot(sampleFreqCellSumComb |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sample frequencies for
       cell sum per day", fill = "Sampling Interval") +
  theme(legend.position = "none")
cellSumSampleFreqGraphRSR


cellSumRawSampleFreqRSR <- ggplot(sampleFreqCellSumComb |> filter(Gof == "rsr")) +
  geom_point(aes(factor(samplingInterval), y = value, color = factor(samplingInterval))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sample frequencies for daily cell sums", fill = "Sample Interval") +
  theme(legend.position = "none")
cellSumRawSampleFreqRSR


cellSumVioSampleFreqRSR <- ggplot(sampleFreqCellSumComb |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(samplingInterval), y = value, fill = factor(samplingInterval))) +
  labs(x = "Sampling Interval", y = "RSR", title = "RSR values of different sampling frequencies for daily cell sums", fill = "Sample Interval") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleFreqRSR



### **Summarized**

#### Nesting



# Boxplots
(nestingSampleFreqGraphNRMSE + nestingSampleFreqGraphNMAE) /
  (nestingSampleFreqGraphME + nestingSampleFreqGraphME)

# Raw data
(nestingRawSampleFreqNRMSE + nestingRawSampleFreqNMAE) /
  (nestingRawSampleFreqME + nestingRawSampleFreqRSR)

# Violin plots
(nestingVioSampleFreqNRMSE + nestingVioSampleFreqNMAE) /
  (nestingVioSampleFreqME + nestingVioSampleFreqRSR)



#### Emerged



# Boxplots
(emergedSampleFreqGraphNRMSE + emergedSampleFreqGraphNMAE) /
  (emergedSampleFreqGraphME + emergedSampleFreqGraphME)

# Raw data
(emergedRawSampleFreqNRMSE + emergedRawSampleFreqNMAE) /
  (emergedRawSampleFreqME + emergedRawSampleFreqRSR)

# Violin plots
(emergedVioSampleFreqNRMSE + emergedVioSampleFreqNMAE) /
  (emergedVioSampleFreqME + emergedVioSampleFreqRSR)


#### Cell Sum



# Boxplots
(cellSumSampleFreqGraphNRMSE + cellSumSampleFreqGraphNMAE) /
  (cellSumSampleFreqGraphME + cellSumSampleFreqGraphME)


# Raw data
(cellSumRawSampleFreqNRMSE + cellSumRawSampleFreqNMAE) /
  (cellSumRawSampleFreqME + cellSumRawSampleFreqRSR)

# Violin plots
(cellSumVioSampleFreqNRMSE + cellSumVioSampleFreqNMAE) /
  (cellSumVioSampleFreqME + cellSumVioSampleFreqRSR)



