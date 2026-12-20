

  # Visualizations for the sample size analysis, scaled and non-scaled

  ## Loading in libraries


library(tidyverse)
library(here)


## Reading in csv files


sampleAnalysisGoFNesting <- read_csv(file = here("analysis/data/derived_data/sample_size_nesting.csv"))
nestSmpAnScaled<- read_csv(file = here("analysis/data/derived_data/sample_size_nesting_scaled.csv"))

sampleAnalysisGoFEmerged<- read_csv(file = here("analysis/data/derived_data/sample_size_emerged.csv"))
emergedSmpAnScaled<- read_csv(file = here("analysis/data/derived_data/sample_size_emerged_scaled.csv"))

sampleAnalysisGoFCellSum<- read_csv(file = here("analysis/data/derived_data/sample_size_cellSum.csv"))
cellSumSmpAnScaled<- read_csv(file = here("analysis/data/derived_data/sample_size_cellSum_scaled.csv"))




### NRMSE

#### Nesting bees per day sample analysis



nestingSampleAnalysisGraphNRMSE <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSampleAnalysisGraphNRMSE

nestingRawSampleAnalysisNRMSE <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleAnalysisNRMSE

nestingVioSampleAnalysisNRMSE <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleAnalysisNRMSE



##### Scaled sample sizes to 100


nestingSmpAnGraphNRMSEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSmpAnGraphNRMSEScaled

nestingRawSmpAnGraphNRMSEScaled <- ggplot( nestSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSmpAnGraphNRMSEScaled

nestingVioSmpAnGraphNRMSEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSmpAnGraphNRMSEScaled


#Stability for 40 samples or more

#### Emerged bees per year sample analysis


emergedSampleAnalysisGraphNRMSE <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSampleAnalysisGraphNRMSE

emergedRawSampleAnalysisNRMSE <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleAnalysisNRMSE

emergedVioSampleAnalysisNRMSE <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleAnalysisNRMSE



##### Scaled sample sizes to 100


emergedSmpAnGraphNRMSEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSmpAnGraphNRMSEScaled

emergedRawSmpAnGraphNRMSEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for total emerged bee - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSmpAnGraphNRMSEScaled

emergedVioSmpAnGraphNRMSEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSmpAnGraphNRMSEScaled


#60 samples or higher is best, the variability starts

#### Cell sum per day sample analysis


cellSumSampleAnalysisGraphNRMSE <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSampleAnalysisGraphNRMSE

cellSumRawSampleAnalysisNRMSE <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSampleAnalysisNRMSE

cellSumVioSampleAnalysisNRMSE <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleAnalysisNRMSE



##### Scaled sample sizes to 100


cellSumSmpAnGraphNRMSEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSmpAnGraphNRMSEScaled

cellSumRawSmpAnGraphNRMSEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSmpAnGraphNRMSEScaled

cellSumVioSmpAnGraphNRMSEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "nrmse")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NRMSE", title = "NRMSE values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSmpAnGraphNRMSEScaled


### NMAE

#### Nesting bees per day sample analysis


nestingSampleAnalysisGraphNMAE <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSampleAnalysisGraphNMAE

nestingRawSampleAnalysisNMAE <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "nmae")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleAnalysisNMAE

nestingVioSampleAnalysisNMAE <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleAnalysisNMAE



##### Scaled sample sizes to 100


nestingSmpAnGraphNMAEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSmpAnGraphNMAEScaled

nestingRawSmpAnGraphNMAEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "nmae")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSmpAnGraphNMAEScaled

nestingVioSmpAnGraphNMAEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSmpAnGraphNMAEScaled


#36 or more samples is stable, anything under starts to vary

#### Emerged bees per year sample analysis


emergedSampleAnalysisGraphNMAE <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSampleAnalysisGraphNMAE

emergedRawSampleAnalysisNMAE <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "nmae")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleAnalysisNMAE

emergedVioSampleAnalysisNMAE <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleAnalysisNMAE



##### Scaled sample sizes to 100


emergedSmpAnGraphNMAEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSmpAnGraphNMAEScaled

emergedRawSmpAnGraphNMAEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "nmae")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for total emerged bee - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSmpAnGraphNMAEScaled

emergedVioSmpAnGraphNMAEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSmpAnGraphNMAEScaled


#60 samples or more is stable, anything under starts to vary

#### Cell sum per day sample analysis


cellSumSampleAnalysisGraphNMAE <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSampleAnalysisGraphNMAE


cellSumRawSampleAnalysisNMAE <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "nmae")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSampleAnalysisNMAE


cellSumVioSampleAnalysisNMAE <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleAnalysisNMAE


##### Scaled sample sizes to 100


cellSumSmpAnGraphNMAEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSmpAnGraphNMAEScaled

cellSumRawSmpAnGraphNMAEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "nmae")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSmpAnGraphNMAEScaled

cellSumVioSmpAnGraphNMAEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "nmae")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "NMAE", title = "NMAE values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSmpAnGraphNMAEScaled


#48 samples or more is stable, anything other is varied

### ME

#### Nesting bees per day sample analysis




nestingSampleAnalysisGraphME <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSampleAnalysisGraphME


nestingRawSampleAnalysisME <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "me")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleAnalysisME

nestingVioSampleAnalysisME <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "me")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleAnalysisME



##### Scaled sample sizes to 100


nestingSmpAnGraphMEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSmpAnGraphMEScaled

nestingRawSmpAnGraphMEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "me")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSmpAnGraphMEScaled

nestingVioSmpAnGraphMEScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "me")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSmpAnGraphMEScaled


#Many outliers, but samples above 38 are stable

#### Emerged bees per year sample analysis


emergedSampleAnalysisGraphME <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSampleAnalysisGraphME

emergedRawSampleAnalysisME <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "me")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleAnalysisME

emergedVioSampleAnalysisME <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "me")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleAnalysisME




##### Scaled samples to 100


emergedSmpAnGraphMEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSmpAnGraphMEScaled

emergedRawSmpAnGraphMEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "me")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for total emerged bee - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSmpAnGraphMEScaled

emergedVioSmpAnGraphMEScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "me")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSmpAnGraphMEScaled


#60 samples or more is stable, generally lots of outliers

#### Cell sum per day sample analysis


cellSumSampleAnalysisGraphME <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSampleAnalysisGraphME

cellSumRawSampleAnalysisME <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSampleAnalysisME

cellSumVioSampleAnalysisME <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "me")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleAnalysisME


##### Scales samples to 100


cellSumSmpAnGraphMEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSmpAnGraphMEScaled

cellSumRawSmpAnGraphMEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "me")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSmpAnGraphMEScaled

cellSumVioSmpAnGraphMEScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "me")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "ME", title = "ME values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSmpAnGraphMEScaled


#34 samples or more is stable

### RSR

#### Nesting bees per day sample analysis



nestingSampleAnalysisGraphRSR <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSampleAnalysisGraphRSR

nestingRawSampleAnalysisRSR <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "rsr")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSampleAnalysisRSR

nestingVioSampleAnalysisRSR <- ggplot(sampleAnalysisGoFNesting |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for nesting bees per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSampleAnalysisRSR


##### Scaling samples to 100


nestingSmpAnGraphRSRScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingSmpAnGraphRSRScaled

nestingRawSmpAnGraphRSRScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "rsr")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingRawSmpAnGraphRSRScaled

nestingVioSmpAnGraphRSRScaled <- ggplot(nestSmpAnScaled |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for nesting bees per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
nestingVioSmpAnGraphRSRScaled


#38 samples or more is stable, then starts to vary

#### Emerged bees per year sample analysis


emergedSampleAnalysisGraphRSR <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSampleAnalysisGraphRSR

emergedRawSampleAnalysisRSR <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "rsr")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSampleAnalysisRSR

emergedVioSampleAnalysisRSR <- ggplot(sampleAnalysisGoFEmerged |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for total emerged bees", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSampleAnalysisRSR


##### Scaled samples to 100


emergedSmpAnGraphRSRScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedSmpAnGraphRSRScaled

emergedRawSmpAnGraphRSRScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "rsr")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for total emerged bee - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedRawSmpAnGraphRSRScaled

emergedVioSmpAnGraphRSRScaled <- ggplot(emergedSmpAnScaled |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for total emerged bees - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
emergedVioSmpAnGraphRSRScaled


#60 samples or more is stable, then starts to vary

#### Cell sum per day sample analysis


cellSumSampleAnalysisGraphRSR <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSampleAnalysisGraphRSR

cellSumRawSampleAnalysisRSR <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "rsr")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSampleAnalysisRSR

cellSumVioSampleAnalysisRSR <- ggplot(sampleAnalysisGoFCellSum |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for cell sum per day", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSampleAnalysisRSR


##### Scaled samples to 100


cellSumSmpAnGraphRSRScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumSmpAnGraphRSRScaled

cellSumRawSmpAnGraphRSRScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "rsr")) +
  geom_point(aes(factor(sampleSize), y = value, color = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumRawSmpAnGraphRSRScaled

cellSumVioSmpAnGraphRSRScaled <- ggplot(cellSumSmpAnScaled |> filter(Gof == "rsr")) +
  geom_violin(aes(factor(sampleSize), y = value, fill = factor(sampleSize))) +
  labs(x = "Sample Size", y = "RSR", title = "RSR values of different sample sizes for cell sum per day - SCALED to 100", fill = "Sample Size") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  theme(legend.position = "none")
cellSumVioSmpAnGraphRSRScaled


