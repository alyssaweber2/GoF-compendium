library(tidyverse)
library(here)



## Reading in CSVs
multiRunGoFTimeNesting <- read_csv(here("analysis/data/derived_data/notIdeal_timing_nesting.csv"))
multiRunGoFTimeEmerged <- read_csv(here("analysis/data/derived_data/notIdeal_timing_emerged.csv"))
multiRunGoFTimeCellSum <- read_csv(here("analysis/data/derived_data/notIdeal_timing_cellSum.csv"))



### Sampling Timing

#### NRMSE

##### Nesting bees per day



nestingmultiRunGraphTimeNRMSE <- ggplot(multiRunGoFTimeNesting |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NRMSE", title = "NRMSE values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphTimeNRMSE


##### Emerged bees per year sample analysis


emergedmultiRunGraphTimeNRMSE <- ggplot(multiRunGoFTimeEmerged |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NRMSE", title = "NRMSE values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphTimeNRMSE


##### Cell sum per day sample analysis


cellSummultiRunGraphTimeNRMSE <- ggplot(multiRunGoFTimeCellSum |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NRMSE", title = "NRMSE values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphTimeNRMSE


#### NMAE

##### Nesting bees per day sample analysis


nestingmultiRunGraphTimeNMAE <- ggplot(multiRunGoFStochNesting |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NMAE", title = "NMAE values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphTimeNMAE


##### Emerged bees per year sample analysis


emergedmultiRunGraphTimeNMAE <- ggplot(multiRunGoFTimeEmerged |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NMAE", title = "NMAE values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphTimeNMAE


##### Cell sum per day sample analysis


cellSummultiRunGraphTimeNMAE <- ggplot(multiRunGoFTimeCellSum |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NMAE", title = "NMAE values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphTimeNMAE


#### ME

##### Nesting bees per day sample analysis


nestingmultiRunGraphTimeME <- ggplot(multiRunGoFTimeNesting |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "ME", title = "ME values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphTimeME


##### Emerged bees per year sample analysis


emergedmultiRunGraphTimeME <- ggplot(multiRunGoFTimeEmerged |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "ME", title = "ME values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphTimeME


##### Cell sum per day sample analysis


cellSummultiRunGraphTimeME <- ggplot(multiRunGoFTimeCellSum |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "ME", title = "ME values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphTimeME


#### RSR

##### Nesting bees per day sample analysis


nestingmultiRunGraphTimeRSR <- ggplot(multiRunGoFTimeNesting |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "RSR", title = "RSR values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphTimeRSR


##### Emerged bees per year sample analysis


emergedmultiRunGraphTimeRSR <- ggplot(multiRunGoFTimeEmerged |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "RSR", title = "RSR values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphTimeRSR


##### Cell sum per day sample analysis


cellSummultiRunGraphTimeRSR <- ggplot(multiRunGoFTimeCellSum |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "RSR", title = "RSR values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphTimeRSR


#### Summarized

##### Nesting


(nestingmultiRunGraphTimeNRMSE + nestingmultiRunGraphTimeNMAE ) /
  (nestingmultiRunGraphTimeME + nestingmultiRunGraphTimeRSR )


##### Emerged


(emergedmultiRunGraphTimeNRMSE + emergedmultiRunGraphTimeNMAE ) /
  (emergedmultiRunGraphTimeME + emergedmultiRunGraphTimeRSR )


##### Cell Sum


(cellSummultiRunGraphTimeNRMSE + cellSummultiRunGraphTimeNMAE ) /
  (cellSummultiRunGraphTimeME + cellSummultiRunGraphTimeRSR )

