library(tidyverse)
library(here)

## Reading in CSVs
multiRunGoFStochNesting <- read_csv(here("analysis/data/derived_data/notIdeal_stochastic_nesting.csv"))
multiRunGoFStochEmerged <- read_csv(here("analysis/data/derived_data/notIdeal_stochastic_emerged.csv"))
multiRunGoFStochCellSum <- read_csv(here("analysis/data/derived_data/notIdeal_stochastic_cellSum.csv"))


### Stochasticity Analysis

#### NRMSE

##### Nesting bees per day



nestingmultiRunGraphStochNRMSE <- ggplot(multiRunGoFStochNesting |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NRMSE", title = "NRMSE values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphStochNRMSE


##### Emerged bees per year sample analysis


emergedmultiRunGraphStochNRMSE <- ggplot(multiRunGoFStochEmerged |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NRMSE", title = "NRMSE values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphStochNRMSE


##### Cell sum per day sample analysis


cellSummultiRunGraphStochNRMSE <- ggplot(multiRunGoFStochCellSum |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NRMSE", title = "NRMSE values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphStochNRMSE


#### NMAE

##### Nesting bees per day sample analysis


nestingmultiRunGraphStochNMAE <- ggplot(multiRunGoFStochNesting |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NMAE", title = "NMAE values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphStochNMAE


##### Emerged bees per year sample analysis


emergedmultiRunGraphStochNMAE <- ggplot(multiRunGoFStochEmerged |> filter(Gof == "nrmse")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NMAE", title = "NMAE values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphStochNMAE


##### Cell sum per day sample analysis


cellSummultiRunGraphStochNMAE <- ggplot(multiRunGoFStochCellSum |> filter(Gof == "nmae")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "NMAE", title = "NMAE values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphStochNMAE


#### ME

##### Nesting bees per day sample analysis


nestingmultiRunGraphStochME <- ggplot(multiRunGoFStochNesting |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "ME", title = "ME values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphStochME


##### Emerged bees per year sample analysis


emergedmultiRunGraphStochME <- ggplot(multiRunGoFStochEmerged |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "ME", title = "ME values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphStochME


##### Cell sum per day sample analysis


cellSummultiRunGraphStochME <- ggplot(multiRunGoFStochCellSum |> filter(Gof == "me")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "ME", title = "ME values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphStochME


#### RSR

##### Nesting bees per day sample analysis


nestingmultiRunGraphStochRSR <- ggplot(multiRunGoFStochNesting |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "RSR", title = "RSR values of five random instances with varied time intervals every 30 days for
       nesting bees per day", fill = "Instance")
nestingmultiRunGraphStochRSR


##### Emerged bees per year sample analysis


emergedmultiRunGraphStochRSR <- ggplot(multiRunGoFStochEmerged |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "RSR", title = "RSR values of five random instances with stochasticity for
       emerged bees per yr", fill = "Instance")
emergedmultiRunGraphStochRSR


##### Cell sum per day sample analysis


cellSummultiRunGraphStochRSR <- ggplot(multiRunGoFStochCellSum |> filter(Gof == "rsr")) +
  geom_boxplot(aes(factor(instance), y = value, fill = factor(instance))) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red", size = 0.25) +
  labs(x = "Instance", y = "RSR", title = "RSR values of five random instances with stochasticity for
       cell sums per day", fill = "Instance")
cellSummultiRunGraphStochRSR


#### Stochastic Analysis Summarized

##### Nesting


(nestingmultiRunGraphStochNRMSE + nestingmultiRunGraphStochNMAE) /
  (nestingmultiRunGraphStochME + nestingmultiRunGraphStochRSR)



##### Emerged


(emergedmultiRunGraphStochNRMSE + emergedmultiRunGraphStochNMAE ) /
  (emergedmultiRunGraphStochME + emergedmultiRunGraphStochRSR)



##### Cell Sum


(cellSummultiRunGraphStochNRMSE + cellSummultiRunGraphStochNMAE ) /
  ( cellSummultiRunGraphStochME + cellSummultiRunGraphStochRSR )

