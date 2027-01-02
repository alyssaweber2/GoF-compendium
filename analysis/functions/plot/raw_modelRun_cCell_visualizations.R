## importing libraries and csv files
library(tidyverse)
library(patchwork)
library(here)



modelPoolOutput <- read_csv(here("analysis/data/raw_data/nlrxOutput/test-100-runs_lhs.csv"))

# I need the csv files for each of the sampling methods to make the graphs
## Sampling the dfs for each of the samples, need to grab that and export from other analyses
## Load those into this R Script, then insert into ggplots

rawNearPerfDF_cCell <- read_csv(here("analysis/data/derived_data/raw_output_nearPerf_cCell.csv"))
rawRealisticDF_cCell <- read_csv(here("analysis/data/derived_data/raw_output_realistic_cCell.csv"))
rawNotIdealDF_cCell <- read_csv(here("analysis/data/derived_data/raw_output_notIdeal_cCell.csv"))



## Model pool output data organization
modelPoolOutput <- modelPoolOutput |>
  filter(`[step]` > 2555, `[step]` <= 2920) |>
  rename(run = `[run number]`,
         timestep = `[step]`)|>
  select(timestep,
         run,
         bees.nesting.today,
         sum.cells.today,
         sum.cells)

## Calculating the average from the model pool df for each output
avgModelRun <- data.frame()

avgModelRun <- modelPoolOutput |>
  group_by(timestep) |>
  summarize(avgNesting = mean(bees.nesting.today),
            avgCCell = mean(sum.cells),
            avgCellSum = mean(sum.cells.today))


## Near-perfect graphs with 3 different model outputs
rawNestingNearPerf <- ggplot() +
  geom_line(data = rawNearPerfDF_cCell, aes(x = timestep, y = nestingSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgNesting), color = "darkred") +
  labs(x =  "timestep",
       y = "# of nesting bees per day",
       title = "Sampled data output vs avg modelled output
       100 samples, near-perfect sampling")


rawCCellNearPerf <- ggplot() +
  geom_line(data = rawNearPerfDF_cCell, aes(x = timestep, y = cCellSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgCCell), color = "darkred")  +
  labs(x =  "timestep",
       y = "# of cumulative cells",
       title = "Sampled data output vs avg modelled output
       100 samples, near-perfect sampling")

rawCellSumNearPerf <- ggplot() +
  geom_line(data = rawNearPerfDF_cCell, aes(x = timestep, y = cellNumSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgCellSum), color = "darkred")  +
  labs(x =  "timestep",
       y = "# of cells created per day",
       title = "Sampled data output vs avg modelled output
       100 samples, near-perfect sampling")






## Realistic graphs with 3 different model outputs
rawNestingRealistic <- ggplot() +
  geom_line(data = rawRealisticDF_cCell, aes(x = timestep, y = nestingSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgNesting), color = "darkred") +
  labs(x =  "timestep",
       y = "# of nesting bees per day",
       title = "Sampled data output vs avg modelled output
       25 samples, realistic sampling")


rawCCellRealistic <- ggplot() +
  geom_line(data = rawRealisticDF_cCell, aes(x = timestep, y = cCellSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgCCell), color = "darkred")  +
  labs(x =  "timestep",
       y = "# of cumulative cells",
       title = "Sampled data output vs avg modelled output
       25 samples, realistic sampling")

rawCellSumRealistic <- ggplot() +
  geom_line(data = rawRealisticDF_cCell, aes(x = timestep, y = cellNumSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgCellSum), color = "darkred")  +
  labs(x =  "timestep",
       y = "# of cells created per day",
       title = "Sampled data output vs avg modelled output
       25 samples, realistic sampling")




## Not-ideal graphs with 3 different outputs
rawNestingNotIdeal <- ggplot() +
  geom_line(data = rawNotIdealDF_cCell, aes(x = timestep, y = nestingSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgNesting), color = "darkred") +
  labs(x =  "timestep",
       y = "# of nesting bees per day",
       title = "Sampled data output vs avg modelled output
       5 samples, not-ideal sampling")


rawCCellNotIdeal <- ggplot() +
  geom_line(data = rawNotIdealDF_cCell, aes(x = timestep, y = cCellSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgCCell), color = "darkred")  +
  labs(x =  "timestep",
       y = "# of cumulative cells",
       title = "Sampled data output vs avg modelled output
       5 samples, not-ideal sampling")

rawCellSumNotIdeal <- ggplot() +
  geom_line(data = rawNotIdealDF_cCell, aes(x = timestep, y = cellNumSample, group = run, col = run), alpha = 0.25) +
  scale_color_viridis_c(option = "d") +
  geom_line(data = avgModelRun, aes(x = timestep, y = avgCellSum), color = "darkred")  +
  labs(x =  "timestep",
       y = "# of cells created per day",
       title = "Sampled data output vs avg modelled output
       5 samples, not-ideal sampling")



## Patchwork graphs

## Nesting output comparing different samples
rawNestingNearPerf + rawNestingRealistic + rawNestingNotIdeal


## Cumulative cell output comparing different samples
rawCCellNearPerf + rawCCellRealistic + rawCCellNotIdeal


## Cell Sum output comparing different samples
rawCellSumNearPerf + rawCellSumRealistic + rawCellSumNotIdeal
