# Sampling function for randomly selecting model runs for observations in the analysis
# Author: Alyssa Weber
# Date: 2026-12-16

# Function: sampling
# Description: randomly selects a given amount of model runs and their outputs and puts them into a new DF,
#       including filtering time steps for only the 8th year, when pop. numbers even out.
# Parameters:
#   resultsDF = the data frame of the nlrx results (100 model run pool) to sample from
#   nSamples = the number of samples (model runs) to be sampled
# Returns: A list containing two data frames. The first data frame is the data frame
#       containing the model run, time steps, and the three target outputs
#       (bees nesting per day, bees emerged per year, total cell sums per day). The second
#       data frame is the 100 model run pool of all 100 model runs.

sampling <- function(resultsDF, nSamples) {

  # Filtering only values from timesteps after 7th year (365 * 7 = 2555) for one
  # year, this is the first output dataframe
  outputsDF <- resultsDF |>
    filter(`[step]` > 2555, `[step]` <= 2920) |>
    rename(run = `[run number]`,
           timestep = `[step]`)|>
    select(timestep,
           run,
           bees.nesting.today,
           bees.emerged.yr,
           sum.cells.today)

  # Empty vectors for data storage
  nestingSampleVect <- c()
  emergedSampleVect <- c()
  cellNumSampleVect <- c()
  modelRun <- c()


  if (nSamples > max(outputsDF$run)) {
    stop("Number of samples argument is larger than the amount of total model runs")
  }


  # Getting indices of group of samples (model runs aka sampling sites)
  index <- sample(x = length(unique(outputsDF$run)),
                  size = nSamples,
                  replace = FALSE) #replace is false so no repeats


  for (d in unique(outputsDF$timestep)) {

    # making data frame consisting of only the data from 1 timestep out of all model     runs
    samplingDaydf <- outputsDF |>
      filter(timestep == d) |> arrange(run)

    # Sampling from the df of data per timestep to add it into vectors
    # will look like timestep1 (run1, run2, run3,...), timestep2 (run1, run2, run3)     etc.
    for (s in index) {

      nestingSampleVect <- c(nestingSampleVect, samplingDaydf |>
                               filter(run == s) |>
                               pull(bees.nesting.today))

      emergedSampleVect <- c(emergedSampleVect, samplingDaydf|>
                               filter(run == s) |>
                               pull(bees.emerged.yr))

      cellNumSampleVect <- c(cellNumSampleVect, samplingDaydf|>
                               filter(run == s) |>
                               pull(sum.cells.today))

      modelRun <- c(modelRun, s)
    }
  }

  # Creating second output dataframe
  # rep() - 2556, 2556, 2556, 2556, etc
  sampledDF <- data.frame(timestep = c(rep(2556:2920, each = nSamples)),
                          run = modelRun,
                          nestingSample = nestingSampleVect,
                          emergedSample = emergedSampleVect,
                          cellNumSample = cellNumSampleVect
  )

  return(list(sampled = sampledDF,
              allOutputs = outputsDF))
}


# Function: sampling_cCell
# Description: randomly selects a given amount of model runs and their outputs and puts
#   target output values into a new DF, including filtering time steps for only the 8th
#   year, when pop. numbers even out.
# Parameters:
#   resultsDF = the data frame of the nlrx results (100 model run pool) to sample from
#   nSamples = the number of samples (model runs) to be sampled
# Returns: A list containing two data frames. The first data frame is the data frame
#       containing the model run, time steps, and the three target outputs
#       (bees nesting per day, total cells produced, total cell sums per day). The second
#       data frame is the 100 model run pool of all 100 model runs.

sampling_cCell <- function(resultsDF, nSamples) {

  # Filtering only values from timesteps after 7th year (365 * 7 = 2555) for one
  # year, this is the first output dataframe
  outputsDF <- resultsDF |>
    filter(`[step]` > 2555, `[step]` <= 2920) |>
    rename(run = `[run number]`,
           timestep = `[step]`)|>
    select(timestep,
           run,
           bees.nesting.today,
           sum.cells,
           sum.cells.today)

  # Empty vectors for data storage
  nestingSampleVect <- c()
  cCellSampleVect <- c()
  cellNumSampleVect <- c()
  modelRun <- c()


  if (nSamples > max(outputsDF$run)) {
    stop("Number of samples argument is larger than the amount of total model runs")
  }


  # Getting indices of group of samples (model runs aka sampling sites)
  index <- sample(x = length(unique(outputsDF$run)),
                  size = nSamples,
                  replace = FALSE) #replace is false so no repeats


  for (d in unique(outputsDF$timestep)) {

    # making data frame consisting of only the data from 1 timestep out of all model     runs
    samplingDaydf <- outputsDF |>
      filter(timestep == d) |> arrange(run)

    # Sampling from the df of data per timestep to add it into vectors
    # will look like timestep1 (run1, run2, run3,...), timestep2 (run1, run2, run3)     etc.
    for (s in index) {

      nestingSampleVect <- c(nestingSampleVect, samplingDaydf |>
                               filter(run == s) |>
                               pull(bees.nesting.today))

      cCellSampleVect <- c(cCellSampleVect, samplingDaydf|>
                               filter(run == s) |>
                               pull(sum.cells))

      cellNumSampleVect <- c(cellNumSampleVect, samplingDaydf|>
                               filter(run == s) |>
                               pull(sum.cells.today))

      modelRun <- c(modelRun, s)
    }
  }

  # Creating second output dataframe
  # rep() - 2556, 2556, 2556, 2556, etc
  sampledDF <- data.frame(timestep = c(rep(2556:2920, each = nSamples)),
                          run = modelRun,
                          nestingSample = nestingSampleVect,
                          cCellSample = cCellSampleVect,
                          cellNumSample = cellNumSampleVect
  )

  return(list(sampled = sampledDF,
              allOutputs = outputsDF))
}
