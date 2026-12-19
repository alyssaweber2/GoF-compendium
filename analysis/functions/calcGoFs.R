# Functions related to calculating all GoFs in this analysis
# Author: Alyssa Weber
# Date: 2026-12-16

# Function: calcNRMSE
# Description: calculates the NRMSE using the sampled data and the predicted data
# Parameters:
#   predictedCol = the column of the target data in the predicted DF, must be in string format
#   observedCol = the column of the target data in the sampled DF, must be in string format
#   predictedDF = the data frame containing the generated predicted data
#   observedDF = the data frame containing the generated observed/sampled data
# Returns: A data frame containing the calculated NRMSE per sampled model run

calcNRMSE <- function(predictedCol, observedCol, predictedDF, observedDF) {



  # Setting all necessary objects and vectors for calculation

  # Mean value of all model runs per timestep
  predVect <- predictedDF |> summarize(
    avg = mean(!!sym(predictedCol)), .by = timestep) |>
    arrange(timestep) |>
    pull(avg) # Model output (representing pop)

  # Taking observed DF and sorting it in prep for calculations
  obsDF <- observedDF |> group_by(run) |> arrange(timestep, run)  # Sampled model outputs (representing sample)


  # Number of observations per run, since GoF is calculated per run (per sample)
  numObs <- obsDF |> filter(run == unique(obsDF$run)[1]) |> nrow()

  # Checking size and resizing predVect to match that of obsVect, if necessary
  if(numObs != length(predVect)) {

    # Figuring out how often sampling is done in terms of time steps (every x days)
    sampleEvery <- unique(observedDF$timestep)[2] -
      unique(observedDF$timestep)[1]

    # Temporary predVect object
    predVectTemp = c()

    # For every timestep in the observed model output, ensure it matches that
    # of the observed model output, and then add the predVect equivalent value
    # which is (predictedDF timestep - (365 * 7)), given the model is recorded
    # after year 7
    for(ts in unique(observedDF$timestep)) {
      predVectTemp <- c(predVectTemp, predVect[ts - (365 * 7)])
    }

    # Assigning temp predVect to real predVect
    predVect <- predVectTemp
  }


  nrmse <- c()
  runs <- c()

  # Obtaining nrmse per model run
  for (r in sort(unique(obsDF$run))) {
    # Observed target output values
    obsVect <- obsDF |> filter(run == r) |> pull(observedCol)

    meanObs <- mean(obsVect)

    # Checking if predVect and obsVect lengths match (they should), then
    # attaining difference of prediction and observed squared
    if (length(predVect) == length(obsVect)) {
      predObsDiffSq <- (predVect - obsVect)^2
    } else {
      stop("Vectors are not the same length, and cannot be guaranteed to subtract properly")
    }

    # If the mean is 0, then unusuable value will be returned, so return NA instead for that model run
    if (meanObs == 0) {
      warning("Mean of observed values is 0 for run ", r, ". Returning NA.")
      result <- NA_real_
    } else {
      result <- sqrt(sum(predObsDiffSq) / numObs) / meanObs
    }

    # Adding the nrmse results and model runs into vectors
    nrmse <- c(nrmse, result)
    runs <- c(runs, r)

  }

  # Creating end nrmse DF
  nrmseDF <- data.frame(run = runs,
                        nrmse = nrmse)

  return(nrmseDF)

}

# Function: calcNMAE
# Description: calculates the NMAE using the sampled data and the predicted data
# Parameters:
#   predictedCol = the column of the target data in the predicted DF, must be in string format
#   observedCol = the column of the target data in the sampled DF, must be in string format
#   predictedDF = the data frame containing the generated predicted data
#   observedDF = the data frame containing the generated observed/sampled data
# Returns: A data frame containing the calculated NMAE per sampled model run

calcNMAE <- function(predictedCol, observedCol, predictedDF, observedDF) {


  # Setting all necessary objects and vectors for calculation

  #Mean value of all model runs per timestep
  predVect <- predictedDF |> summarize(
    avg = mean(!!sym(predictedCol)), .by = timestep) |>
    arrange(timestep) |>
    pull(avg) # Model output (representing pop)


  obsDF <- observedDF |> group_by(run) |> arrange(timestep, run)  # Sampled model outputs (representing sample)


  #Getting number of observations per run, because comparisons is done per run (per sample)
  numObs <- obsDF |> filter(run == unique(obsDF$run)[1]) |> nrow()


  # Checking size and resizing predVect to match that of obsVect, if necessary
  if(numObs != length(predVect)) {

    # Figuring out how often sampling is done in terms of time steps (every x days)
    sampleEvery <- unique(observedDF$timestep)[2] -
      unique(observedDF$timestep)[1]

    # temporary predVect object
    predVectTemp = c()

    # For every timestep in the observed model output, ensure it matches that
    # of the observed model output, and then add the predVect equivalent value
    # which is (predictedDF timestep - (365 * 7)), given the model is recorded
    # after year 7
    for(ts in unique(observedDF$timestep)) {
      predVectTemp <- c(predVectTemp, predVect[ts - (365 * 7)])
    }

    # vectorCounter <- 0
    # for(ts in unique(predictedDF$timestep)) {
    #   vectorCounter <- vectorCounter + 1
    #   if(ts %% sampleEvery == 0) {
    #     predVectTemp <- c(predVectTemp, predVect[vectorCounter])
    #   }
    # }

    # assigning predVect with tempPredVect object
    predVect <- predVectTemp
  }

  nmae <- c()
  runs <- c()

  # Obtaining nmae per model run
  for (r in sort(unique(obsDF$run))) {

    obsVect <- obsDF |> filter(run == r) |> pull(observedCol)

    meanObs <- mean(obsVect)

    # Checking if predVect and obsVect lengths match (they should), then
    # attaining the absolute value of the difference of prediction and observed values
    if (length(predVect) == length(obsVect)) {
      predObsDiffAbs <- abs(predVect - obsVect)
    } else {
      stop("Vectors are not the same length, and cannot be guaranteed to subtract properly")
    }

    # If the mean is 0, then unusuable value will be returned, so return NA instead for that model run
    if (meanObs == 0) {
      warning("Mean of observed values is 0 for run ", r, ". Returning NA.")
      result <- NA_real_
    } else {
      result <- (sum(predObsDiffAbs) / numObs) / meanObs
    }

    # Adding nmae and model run number into vector per loop
    nmae <- c(nmae, result)
    runs <- c(runs, r)

  }

  nmaeDF <- data.frame(run = runs,
                       nmae = nmae)

  return(nmaeDF)

}

# Function: calcME
# Description: calculates the ME using the sampled data and the predicted data
# Parameters:
#   predictedCol = the column of the target data in the predicted DF, must be in string format
#   observedCol = the column of the target data in the sampled DF, must be in string format
#   predictedDF = the data frame containing the generated predicted data
#   observedDF = the data frame containing the generated observed/sampled data
# Returns: A data frame containing the calculated ME per sampled model run

calcME <- function(predictedCol, observedCol, predictedDF, observedDF) {

  #Mean value of all model runs per timestep
  predVect <- predictedDF |> summarize(
    avg = mean(!!sym(predictedCol)), .by = timestep) |>
    arrange(timestep) |>
    pull(avg) # Model output (representing pop)

  # Sampled model outputs (representing sample)
  obsDF <- observedDF |> group_by(run) |> arrange(timestep, run)


  #Getting number of observations per run, because comparison is done per run (per sample)
  numObs <- obsDF |> filter(run == unique(obsDF$run)[1]) |> nrow()

  # Checking size and resizing predVect to match that of obsVect, if necessary
  if(numObs != length(predVect)) {

    # Figuring out how often sampling is done in terms of time steps (every x days)
    sampleEvery <- unique(observedDF$timestep)[2] -
      unique(observedDF$timestep)[1]

    # downgrading the model output df to match the size of the sampled df
    predVectTemp = c()

    # For every timestep in the observed model output, ensure it matches that
    # of the observed model output, and then add the predVect equivalent value
    # which is (predictedDF timestep - (365 * 7)), given the model is recorded
    # after year 7
    for(ts in unique(observedDF$timestep)) {
      predVectTemp <- c(predVectTemp, predVect[ts - (365 * 7)])
    }

    # vectorCounter <- 0
    #
    # for(ts in unique(predictedDF$timestep)) {
    #   vectorCounter <- vectorCounter + 1
    #   if(ts %% sampleEvery == 0) {
    #     predVectTemp <- c(predVectTemp, predVect[vectorCounter])
    #   }
    # }

    # predVect replaced by temporary predVect object
    predVect <- predVectTemp
  }

  me <- c()
  runs <- c()

  # Obtaining me per model run
  for (r in sort(unique(obsDF$run))) {

    obsVect <- obsDF |> filter(run == r) |> pull(observedCol)

    meanObs <- mean(obsVect)

    # Checking if predVect and obsVect lengths match (they should), then
    # attaining difference of prediction and observed squared and the
    # difference of the observed and the mean obersved value squared
    if (length(predVect) == length(obsVect)) {

      ObsPredDiffSq <- (obsVect  - predVect)^2
      ObsMeanDiffSq <- (obsVect - meanObs)^2

    } else {
      stop("Vectors are not the same length, and cannot be guaranteed to subtract properly")
    }


    # If the mean is 0, then unusuable value will be returned, so return NA instead for that model run
    if (meanObs == 0) {
      warning("Mean of observed values is 0 for run ", r, ". Returning NA.")
      result <- NA_real_
    } else {
      result <- 1 - ((sum(ObsPredDiffSq)) / (sum(ObsMeanDiffSq)))
    }

    # Adding me value and model run per loop
    me <- c(me, result)
    runs <- c(runs, r)

  }

  meDF <- data.frame(run = runs,
                     me = me)

  return(meDF)
}



# Function: calcRSR
# Description: calculates the RSR using the sampled data and the predicted data
# Parameters:
#   predictedCol = the column of the target data in the predicted DF, must be in string format
#   observedCol = the column of the target data in the sampled DF, must be in string format
#   predictedDF = the data frame containing the generated predicted data
#   observedDF = the data frame containing the generated observed/sampled data
# Returns: A data frame containing the calculated RSR per sampled model run


calcRSR <- function(predictedCol, observedCol, predictedDF, observedDF) {

  #Mean value of all model runs per timestep
  predVect <- predictedDF |> summarize(
    avg = mean(!!sym(predictedCol)), .by = timestep) |>
    arrange(timestep) |>
    pull(avg) # Model output (representing pop)

   # Sampled model outputs (representing sample)
  obsDF <- observedDF |> group_by(run) |> arrange(timestep, run)


  #Getting number of observations per run, because comparison is done per run (per sample)
  numObs <- obsDF |> filter(run == unique(obsDF$run)[1]) |> nrow()

  # Checking and resizing predVect to match that of obsVect
  if(numObs != length(predVect)) {

    # Figuring out how often sampling is done in terms of time steps (every x days)
    sampleEvery <- unique(observedDF$timestep)[2] -
      unique(observedDF$timestep)[1]

    # temporary predVect object for calculations
    predVectTemp = c()

    # For every timestep in the observed model output, ensure it matches that
    # of the observed model output, and then add the predVect equivalent value
    # which is (predictedDF timestep - (365 * 7)), given the model is recorded
    # after year 7
    for(ts in unique(observedDF$timestep)) {
      predVectTemp <- c(predVectTemp, predVect[ts - (365 * 7)])
    }

    # vectorCounter <- 0
    #
    # for(ts in unique(predictedDF$timestep)) {
    #   vectorCounter <- vectorCounter + 1
    #   if(ts %% sampleEvery == 0) {
    #     predVectTemp <- c(predVectTemp, predVect[vectorCounter])
    #   }
    # }

    # replacing predVect with temporary predVect oi=bject
    predVect <- predVectTemp
  }

  rsr <- c()
  runs <- c()

  # Obtaining me per model run
  for (r in sort(unique(obsDF$run))) {

    obsVect <- obsDF |> filter(run == r) |> pull(observedCol)

    meanObs <- mean(obsVect)

    # Checking if predVect and obsVect lengths match (they should), then
    # attaining difference of prediction and observed squared and the
    # difference of the observed and the mean observed value squared
    if (length(predVect) == length(obsVect)) {

      ObsPredDiffSq <- (obsVect  - predVect)^2
      ObsMeanDiffSq <- (obsVect - meanObs)^2

    } else {
      stop("Vectors are not the same length, and cannot be guaranteed to subtract properly")
    }


    # If the mean is 0, then unusuable value will be returned, so return NA instead for that model run
    if (meanObs == 0) {
      warning("Mean of observed values is 0 for run ", r, ". Returning NA.")
      result <- NA_real_
    } else {
      result <- sqrt(sum(ObsPredDiffSq) / sum(ObsMeanDiffSq))
    }

    # Adding rsr value per model run for each loop into vectors
    rsr <- c(rsr, result)
    runs <- c(runs, r)

  }

  rsrDF <- data.frame(run = runs,
                      rsr = rsr)

  return(rsrDF)

}


# Function: calcAllGoF
# Description: calculates the all GoFs in this study and organizes them into a DF
# Parameters:
#   predictedCol = the column of the target data in the predicted DF, must be in string format
#   observedCol = the column of the target data in the sampled DF, must be in string format
#   predictedDF = the data frame containing the generated predicted data
#   observedDF = the data frame containing the generated observed/sampled data
# Returns: A data frame containing the calculated NMRSE, NMAE, ME, and RSR per model run

calcAllGoF <- function(observedDF, observedCol, predictedDF, predictedCol) {

  nrmse <- calcNRMSE(observedDF = observedDF,
                     observedCol = observedCol,
                     predictedDF = predictedDF,
                     predictedCol = predictedCol)

  nmae <- calcNMAE(observedDF = observedDF,
                   observedCol = observedCol,
                   predictedDF = predictedDF,
                   predictedCol = predictedCol)

  me <- calcME(observedDF = observedDF,
               observedCol = observedCol,
               predictedDF = predictedDF,
               predictedCol = predictedCol)

  rsr <- calcRSR(observedDF = observedDF,
                 observedCol = observedCol,
                 predictedDF = predictedDF,
                 predictedCol = predictedCol)

  DF <- nrmse |> full_join(nmae, by = join_by(run)) |>
    full_join(me, by = join_by(run)) |> full_join(rsr, by = join_by(run))

}



