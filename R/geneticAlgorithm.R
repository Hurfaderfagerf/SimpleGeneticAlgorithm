
#' Basic Genetic Algorithm
#' @importFrom stats rnorm runif
#' @importFrom utils head
#'
#' @param objective = F(x)
#' @param min = minimum value for generated parameters. Default -10
#' @param max = maximum value for generated parameters. Default 10
#' @param maxPoints = maximum amount of points at any given time. Default 50
#' @param maxReps = maximum amount of repetitions. Default 1000
#' @param useThreshold = Provide a number for threshold to be used. Threshold is based off of  Default:
#' @param noGrowth = Program will end if no growth is reached within this many repetitions. Default 50
#' @param mutation = What random change should be added to every point. Possible values: Uniform, Guassian, Adaptive  Default uniform
#' @param mutRange = sd/range, Default .5
#' @param mutRate = Chance that a point which is not an elite gets mutated. Default: 0.25
#' @param eliteCount = How many of the best points are brought over to the next generation. Default: 5
#' @param tournamentSampleSize = How big should the tournament sample size be. Default: 2
#' @param swapRate = Chance that two points gets their parameters swapped. Default: .7
#' @param iterationReturn = If true then the return vector would have the last iteration as the last column.
#' @returns A [1,parameters + 1] matrix, where the last value is the minimum F(x) found. Parameters are order as given in F(x). IE: function(x1,x2). Returned value will be [x1,x2,f(x)].
#' @export
#' @example man/examples/geneticAlgorithm_ex.R

geneticAlgorithm <- function(objective, min = -10, max = 10,  maxPoints = 50,maxReps = 100, noGrowth = 50, useThreshold = FALSE, mutation = "uniform", mutRange = .5,mutRate = .1, eliteCount = 4, tournamentSampleSize = 2, swapRate = .7,iterationReturn = FALSE  ) {
  generatePoints <- function(parameters = 1, n = maxPoints, min = -5, max = 5, seed = NULL) {
    result <- matrix(runif(n*parameters, min = min, max = max), n, parameters)
  }
  evaluate_df <- function(df, func, result_col = "result") {
    df <- cbind(df, result = apply(df, 1, func))
    return(df)
  }
  selectionTournament <- function(df, up = 1, down = 1,points,best,values) {
    leng = nrow(df)
    result <- best
    if(maxPoints > eliteCount) {
      result <- rbind(result,df[1:eliteCount-1,])
      leng <- leng - (eliteCount)}
    for (i in 1:(leng)) {
      sample <- df[sample(nrow(df),tournamentSampleSize), ]
      sample <- sample[order(sample[, ncol(sample)]), ]
      sample <- head(sample, floor(nrow(sample)/tournamentSampleSize))
      result <- rbind(result,sample)
    }
    result <- result[, -ncol(result), drop = FALSE]
    return(result)
  }
  swapCrossover <- function(mat,best, values,maxPoints) {
    df <- mat
    start <- 2
    if(maxPoints > eliteCount)
    { start <- eliteCount
    result <- df[1:eliteCount,]
    df <- df[-(1:eliteCount), , drop = FALSE]}
    else { result  <- matrix(nrow = 0, ncol = values)}

    for(i in 1:nrow(df)) {
      if(nrow(df)<=1) { #Edge case where matrix ends up with less than 2 points
        if(nrow(result)< maxPoints & nrow(df) != 0) { #Edge case where matrix has 1 point
          rbind(result,df)
        }
        break
      }
      row <- sample(1:nrow(df),2)
      sample <- df[row, ,drop = FALSE]
      df <- df[-row, , drop = FALSE]
      if(runif(1,0,1) < swapRate) {
        cols <- sample(1:values,sample(1:(ceiling(values)),1), replace=F)
        mat[, cols] <- rep(colMeans(mat[, cols, drop = FALSE]), each = nrow(mat))

        }
      result <- rbind(result,sample)
    }
    return(result)
  }
  uniformMutation <- function(result,range,min,max, values, mutRate) {
    leng = nrow(result)
    start <- 2
    if(maxPoints > eliteCount)
    { start <- eliteCount}
    for(i in start:leng) {
      if(runif(1,0,1) < mutRate) {
        result[i,] = result[i,] + matrix(runif(values,-range/2,range/2),1,values)
      }
    }

    result[which(result<min)] = min
    result[which(result>max)] = max
    return(result)
  }
  guassianMutation <- function(result,range,min,max,values, mutRate) {
    leng = nrow(result)
    start <- 2
    if(maxPoints > eliteCount)
    { start <- eliteCount}
    for(i in start:leng) {
      if(runif(1,0,1) < mutRate) {
        result[i,] = result[i,] + matrix(rnorm(values,mean = 0, range/2),1,values)
      }
    }

    result[which(result<min)] = min
    result[which(result>max)] = max
    return(result)
  }

  adaptiveMutation <- function(result,range,min,max,values,nogrow, i, maxgrowth, mutRate) {
    leng = nrow(result)

    evaluation = range * (nogrow^2/i*2)
    start <- 2
    if(maxPoints > eliteCount)
    { start <- eliteCount}
    for(i in start:leng) {
      if(runif(1,0,1) < mutRate) {
        result[i,] = result[i,] + matrix(runif(values,-evaluation/2,evaluation/2),1,values)
      }
    }
    result[which(result<min)] = min
    result[which(result>max)] = max
    return(result)
  }
  #error handling
  if(!is.function(objective)) stop('Did not provide valid function')
  parameters <- length(formals(objective))
  if(is.character(maxReps)) {stop('Not a number for max reptitions')}
  if(maxReps < 1) stop('0 or less Reptitions')
  maxReps = ceiling(maxReps)
  if(is.character(maxPoints)) {stop('Not a number for max points')}
  if(maxPoints < 1) stop('0 or less max Points')
  maxPoints = ceiling(maxPoints)
  if(is.character(noGrowth)) stop('Bad value for  Growth')
  if(noGrowth < 1) stop('0 or less Growth')
  noGrowth = ceiling(noGrowth)
  if(is.character(min)) stop('Not a number for  min')
  if(is.character(max)) stop('Not a number for max')
  if(min > max) stop('min greater than max')
  if(!is.logical(iterationReturn)) stop('iterationReturn is not TRUE or FALSE')
  if((tolower(mutation) != "uniform" ) && ( tolower(mutation) != "guassian") && (tolower(mutation) != "adaptive")) stop('Please select uniform, guassian, or adaptive for mutation and put into quotes.')
  if(is.character(mutRange)) stop('Not a number for mutation range.')
  if(is.character(mutRate)) stop('Not a number for mutation rate.')
  if(is.character(eliteCount)) stop('Not a number for elite count.')
  if(is.character(tournamentSampleSize)) stop('Not a number for tournament sample size.')
  if(is.character(swapRate)) stop('Not a number for swap rate.')
  if(tournamentSampleSize < 1) stop('Tournament Sample Size less than 1')
  if(eliteCount < 0) stop('Elite count out of bounds')




  #Generate points
  a <- generatePoints(parameters)
  n <- 0
  for(i in 1:maxReps) { #loop
    iteration = i



    a <- cbind(a, result = apply(a, 1, function(r) do.call(objective, as.list(r))))
    a <- a[order(a[, ncol(a)]), ] #Order them from best to worst

    #Best finding
    if (i == 1) { #First run set best
      best <- a[1, , drop = FALSE]
    }

    if (best[1,ncol(best)] > a[1,parameters+1]){ #Replace best
      best <- a[1, , drop = FALSE]
      n <- 0
    } else { #Keep and increase iterations since last new best
      n <- n+1
    }
    if(n >= noGrowth) { #End if best is met
      break
    } else if(useThreshold != FALSE) {
      if(useThreshold > best[1,ncol(best)] )
      { break }
    }

    b <- selectionTournament(a,1,1,maxPoints,best,parameters) #Select
    b <- swapCrossover(b,best,parameters,maxPoints) #Crossover

    if(tolower(mutation) == "uniform") { #mutate
      a <- uniformMutation(b, mutRange, min, max, parameters,mutRate)
    } else if (tolower(mutation)  == "guassian") {
      a <- guassianMutation(b, mutRange, min, max, parameters,mutRate)
    }
    else {
      a <- adaptiveMutation(b, mutRange, min, max, parameters, n, i, noGrowth,mutRate)
    }
  }
  if(iterationReturn == FALSE) { #End
    return(unname(best))
  }
  else {
    return(cbind(unname(best),iteration))
  }
}
