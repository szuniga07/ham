#' Maximum and minimum beta coefficients we would expect from a simple linear regression when both variables are perfectly correlated.
#'
#' Calculates the equivalent of a simple linear regression's intercept and slope that we would expect from perfectly correlated numerical data
#' (positively or negatively) when there is one predictor and one outcome variable (using listwise deletion). The purpose is to help decision-makers
#' understand what is the extent of change in an outcome we could possibly expect given the current data. This will help manage expectations, for example, the realistic
#' amount of expected health outcome change over time (i.e., the ceiling and floor). Produces slope coefficient values that are furthest from 0 (negative or positive) because a slope
#' of 0 indicates 'minimal' or no effect while the minimum effect represents the value when there is a perfect negative correlation. This may also help
#' with Bayesian estimation when calculating the ranges of distributions for intercept and slope parameters.
#'
#' @param formula a formula object (e.g., y ~ x).
#' @param data a data.frame in which to interpret the variables named in the formula.
#'
#' @return a list object with the minimum intercept and slope coefficients and the maximum intercept and slope coefficients.
#' Includes the Pearson correlation (use= 'complete.obs'), simple linear regression model, and ranges of x and y for graphing purposes. The intercept's
#' minimum and maximum values are equally spaced around the outcome's mean. The slope coefficients are mirrored values,
#' absolute values of both are identical. The intercepts = mean(y) +/- (sd(y) / sd(x)) \* mean(x). The slopes = sd(y) / sd(x) \* +/-1.
#' @export
#'
#' @seealso [plot.maxb()] for graphing.
#'
#' @references
#' Kruschke, J. (2014). Doing Bayesian Data Analysis: A Tutorial with R, JAGS, and
#' Stan, Second Edition. New York: Academic Press. ISBN: 9780124058880
#'
#' @examples
#' # Hospital length of stay predicting patient satisfaction survey
#' # Executives believe lower los can increase survey scores by 1 point. Is that possible?
#' # A strong correlation of -0.83, maxb() and lm() should be close
#' cor(x= hosprog$los, y= hosprog$survey)
#' # intercept and slope are within maxb() ranges
#' lm(survey ~ los, hosprog)
#' # Results help leaders set realistic goals, 1 point is much too high of a goal
#' print(maxb(survey ~ los, hosprog)[c("minBeta", "maxBeta")])
#'
#' @importFrom stats sd cor
#'

maxb <- function(formula, data) {
  #Get formula variables
  xyvar <- all.vars(formula)
  yvar <- xyvar[1]
  xvar <- xyvar[-1]
  #Get data
  x <- data[, xvar]
  y <- data[, yvar]

  if (!is.numeric(x) || !is.numeric(y)) {
    stop("Error: Both 'x' and 'y' must be numeric class data.")
  }
  #Get complete cases from missing data
  xy_cases <- complete.cases(cbind(x, y))
  x <- x[xy_cases]
  y <- y[xy_cases]

  #Intercepts
  maxIntercept <- mean(y, na.rm=TRUE) + (sd(y, na.rm=TRUE) / sd(x, na.rm=TRUE)) * mean(x, na.rm=TRUE)
  # Minimum possible intercept
  minIntercept <- mean(y, na.rm=TRUE) - (sd(y, na.rm=TRUE) / sd(x, na.rm=TRUE)) * mean(x, na.rm=TRUE)

  ## Slopes ##
  maxBeta <- abs(sd(y, na.rm=T)/ sd(x, na.rm=T))
  minBeta <- maxBeta * -1

  maxb_list <- list(
    minIntercept = minIntercept,
    maxIntercept = maxIntercept,
    minBeta = minBeta,
    maxBeta = maxBeta,
    rangeX= range(x, na.rm = TRUE),
    rangeY= range(y, na.rm = TRUE),
    correlation= cor(x, y, use = "complete.obs"),
    model= lm(y ~ x)
  )
  # Assign classes
  class(maxb_list) <- c("maxb","ham", "list")
  return(maxb_list)
}


