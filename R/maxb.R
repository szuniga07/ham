#' Maximum and minimum beta coefficients we would expect from a simple linear regression when both variables are perfectly correlated.
#'
#' Calculates the intercept and regression slope we would expect from perfectly correlated data (positively or negatively) when
#' there is one predictor and one outcome variable. The purpose is to help decision-makers understand what is the total amount
#' of change in an outcome we can possibly expect. This will help manage reasonable expectations, for example, the amount of
#' expected health outcome change over time. Produces slope coefficient values that are furthest from 0 (negative or positive)
#' because a slope of 0 indicates no effect. This may also help with Bayesian estimation when calculating the ranges of distributions
#' for intercept and slope parameters.
#'
#' @param x multiple element numeric vector that represents the predictor variable (or independent variable or explanatory variable).
#' @param y multiple element numeric vector that represents the outcome variable (or dependent variable or response variable).
#'
#' @return a list object with the minimum intercept and slope coefficients and the maximum intercept and slope coefficients.
#' The intercept values are equally spaced around the outcome's mean. The slope coefficients are mirrored values, absolute values of both are identical.
#' @export
#'
#' @seealso [assess()]
#'
#' @references
#' Kruschke, J. (2014). Doing Bayesian Data Analysis: A Tutorial with R, JAGS, and
#' Stan, Second Edition. New York: Academic Press. ISBN: 9780124058880
#'
#' @examples
#' # Hospital length of stay predicting patient satisfaction survey
#' # Executives believe lower los can increase survey scores by 1 point. Is that possible?
#' print(maxb(x= hosprog$los, y= hosprog$survey)) # This helps execs set realistic goals
#'
#' @importFrom stats sd
#'

maxb <- function(x, y) {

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
    maxBeta = maxBeta
  )
  # Assign classes
  class(maxb_list) <- c("maxb","ham", "list")
  return(maxb_list)
}


