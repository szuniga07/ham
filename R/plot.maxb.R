#' Plot of trend lines using the maximum/minimum intercept and slope to show the possible range in perfectly correlated data
#'
#' Plots a maxb class object. Produces a graph that places linear prediction lines based on
#' maximum and minimum beta coefficients, calculated along the range of observed x values from
#' the maxb object. According to Kruschke (2014), credible values of the slope and intercept
#' parameters tend to be strongly correlated. All regression lines must go through the midst of
#' the data and if the slope is steep, then the y intercept is low. But if the slope is not so steep,
#' then the y intercept is not so low (i.e., is higher). And if the slope is very low, the intercept is
#' intercept is very high. The credible slopes and intercepts trade off. The correlation of the credible
#' values of the slope and intercept is extremely strong. Therefore, this plot uses combinations of low
#' intercepts and high slopes with high intercepts and low slopes.
#'
#' @param x maxb object.
#' @param y not currently used, default is NULL.
#' @param xlab character vector name for x. Default is 'x'.
#' @param ylab character vector name for y. Default is 'y'.
#' @param main overall title for the plot, default is NULL.
#' @param col a 1 or 2 element character vector to specify the line color. Defaults is c("blue", "red").
#' @param lwd select the line width of the max, min, and regression trend lines. Default is 5.
#' @param add.trend logical TRUE or FALSE that indicates to add a simple linear regression
#' trend line of y ~ x to compare with the maximum and minimum trend lines. Default is FALSE.
#' @param add.legend single character element to add a legend by selecting the location as "bottomright", "bottom", "bottomleft", "left", "topleft", "top", "topright", "right", "center". Default is "top".
#' @param cex.legend The magnification to be used for the legend added into the plot relative to the current setting of 1. Default is 1.5.
#' @param digits a non-null value for digits specifies the minimum number of significant digits
#' to be printed in coefficient values. The default is 3. Non-integer values will be rounded down,
#' and only values greater than or equal to 1 and no greater than 22 are accepted.
#' @param ... additional arguments.
#'
#' @return a plot of predicted trend lines using the maximum and minimum intercepts and slopes.
#' By default, lists the minimum/maximum coefficients, regression coefficients from observed data,
#' and correlation between the observed x and y variables used in the maxb class object.
#'
#' @importFrom graphics plot
#' @export
#'
#' @seealso [maxb()] for the 'maxb' class object.
#'
#' @references
#' Kruschke, J. (2014). Doing Bayesian Data Analysis: A Tutorial with R, JAGS, and
#' Stan, Second Edition. New York: Academic Press. ISBN: 9780124058880
#'
#' @examples
#' # Hospital length of stay predicting patient satisfaction survey
#' # The plot helps leaders set realistic goals, 1 point is too high of a goal (see B1)
#' plot(maxb(survey ~ los, hosprog))
#'
#' # with additional options
#' plot(maxb(survey ~ los, hosprog), col=c("skyblue", "orange"), lwd=7,
#' add.trend=TRUE, add.legend="topleft", cex.legend=3)
#'

plot.maxb <- function(x, y=NULL, xlab = "x", ylab = "y", main= NULL, col=c("blue","red"), lwd=5,
                      add.trend=FALSE, add.legend= "top", cex.legend= 1.5, digits= 3, ...) {

  if (any(class(x) == "maxb") == FALSE) {stop("Error: Expecting maxb class object." )}

  if(!is.null(main)) {
    main <- main
  } else {
    main <- paste0("Max/Min B[0] + B[1] (R = ", round(x$correlation, 2), ")")
  }

  ## set ranges ##
  # Low intercept, high slope
  lh_Y <- x$minIntercept + x$maxBeta * (x$rangeX)
  # High intercept, low slope
  hl_Y <- x$maxIntercept + x$minBeta * (x$rangeX)

  plot(
    NA,
    xlim = x$rangeX,
    ylim = c(min(lh_Y, hl_Y), max(lh_Y, hl_Y)),
    xlab = xlab,
    ylab = ylab,
    main = main, cex.main=1.5, cex.axis=1.5, cex.lab=1.2,
    ...
  )

  # Get predicted Y based on high/low slopes and intercepts using existing X
  # Low intercept, high slope
  lh_Y <- x$minIntercept + x$maxBeta * (x$rangeX)

  # High intercept, low slope
  hl_Y <- x$maxIntercept + x$minBeta * (x$rangeX)

  # Draw Line 1: low intercept, high slope
  segments(
    x0 = x$rangeX[1], y0 = lh_Y[1],
    x1 = x$rangeX[2], y1 = lh_Y[2],
    col = head(col, 1),
    lwd = lwd
  )

  # Draw Line 2: high intercept, low slope
  segments(
    x0 = x$rangeX[1], y0 = hl_Y[1],
    x1 = x$rangeX[2], y1 = hl_Y[2],
    col = tail(col, 1),
    lwd = lwd
  )

  # Add regression line
  if(add.trend== TRUE) {
    abline(x$model, col = "black", lwd = lwd, lty=3)
    legend_label_names <- c(paste0("High B0 (", signif(x$maxIntercept, digits =digits),"), Low B1 (", signif(x$minBeta, digits =digits),")"),
                            paste0("Low B0 (", signif(x$minIntercept, digits =digits),"), High B1 (", signif(x$maxBeta, digits =digits),")"),
                            paste0("Regression (B0= ", signif(x$model[[1]][1], digits =digits), ", B1= ",
                                   signif(x$model[[1]][2], digits =digits),")"))
    legend(add.legend, legend = legend_label_names,
           col = c(tail(col, 1), head(col, 1), "black"), lwd = 4, lty = c(1,1,3), bty = "n" , cex=cex.legend)
  }
  if(add.trend== FALSE) {
    legend_label_names <- c(paste0("High B0 (", signif(x$maxIntercept, digits =digits),"), Low B1 (", signif(x$minBeta, digits =digits),")"),
                            paste0("Low B0 (", signif(x$minIntercept, digits =digits),"), High B1 (", signif(x$maxBeta, digits =digits),")"))
    legend(add.legend, legend = legend_label_names,
           col = c(tail(col, 1), head(col, 1)), lwd = 4, lty = 1, bty = "n" , cex=cex.legend)
  }

}

