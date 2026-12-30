#' Calculates rates needed to reach a desired target over a selected time period.
#'
#' Set a target that represents a desired average level of achievement and the time period needed to achieve it
#' (e.g., average infection rate after 12 months) to calculate the projected path. This represents cumulative values
#' (e.g., "rolling 12 months"). Allows one to update the projections with current data and to determine the
#' average needed for each of the remaining periods to achieve the ultimate target.
#'
#' @param x a single element numeric vector that is the target level.
#' @param y a single element numeric vector that is the baseline level.
#' @param z a multiple element numeric vector that is the current or most recent data to be included in the calculations of the Adjusted projections.
#' @param time a single element numeric vector for the duration of periods for the time to reach the target (e.g., 12 = 12 months).
#'
#' @return a list object with the 'Projected' values that represents the average we need to meet an equally spaced incremental
#' increase to the target. 'Adjusted' values that allows us to update the Projected values with current data and a future mean needed
#' to stay on track to meet the target. If we are under-performing, the future mean needed gives us a target to at least meet each of
#' the remaining periods to reach the target. Each Adjusted value represents the future mean if we attain the "future mean needed" in
#' subsequent periods.
#' @export
#'
#' @seealso [plot.target()] for a plot of the 'target' class object.
#'
#' @examples
#' # Projected targets to achieve a clinic's 100 flu vaccinations in 12 months
#' fluGoalFuture <- target(x = 100, y = 50, z = NULL, time = 12)
#' # shows our average value needed each month to meet a straight line target
#' print(fluGoalFuture$Projected)
#'
#' # Projected targets to achieve goal after 3 months, how do we catch up?
#' fluGoalCurrent <- target(x = 100, y = 50, z = c(51, 52, 53), time = 12)
#' # after 3 months, we are under-performing but if we achieve 116 flu vaccinations
#' # per month, we can hit the target of an average of 100 vaccinations. The 'Adjusted'
#' # data shows our year-to-date average gradually increasing to 100.
#' print(fluGoalCurrent[c("Projected", "Adjusted")])
#'
#' # Projected targets to achieve reduced SSIs to a monthly average of 10.
#' # This time we want to hit a lower target value.
#' fluGoalSSI <- target(x = 10, y = 40, z = c(41, 40, 38), time = 12)
#' print(fluGoalSSI$Projected)
#'

target <- function(x, y, z = NULL, time) {
  if (missing(time) || is.null(time)) {
    stop("Error: Expecting a value for 'time'.")
  }

  y2 <- x
  baseline <- y
  x2 <- time
  has_z <- !is.null(z) && length(z) > 0

  # Handle cases where z is provided vs. empty (only baseline exists)
  if (has_z) {
    x1 <- length(z)
    y1 <- z[x1]
  } else {
    x1 <- 0
    y1 <- baseline
    z <- numeric(0)
  }

  # How many months left to hit target
  time_needed <- x2 - x1
  if (time_needed <= 0) {
    stop("Error: 'time' must be greater than the length of 'z'.")
  }

  # Projected path from baseline (month 0) to target (month = time)
  Projected <- seq(from = baseline, to = y2, length.out = x2 + 1)

  # Calculate Adjusted path only if z is provided
  if (has_z) {
    total_cumul <- y2 * x2
    future_mean_target <- (total_cumul - (y1 * x1)) / time_needed
    all_months <- c(rep(y1, x1), rep(future_mean_target, time_needed))
    cmdf <- cumsum(all_months) / seq_along(all_months)
    Adjusted <- c(baseline, z, tail(cmdf, time_needed))
  } else {
    Adjusted <- NULL
    future_mean_target <- NULL
  }

  target_list <- list(
    Adjusted = Adjusted,
    Projected = Projected
  )

  class(target_list) <- c("target","ham", "list")

  # Store metadata attributes for fncTgtIncPlot()
  attr(target_list, "target") <- list(
    x1 = x1,
    x2 = x2,
    has_z = has_z,
    is_decreasing = y2 < baseline,
    future_mean_target = future_mean_target
  )

  return(target_list)
}

