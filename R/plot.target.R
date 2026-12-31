#' Graph projected and adjusted achievement over time from the target class object
#'
#' @param x target object.
#' @param y not currently used. Default is NULL.
#' @param xlab a vector label for the x-axis.
#' @param ylab a vector label for the y-axis.
#' @param main the main title of the plot.
#' @param col a 1 or 2 element character vector to specify the line color. Defaults to, if nothing selected, c("blue", "red").
#' @param lwd select the line width. Default is 5.
#' @param label a vector of unique character or numeric values that makes up x-axis values to replace the current values.
#' Must have equal lengths for unique x.axis values and replaced values (i.e., nrow(x)). Default is NULL.
#' @param cex A numerical value giving the amount by which plotting text and symbols should be magnified relative to the default of 1.
#' @param cex.axis The magnification to be used for axis annotation relative to the current setting of cex. Default is 1.
#' @param cex.lab The magnification to be used for x and y label relative to the current setting of cex. Default is 1.
#' @param cex.legend The magnification to be used for the legend added into the plot relative to the current setting of 1. Default is 1.5.
#' @param cex.main The magnification to be used for main titles relative to the current setting of cex. Default is 2.
#' @param digits a non-null value for digits specifies the minimum number of digits
#' to be printed in coefficient values. The default is 2. Non-integer values will be rounded down,
#' and only values greater than or equal to 1 and no greater than 22 are accepted.
#' @param ... additional arguments.
#'
#' @return plot of target class object, including estimates over time periods.
#' @importFrom graphics box title lines
#' @export
#'
#' @seealso [target()] for the 'target' class object.
#'
#' @examples
#' # Projected targets to achieve a clinic's 100 flu vaccinations in 12 months
#' fluGoalFuture <- target(x = 100, y = 50, z = NULL, time = 12)
#' plot(fluGoalFuture, digits= 1)  #straight line projections to 100 target
#'
#' # Projected targets to achieve goal after 3 months, how do we catch up?
#' fluGoalCurrent <- target(x = 100, y = 50, z = c(51, 52, 53), time = 12)
#' # after 3 months, we are under-performing but achieving 116 flu vaccinations
#' # in each of the remaining months lets us hit the target of an average of
#' # 100 vaccinations by the end of the year.
#' plot(fluGoalCurrent, digits= 1)
#'
#' # Projected targets to achieve reduced SSIs to a monthly average of 10
#' fluGoalSSI <- target(x = 10, y = 40, z = c(41, 40, 38), time = 12)
#' plot(fluGoalSSI, digits= 1)

plot.target <- function(x, y=NULL, xlab = "Time", ylab = "Target",
                        main = "Projected Scores", col = c("skyblue", "red"),
                        lwd= 5, label = NULL, cex.axis = 1, cex.lab = 1,
                        cex.legend = 1.5, cex.main = 2, digits = 2, ...) {
  if (any(class(x) == "target") == FALSE) {stop("Error: Expecting target class object." )}
  target <- attr(x, "target")

  proj_col <- head(col, 1)
  adj_col <- tail(col, 1)

  proj_path <- x$Projected
  final_vals <- x$Adjusted
  x1 <- target$x1
  x2 <- target$x2
  has_z <- target$has_z
  is_decreasing <- target$is_decreasing
  future_mean_target <- target$future_mean_target

  months <- 0:x2

  # Validate and set x-axis label (defaults to 0:time when label is NULL)
  if (!is.null(label)) {
    if (length(label) == x2) {
      x_label <- c("Base", label)
    } else if (length(label) == length(months)) {
      x_label <- label
    } else {
      stop(paste0("Error: Expecting that 'label' has length ", x2, " (time only) or ", length(months), " (including baseline)."))
    }
  } else {
    x_label <- months
  }

  # Set subtitle only when z was provided
  sub_title <- if (has_z) {
    paste0("Future mean needed: ", round(future_mean_target, digits))
  } else {
    ""
  }

  # Add dynamic vertical padding (8% of range) so pos=1 and pos=3 label never clip
  y_range <- if (has_z) c(final_vals, proj_path) else proj_path
  y_pad <- max(3, diff(range(y_range)) * 0.08)

  # Restore default ylab in plot(), suppress xlab so mtext() can raise it slightly
  plot(months, proj_path,
       main = main, sub = sub_title,
       cex.sub = 1.5, cex.main = cex.main, cex.lab = cex.lab,
       type = "l", col = proj_col, lty = 2, lwd = lwd,
       xlab = "", ylab = ylab, axes = FALSE,
       ylim = c(min(y_range) - y_pad, max(y_range) + y_pad))

  # Raise xlab slightly above default line 3 (using line = 2.48)
  mtext(xlab, side = 1, line = 2.48, cex = cex.lab)

  # Set label positions based on direction (x < y vs x >= y)
  if (is_decreasing) {
    proj_pos <- if (has_z) c(rep(3, length(months) - 1), 1) else 3
    adj_pos <- 3
    legend_pos <- "topright"
  } else {
    proj_pos <- if (has_z) c(rep(3, length(months) - 1), 1) else 3
    adj_pos <- 3
    legend_pos <- "bottomright"
  }

  text(months, proj_path, round(proj_path, digits), pos = proj_pos, col = proj_col, cex = 1.5)

  # Draw Adjusted line, label, divider, and full legend only when z is provided
  if (has_z) {
    lines(months, final_vals, col = adj_col, lwd = lwd)
    points(months, final_vals, pch = 16)
    text(months, final_vals, round(final_vals, digits), pos = adj_pos, cex = 1.5)

    abline(v = (x1 + 0.5), lwd = 2)
    legend(legend_pos, legend = c("Projected", "Adjusted", "Current"),
           col = c(proj_col, adj_col, "black"), lty = c(2, 1, 1), cex = cex.legend, lwd = 3, bty = "n")
  } else {
    legend(legend_pos, legend = "Projected",
           col = proj_col, lty = 2, cex = cex.legend, lwd = 3, bty = "n")
  }

  # X and Y axes with customizable tick label size
  axis(1, at = months, labels = x_label, cex.axis = cex.axis)
  axis(2, cex.axis = cex.axis)
  box()

  invisible(x)
}
