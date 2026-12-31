#' Net present value (NPV), present value (PV), internal rate of return (IRR), crossover rate, and the payback period of finance projects.
#'
#' Calculates financial summary values commonly used in business plans. This includes the net present value, present value,
#' internal rate of return, crossover rate, and the payback period.
#'
#' @param x single NPV object name used to create 1 NPV profile.
#' @param y optional single NPV object name used to create a second NPV profile profile that will be used in comparison of both profiles.
#' Both cash flows require the same length to compare profiles, add 0 when needed if no expected return (e.g., 300, 200, 100 vs. 250, 100, 0).
#' Default is NULL.
#' @param main character vector for main title of the plot.
#' @param sub character vector for the subtitle of the plot. Default is the Crossover Rate when 2 profiles are listed.
#' @param label single or multiple element character vector for the project legend label(s). Default is NULL.
#' @param col a 1 or 2 element character vector to specify the line color. Defaults to, if nothing selected, c("blue", "red").
#' @param lwd select the line width. Default is 3.
#' @param xlab a character vector label for the x-axis.
#' @param ylab a character vector label for the y-axis. For example, change dollars to pounds.
#' @param xlim specify plot's x-axis limits with a 2 element numeric vector.
#' @param ylim specify plot's y-axis limits with a 2 element numeric vector.
#' @param tgt specify 1 or more values on the y-axis of where to add one or more horizontal target lines. Default is NULL.
#' @param tgtcol select one or multiple colors for one or multiple target lines. Default is 'black'.
#' @param cex A numerical value giving the amount by which plotting text, symbols, and points should be magnified relative to the default of 1.
#' @param cex.axis The magnification to be used for axis annotation relative to the current setting of cex.
#' @param cex.lab The magnification to be used for x and y labels relative to the current setting of cex.
#' @param cex.legend The magnification to be used for the legend added into the plot relative to the current setting of 1.
#' @param cex.main The magnification to be used for main titles relative to the current setting of cex.
#' @param cex.sub The magnification to be used for sub titles relative to the current setting of cex.
#' @param x.axis a vector of unique character or numeric values that makes up x-axis values to
#' replace the discount rate values. Must have equal lengths for unique x.axis values and replaced values (i.e., nrow(x)). Default is NULL.
#' @param y.axis a vector of unique character or numeric values that makes up y-axis values to replace the outcome variable
#' values. This will be most helpful if your NPV values are very high. Must have equal lengths for unique x.axis values
#' and replaced values. Default is NULL.
#' @param ... additional arguments.
#'
#' @return a list object with the NPV, IRR, Present Value, and payback period statistics and a data frame of the NPV schedule.
#' The black triangle represents the location of the crossover rate when 2 NPV profiles are graphed.
#' @export
#'
#' @seealso [npv()] for the 'npv' class object.
#'
#' @references
#' Hopkinson, M. (2016). Net Present Value and Risk Modelling for Projects.
#' Routledge Publishing. ISBN: 978-1-4724-5796-7.
#'
#' @examples
#' # NPV, IRR, and Payback period results
#' # An innovative hospital program is expected to reduce costly health outcomes while improving
#' # patient satisfaction survey results. We check to see how our $1 million investment pays off.
#' project1 <- npv(rate=0.15, invest=1000000, future=c(750000, 500000, 250000, 200000, 100000),
#' maxrate = 0.40, step = 0.01)
#' plot(x= project1) # black triangle highlights the crossover rate
#'
#' # We now compare with project 2 which has a lower initial investment but a lower return.
#' # However, the return reduces at a less steep amount. Which is a better investment?
#' project2 <- npv(rate=0.15, invest=960000, future=c(400000, 400000, 400000, 400000, 400000),
#' maxrate = 0.40, step = 0.01)
#'
#' # The graph and individual project results show although Project 2 has a lower IRR and a
#' # longer payback period, it has a higher NPV at lower discount rates, including our 15% rate.
#' plot(x=project1, y=project2, main="NPV Profiles: Project 1 vs. 2",
#' y.axis=c("", "0", "200K", "400K", "600K", "800K", "1 Mil", ""))
#'
#' @importFrom graphics lines plot abline points text grid
#' @importFrom stats setNames uniroot
#'

plot.npv <- function(x, y = NULL, main = "NPV Profile", sub = NULL,
                     label = NULL, col = NULL, lwd = 3, xlab = NULL, ylab = NULL,
                     xlim = NULL, ylim = NULL, tgt = NULL, tgtcol = "black", cex = NULL,
                     cex.axis = NULL, cex.lab = NULL, cex.legend = NULL, cex.main = NULL,
                     cex.sub = NULL, x.axis = NULL, y.axis = NULL, ...) {
  if(!is.null(y)) {
    if(length(x$FuturePV) != length(y$FuturePV)) {
      stop("Error: Expecting both 'x' and 'y' to have the same number of elements in the 'future' argument of npv(). Please check if you need to include a future value of 0 to have the identical number of elements." )
    }
  }
  # Normalize input into a list of 1 or 2 'npv' objects
  if (inherits(x, "npv") && is.null(y)) {
    obj_list <- list(x)
  } else if (inherits(x, "npv") && inherits(y, "npv")) {
    obj_list <- list(x, y)
  } else if (is.list(x) && !inherits(x, "npv") && length(x) %in% c(1, 2) &&
             all(vapply(x, inherits, logical(1), what = "npv"))) {
    obj_list <- x
  } else {
    stop("Error: Expecting 1 'npv' object, 2 'npv' objects, or a list of 2 'npv' objects.")
  }

  # Resolve legend label from argument, list names, or defaults
  if (is.null(label)) {
    if (!is.null(names(obj_list)) && all(nzchar(names(obj_list)))) {
      label <- names(obj_list)
    } else {
      label <- paste("Project", seq_along(obj_list))
    }
  }

  # Colors
  if (is.null(col)) {
    col <- c("blue", "red")
  }

  # Compute shared axis bounds across 1 or 2 schedules
  all_rates <- unlist(lapply(obj_list, function(item) item$Schedule$rate))
  all_npvs  <- unlist(lapply(obj_list, function(item) item$Schedule$npv))
  colors    <- col[seq_along(obj_list)]

  # Base plot with the first object
  sched1 <- obj_list[[1]]$Schedule

  ## Default arguments ##
  if (is.null(x.axis)) {
    x.axis <- paste0(round(pretty(all_rates) * 100, 1), "%")
  }
  if (is.null(y.axis)) {
    y.axis <- pretty(all_npvs)
  }
  if (is.null(xlab)) {
    xlab <- "Discount Rate"
  }
  if (is.null(ylab)) {
    ylab <- "Net Present Value ($)"
  }
  if (is.null(xlim)) xlim <- range(all_rates, na.rm = TRUE)
  if (is.null(ylim)) ylim <- range(c(0, all_npvs), na.rm = TRUE)

  #######
  # CEX #
  #######
  if (is.null(cex)) cex <- 1
  if (is.null(cex.legend)) cex.legend <- 1
  if (is.null(cex.axis)) cex.axis <- 1
  if (is.null(cex.lab)) cex.lab <- 1
  if (is.null(cex.main)) cex.main <- 1

  ########################################################
  ## Helpers for settings & cashflow differences        ##
  ########################################################
  get_setting <- function(obj, key) {
    if (!is.null(obj$Settings) && key %in% names(obj$Settings)) {
      return(obj$Settings[[key]])
    }
    return(NULL)
  }

  cashflow_lists <- function(list1, list2, element) {
    v1 <- list1[[element]]
    v2 <- list2[[element]]

    # Calculate initial difference
    diff_vec <- v1 - v2

    # Find indices where the difference is not 0
    non_zero <- which(diff_vec != 0)

    # If vectors are identical, return the zero vector
    if (length(non_zero) == 0) {
      return(diff_vec)
    }

    # If the first non-zero difference is negative, flip the subtraction
    if (diff_vec[non_zero[1]] < 0) {
      return(v2 - v1)
    } else {
      return(diff_vec)
    }
  }

  # Calculate crossover rate and NPV level when 2 projects are provided
  if (length(obj_list) == 2) {
    p1 <- obj_list[[1]]
    p2 <- obj_list[[2]]

    cashflow_diff <- cashflow_lists(list1 = p1, list2 = p2, "Model")

    maxrate_val <- max(
      c(get_setting(p1, "maxrate"), get_setting(p2, "maxrate"), all_rates),
      na.rm = TRUE
    )

    step_val <- min(
      c(get_setting(p1, "step"), get_setting(p2, "step"), diff(sort(unique(sched1$rate)))),
      na.rm = TRUE
    )

    # Match npv() convention: invest (element 1) is an outflow (-), future (elements 2+) are inflows (+)
    cf_signed <- c(-cashflow_diff[1], cashflow_diff[-1])
    t_idx     <- seq_along(cf_signed) - 1
    npv_diff_fn <- function(r) sum(cf_signed / (1 + r)^t_idx)

    # Scan [0, maxrate_val] for the first sign change
    rate_grid <- seq(0, maxrate_val, by = min(step_val, 0.001))
    npv_diff  <- vapply(rate_grid, npv_diff_fn, numeric(1))
    sign_changes <- which(diff(sign(npv_diff)) != 0)

    if (length(sign_changes) > 0) {
      idx <- sign_changes[1]
      crossover_rate <- uniroot(
        npv_diff_fn,
        interval = c(rate_grid[idx], rate_grid[idx + 1])
      )$root

      # Evaluate Project 1's NPV at the exact crossover rate
      p1_signed <- c(-p1$Model[1], p1$Model[-1])
      crossover_y <- sum(p1_signed / (1 + crossover_rate)^t_idx)
    } else {
      crossover_rate  <- NA
      crossover_y <- NA
    }

    if (is.na(crossover_rate) || crossover_rate < 0) {
      crossover_rate_text <- "No Crossover"
    } else {
      crossover_rate_text <- paste0("Crossover Rate = ", round(crossover_rate * 100, 2), "%")
    }
  }

  # Subtitle
  if (is.null(sub)) {
    sub <- if (length(obj_list) == 2) crossover_rate_text else ""
  }
#kermit
  plot(
    sched1$rate, sched1$npv,
#    type = "l", lwd = lwd, col = colors[1],
    type = "n", lwd = lwd, col = colors[1],
    xlim = xlim, ylim = ylim, xlab = "", ylab = ylab, main = main,
    cex = cex, cex.axis = cex.axis, cex.lab = cex.lab, cex.main = cex.main,
    cex.sub = cex.sub, sub = sub, axes = FALSE, ...
  )
  title(xlab = xlab, line = 2.25, cex.lab = cex.lab)
  axis(1, at = pretty(all_rates), labels = x.axis, cex.axis = cex.axis)
  axis(2, at = pretty(all_npvs), labels = y.axis, cex.axis = cex.axis)
  grid(col = "gray85", lty = "dotted")
  abline(h = 0, col = "gray40", lty = 2)
  lines(sched1$rate, sched1$npv, lwd = lwd, col = colors[1])

  # Add second curve if 2 objects were provided
  if (length(obj_list) == 2) {
    sched2 <- obj_list[[2]]$Schedule
    lines(sched2$rate, sched2$npv, lwd = lwd, col = colors[2])
  }

  # Plot IRR points where each curve crosses NPV = 0
  for (i in seq_along(obj_list)) {
    irr_val <- obj_list[[i]]$IRR
    if (!is.na(irr_val) && irr_val >= min(all_rates) && irr_val <= max(all_rates)) {
      points(irr_val, 0, pch = 19, cex = cex, col = colors[i])
    }
  }

  # Add target line
  if (!is.null(tgt)) {
    for (i in seq_along(tgt)) {
      abline(
        h = as.numeric(eval(parse(text = tgt[i]))),
        col = rep(tgtcol, length(tgt))[i], lty = 3, lwd = lwd
      )
    }
  }

  # Add crossover rate point when 2 projects intersect
  if (length(obj_list) == 2 && !is.na(crossover_rate) && crossover_rate >= 0) {
    points(x = crossover_rate, y= crossover_y, pch= 17, col= "black", cex=cex )
  }

  legend(
    "topright",
    legend = sprintf(
      "%s (NPV: %s, IRR: %.2f%%, Payback: %.2f)",
      label,
      format(
        round(vapply(obj_list, function(item) item$NPV, numeric(1)), 0),
        big.mark = ",", scientific = FALSE, trim = TRUE
      ),
      vapply(obj_list, function(item) item$IRR * 100, numeric(1)),
      vapply(obj_list, function(item) item$Payback, numeric(1))
    ),
    col = colors, cex = cex.legend, lwd = lwd, pch = 19, bty = "n"
  )
  box()
}


