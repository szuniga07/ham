#' Net present value (NPV), present value (PV), internal rate of return (IRR), crossover rate, and the payback period of finance projects.
#'
#' Calculates financial summary values commonly used in business plans. This includes the net present value, present value,
#' internal rate of return, crossover rate, and the payback period.
#'
#' @param x single NPV object name used to create 1 NPV profile.
#' @param y optional single NPV object name used to create a second NPV profile profile that will be used in comparison of both profiles. Default is NULL.
#' @param label single or multiple element character vector for the project(s). Default is NULL.
#' @param main character vector for main title of the plot.
#' @param ... additional arguments.
#'
#' @return a list object with the NPV, IRR, Present Value, and payback period statistics and a data frame of the NPV schedule.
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
#' # An innovative hospital program is expected to reduce length of stay, infection, and
#' # readmission rates while improving satisfaction survey results through better monitoring
#' # technology and nursing programs. We check to see how are $1 million investment pays off.
#' project1 <- npv(rate=.15, invest=1000000, future=c(500000, 400000, 300000, 200000, 100000),
#' maxrate = 0.25, step = 0.01)
#' plot(x= project1)
#'
#' # We now compare with project 2 which has a lower initial investment but a lower return.
#' # However, the return reduces at a less steep amount. Which is a better investment?
#' project2 <- npv(rate=.16, invest=900000, future=c(400000, 350000, 300000, 250000, 150000),
#' maxrate = 0.25, step = 0.01)
#'
#' # The graph and individual project results show Project 2 is has a higher NPV and a
#' # quicker payback period. We should go with Project 2.
#' plot(x=project1, y=project2, main = "Project 1 vs. Project 2 NPV Profiles")
#'
#' @importFrom graphics lines plot abline points text grid
#' @importFrom stats setNames uniroot
#'

plot.npv <- function(x, y = NULL, label = NULL, main = "NPV Profile", ...) {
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

  # Compute shared axis bounds across 1 or 2 schedules
  all_rates <- unlist(lapply(obj_list, function(item) item$Schedule$rate))
  all_npvs  <- unlist(lapply(obj_list, function(item) item$Schedule$npv))
  colors    <- c("#1b6ca8", "#d95f02")[seq_along(obj_list)]

  # Base plot with the first object
  sched1 <- obj_list[[1]]$Schedule
  plot(
    sched1$rate, sched1$npv,
    type = "l", lwd = 2.5, col = colors[1],
    xlim = range(all_rates, na.rm = TRUE),
    ylim = range(c(0, all_npvs), na.rm = TRUE),
    xlab = "Discount Rate",
    ylab = "Net Present Value (NPV)",
    main = main,
    xaxt = "n",
    ...
  )
  axis(1, at = pretty(all_rates), labels = paste0(round(pretty(all_rates) * 100, 1), "%"))
  grid(col = "gray85", lty = "dotted")
  abline(h = 0, col = "gray40", lty = 2)

  # Add second curve if 2 objects were provided
  if (length(obj_list) == 2) {
    sched2 <- obj_list[[2]]$Schedule
    lines(sched2$rate, sched2$npv, lwd = 2.5, col = colors[2])
  }

  # Plot IRR points where each curve crosses NPV = 0
  for (i in seq_along(obj_list)) {
    irr_val <- obj_list[[i]]$IRR
    if (!is.na(irr_val) && irr_val >= min(all_rates) && irr_val <= max(all_rates)) {
      points(irr_val, 0, pch = 19, cex = 1.2, col = colors[i])
    }
  }

  legend(
    "topright",
    legend = sprintf("%s (IRR: %.2f%%)", label, vapply(obj_list, function(item) item$IRR * 100, numeric(1))),
    col = colors,
    lwd = 2.5,
    pch = 19,
    bty = "n"
  )
}


