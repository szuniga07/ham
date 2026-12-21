#' Net present value (NPV), present value (PV), internal rate of return (IRR), crossover rate, and the payback period of finance projects.
#'
#' Calculates financial summary values commonly used in business plans. This includes the net present value, present value,
#' internal rate of return, crossover rate, and the payback period.
#'
#' @param rate single element numeric vector with the proportion that reflects the discount rate.
#' @param invest single element numeric vector for the initial investment of the project in the baseline period. Requires a positive value.
#' @param future numeric vector for the future cash flows during upcoming periods.
#' @param maxrate single element numeric vector for the maximum rate to assess NPV. Default is 0.25.
#' @param step single element numeric vector that indicates the increment in the discount rates that are reported. Default is 0.01.
#'
#' @return a list object with the NPV, IRR, Present Value, and payback period statistics and a data frame of the NPV schedule.
#' @export
#'
#' @seealso [print.alpha()], [interpret()], [plot.npv()] for a plot of the 'npv' class object.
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
#' npv(rate=0.15, invest=1000000, future=c(750000, 500000, 250000, 200000, 100000),
#' maxrate = 0.40, step = 0.01)[c("NPV", "IRR", "Payback")]
#'
#' @importFrom stats setNames uniroot
#'

npv <- function(rate, invest, future, maxrate = 0.25, step = 0.01) {
  # Enforce positive invest value
  if (!is.numeric(invest) || length(invest) != 1 || is.na(invest) || invest <= 0) {
    stop("Error: 'invest' must be a single positive number.")
  }

  t <- seq_along(future)

  # Helper to compute discounted payback period from discounted cash flows
  calc_payback <- function(pvs, init_invest) {
    cum_npv <- -init_invest + cumsum(pvs)
    if (all(cum_npv < 0)) {
      return(NA_real_)
    }
    first_pos <- which(cum_npv >= 0)[1]
    if (first_pos == 1) {
      return(init_invest / pvs[1])
    } else {
      unrecovered <- abs(cum_npv[first_pos - 1])
      return((first_pos - 1) + (unrecovered / pvs[first_pos]))
    }
  }

  # Calculate individual present values at the single target rate
  pv_future <- future / (1 + rate)^t

  # Helper function for uniroot() and total NPV (using -invest as cash outflow)
  npv_at_rate <- function(r) {
    -invest + sum(future / (1 + r)^t)
  }

  npv <- -invest + sum(pv_future)
  payback <- calc_payback(pv_future, invest)

  irr <- tryCatch(
    uniroot(npv_at_rate, interval = c(-0.99, 10), extendInt = "yes")$root,
    error = function(e) NA_real_
  )

  # Generate increment schedule and calculate PV cash flows, NPV, and payback for each rate
  rates <- seq(0, maxrate, by = step)
  schedule <- do.call(rbind, lapply(rates, function(r) {
    pvs <- future / (1 + r)^t
    data.frame(
      rate = r,
      invest = -invest,
      t(setNames(pvs, paste0("pv", t))),
      npv = -invest + sum(pvs),
      payback = calc_payback(pvs, invest)
    )
  }))

  npv_list <- list(
    NPV = npv,
    IRR = irr,
    Payback = payback,
    FuturePV = pv_future,
    Model = c(invest, future),
    Settings =c(maxrate, step),
    Schedule = schedule
  )
  # Assign classes
  class(npv_list) <- c("npv","ham", "list")
  return(npv_list)
}

