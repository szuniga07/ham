#' Statistics for Shewhart and alternative control charts
#'
#' Calculate statistics that can be used to produce X-bar charts, p-charts, u-charts, cumulative sum charts,
#' and exponentially weighted moving average charts. This includes producing means for center lines, upper
#' and lower control limits. Users can also calculate values before and after an intervention to see if a
#' change in the control process happened. Values are returned in a data frame.
#'
#' @param x character outcome variable in X bar charts or numerator variable name for u-charts or p-charts (when p-chart data is aggregated).
#' @param y character variable name for u-charts or p-charts (when p-chart data is aggregated). When y is present, it becomes the
#' denominator for a rate calculated as x/y. Default is NULL.
#' @param time time variable name.
#' @param data name of data frame object.
#' @param type character vector that indicates what type of control chart is needed. Options for the X-bar chart, p-chart, u-chart, cumulative sum chart, and
#' exponentially weighted moving average chart should be listed as 'x', 'p', 'u', 'cs', and 'e'. The 'u' chart (and p-chart when y is
#' present, e.g., y='denominator') is a ratio of x:y, therefore both x and y column names are required. Default is the 'x' chart.
#' @param n.equal whether there are or we assume equal subgroup (sample) sizes for X-bar, p-, and u-charts (i.e., CS and EWMA use weighted mean averages and standard errors).
#' If n.equal=TRUE, control limits are calculated using the overall mean n value. If n.equal=FALSE, control limits are based on each subgroup's
#' sample size. Default is TRUE.
#' @param intervention a single numeric value for the time when an intervention begins (e.g., intervention=25;
#' intervention begins on the 25th day). Separate means and control limits are calculated pre- and post-intervention.
#' Default is NULL.
#' @param subset an expression defining a subset of the observations to use in the grouping. The default
#' is NULL, thereby using all observations. Specify, for example, data$hospital == "NY" or c(1:100,200:300) respectively to
#' use just those observations.
#' @param std numeric vector that represents the number of standard deviations or standard errors (i.e., SEs or 'h' for cumulative sum charts) used to create limits.
#' For example, when std= 3, the limits range from -3 to 3 standard deviations around the mean. Default is NULL and if no value is selected, the calculations use std=3 for X-bar, p, u,
#' and exponentially weighted moving average charts and std=5 for cumulative sum charts.
#' @param slack numeric vector for the noise or normal variation allowed for cumulative sum (CS) charts. Slack is the allowable variation above and below 0. For example, slack= 0.5
#' gives a range of -0.5 to 0.5 standard errors (i.e., width is 1 SE). It is often referred to as 'k' and is is usually selected to be 1/2 of the mean shift that one wishes to detect.
#' The usual choice is k=0.5 which is the appropriate choice for detecting a 1-sigma shift. Default is NULL and if no value is selected, calculations are made with k=0.5.
#' @param lambda numeric vector, 0 < lambda <= 1, that indicates the level of impact of past and recent data for exponentially weighted moving average charts.
#' Larger numbers place more weight on the most recent data while lower numbers allow influence from earlier data. Default is NULL and if no value is selected, calculations are made with
#' lambda=0.25, generally considered appropriate for detecting moderate shifts in the process mean (when std=3; Ryan, 2011).
#'
#' @return data frame of control chart statistics for X-bar charts, p-charts, u-charts, cumulative sum charts, and exponentially weighted moving average charts. Includes means,
#' standard deviations, and upper and lower control limit values.
#' @importFrom stats sd integrate weighted.mean
#' @export
#'
#' @seealso [plot.control()] for a plot of the 'control' class object.
#'
#' @references
#' Ryan, T. (2011). Statistical Methods for Quality Improvement, Third Edition.
#' New Jersey: John Wiley & Sons, Inc. ISBN: 978-0-470-59074-4.

#' @examples
#' ## Hospital LOS and readmissions ##
#' # X-bar chart statistics
#' spc_x <- control(x="los", time="month", data=hosprog, type="x", n.equal=TRUE)
#' print(spc_x) # get data frame output
#'
#' # X-bar chart statistics not assuming equal sample sizes, subsetting for females
#' spc_x <- control(x="los", time="month", data=hosprog, type="x", n.equal=FALSE,
#'   subset=hosprog$female==1)
#' print(spc_x) # get data frame output
#'
#' # p-chart statistics, using only the numerator (i.e., y=NULL). Specify unequal sample sizes
#' spc_p <- control(x="rdm30", time="month", data=hosprog, type="p", n.equal=FALSE)
#' print(spc_p) # get data frame output
#'
#' # u-chart for infection rates with an intervention at the 22nd month
#' spc_u <- control(x="HAI", y="PatientDays", time="Month", data=infections,
#' type="u", n.equal=FALSE, intervention=22)
#' print(spc_u) # get data frame output
#'
#' # Cumulative Sum chart for hospital survey scores
#' spc_cs <- control(x="survey", time="month", data=hosprog, type="cs", std=5, slack=.5)
#' print(spc_cs)
#'
#' # Exponentially Weighted Moving Average chart for hospital survey scores
#' spc_e <- control(x="survey", time="month", data=hosprog, type="e", std=5, lambda=.25)
#' print(spc_e)

control <- function(x, y=NULL, time, data, type="x", subset=NULL, n.equal=TRUE,
                    intervention=NULL, std=NULL, slack=NULL, lambda=NULL) {

  if( !type %in% c("x","u","p", "cs", "e")) {
    stop("Error: Expecting only 'x', 'p', 'u', 'cs', or 'e' for X-charts, p-charts, u-charts, cumulative sum charts, or exponentially weighted moving average charts.")
  }
  if(type == "x" ) {
    if(!is.null(y)) {
    stop("Error: Expecting that y argument is null for X-charts.")
      }
    }
  if(type %in% c("u") ) {
    if(is.null(y)) {
      stop("Error: Expecting that y argument has a character vector variable name listed for u-charts.")
    }
  }
  if(type %in% c("x","p","u") ) {
  if(min(data[, x], na.rm=TRUE) < 0) {
    stop("Error: Expecting x values that are not negative, i.e., x >= 0.")
  }
}
  #Too many interventions
  if(!is.null(intervention)) {
    if(length(intervention) != 1) {
      stop("Error: Expecting only 1 intervention value.")
    }
  }
  #Can't use "intervention" or "Mean", "SD", "post" as  variable name
    if(any(c(x,time) %in% c("intervention","Mean", "SD", "post"))) {
      stop("Error: Can't use data with these column names: intervention, Mean, SD, post .")
    }
  # Identify all rows to use for subsets
  all_rows <- nrow(data)
  if(!is.null(subset)) {
    subset <- subset
  } else {
    subset <- 1:all_rows
  }
  # Create subset data if needed
  if(!is.null(subset)) {
    data <- eval(substitute(data[subset , ], list(subset =subset))  )
  }
  ## Get the specific type of analysis to do ##
  # whether they use a rate or not
  if(!is.null(y)) {
    rate_type <- "d"
  } else {
    rate_type <- ""
  }
  #whether there is an intervention or not
  if(!is.null(intervention)) {
    int_type <- "i"
  } else {
    int_type <- ""
  }
  #Types for cumulative sum and ewma
  if(type %in% c("cs", "e") ) {
    rate_type <- ""
    int_type <- ""
  }

#Create the control analysis type
  contype <- paste0(type, rate_type, int_type)

  #Get standard deviation/error if it is NULL
  #cumulative sum will pick it up in fncCUSUM
  if(type %in% c("x", "p", "u", "e")) {
    if(!is.null(std)) {
    std <- std
  } else {
    std <- 3
  }
}

  #Set defaults for slack and sigma
  if(type == "cs") {
    if(!is.null(slack)) {
    slack <- slack
  } else {
    slack <- 0.5
  }
  }

  if(type == "cs") {
    if(!is.null(std)) {
    std <- std
  } else {
    std <- 5
  }
}
  #####################################
  ## Function to get spc C4 constant ##
  #####################################
  spc4 <- function(n) {
    if(any(n <= 1) ) {
      stop("Error: Expecting n >= 2.")
    }
    # Uses gamma function
    numerator <- gamma(n / 2)
    denominator <- gamma((n - 1) / 2)
    c4 <- sqrt(2 / (n - 1)) * (numerator / denominator)
    return(c4)
  }
  #################################
  ## Continuous Outcome function ##
  #################################
  #Doesn't use y argument
  contSPC <- function(x, time, data, type, n.equal) {
    #By each X level
    if(type == "x") {
      agr_m <- aggregate(data[, x], list(data[, time]), FUN="mean", na.rm=T)
      agr_sd <- aggregate(data[, x], list(data[, time]), FUN="sd", na.rm=T)
      agr_n <- aggregate(data[ complete.cases(data[, x]) , x], list(data[ complete.cases(data[, x]) , time]), FUN="length")
      agr_df <- data.frame(time=agr_m[, 1], agr_m=agr_m[, 2], agr_sd=agr_sd[, 2], agr_n=agr_n[, 2])
      agr_df$c4 <- spc4(agr_df$agr_n)
    }
    if(type == "p") {
      agr_m <- aggregate(data[, x], list(data[, time]), FUN="mean", na.rm=T)
      agr_sum <- aggregate(data[, x], list(data[, time]), FUN="sum", na.rm=T)
      agr_n <- aggregate(data[ complete.cases(data[, x]) , x], list(data[ complete.cases(data[, x]) , time]), FUN="length")
      agr_df <- data.frame(time=agr_m[, 1], agr_m=agr_m[, 2], agr_sum=agr_sum[, 2], agr_n=agr_n[, 2])
    }
    #Calculates control limits--By Level
    # X-bar chart
    if(type == "x") {
      agr_df$SD <- mean(agr_df$agr_sd)
      if(n.equal == TRUE) {
        agr_df$N <- mean(agr_df$agr_n)
      }
      if(n.equal == FALSE) {
        agr_df$N <- agr_df$agr_n
      }
      agr_df$MOC <- std * ((agr_df$SD/agr_df$c4) / sqrt(agr_df$N))
      agr_df$Mean <- mean(agr_df$agr_m)
      agr_df$LCL <- agr_df$Mean - agr_df$MOC
      agr_df$LCL <- ifelse(agr_df$LCL <= 0, 0, agr_df$LCL)
      agr_df$UCL <- agr_df$Mean + agr_df$MOC
      #Add in variable on type of control analysis
      agr_df$type <- type
    }
    # p-bar chart
    if(type == "p") {
      if(n.equal == TRUE) {
        agr_df$N <- mean(agr_df$agr_n)
      }
      if(n.equal == FALSE) {
        agr_df$N <- agr_df$agr_n
      }
      agr_df$Mean <- sum(agr_df$agr_sum)/sum(agr_df$N)
      agr_df$SD <- sqrt((agr_df$Mean*(1-agr_df$Mean))/agr_df$N )
      agr_df$MOC <- std * agr_df$SD
      agr_df$LCL <- agr_df$Mean - agr_df$MOC
      agr_df$LCL <- ifelse(agr_df$LCL <= 0, 0, agr_df$LCL)
      agr_df$UCL <- agr_df$Mean + agr_df$MOC
      #sort columns
      agr_df <- agr_df[, c("time", "agr_m", "agr_sum", "agr_n","SD","N","MOC","Mean","LCL","UCL")]
      #Add in variable on type of control analysis
      agr_df$type <- type
    }
    return(agr_df)
  }
  ###############################
  ## contSPC for interventions ##
  ###############################
  contSPCd <- function(x, time, data, type, n.equal, intervention) {
    #Baseline data
    baseline <- contSPC(x=x, time=time, data=data[data[, time] < intervention, ],
                        type=type, n.equal=n.equal)
    baseline$intervention <- intervention
    baseline$post <- 0

    #Post-intervention data
    Post <- contSPC(x=x, time=time, data=data[data[, time] >= intervention, ],
                        type=type, n.equal=n.equal)
    Post$intervention <- intervention
    Post$post <- 1
    #Merge data back together
    agr_df <- rbind(baseline, Post)
    return(agr_df)
  }

  ############################
  ## Rate outcomes function ##
  ############################
  #Uses y argument
  rateSPC <- function(x, y, time, data, type, n.equal) {
    #Remove missing data
    data <- data[complete.cases(data[, which(colnames(data) %in% c(x, y, time))]), ]
    #By each X level
    if(type == "u") {
      agr_sum <- data[, x]
      agr_n <- data[, y]
      agr_m <- agr_sum/agr_n
      agr_df <- data.frame(time=data[, time], agr_m=agr_m, agr_sum=agr_sum, agr_n=agr_n)
    }
    if(type == "p") {
      agr_sum <- data[, x]
      agr_n <- data[, y]
      agr_m <- agr_sum/agr_n
      agr_df <- data.frame(time=data[, time], agr_m=agr_m, agr_sum=agr_sum, agr_n=agr_n)
    }
    #Calculates control limits--By Level
    # u-bar chart
    if(type == "u") {
      if(n.equal == TRUE) {
        agr_df$N <- mean(agr_df$agr_n)
      }
      if(n.equal == FALSE) {
        agr_df$N <- agr_df$agr_n
      }
      agr_df$Mean <- sum(agr_df$agr_sum)/sum(agr_df$N)
      agr_df$SD <- sqrt(agr_df$Mean/agr_df$N)
      agr_df$MOC <- std * agr_df$SD
      agr_df$LCL <- agr_df$Mean - agr_df$MOC
      agr_df$LCL <- ifelse(agr_df$LCL <= 0, 0, agr_df$LCL)
      agr_df$UCL <- agr_df$Mean + agr_df$MOC
      #sort columns
      agr_df <- agr_df[, c("time", "agr_m", "agr_sum", "agr_n","SD","N","MOC","Mean","LCL","UCL")]
      #Add in variable on type of control analysis
      agr_df$type <- type
    }
    # p-bar chart
    if(type == "p") {
      if(n.equal == TRUE) {
        agr_df$N <- mean(agr_df$agr_n)
      }
      if(n.equal == FALSE) {
        agr_df$N <- agr_df$agr_n
      }
      agr_df$Mean <- sum(agr_df$agr_sum)/sum(agr_df$N)
      agr_df$SD <- sqrt((agr_df$Mean*(1-agr_df$Mean))/agr_df$N )
      agr_df$MOC <- std * agr_df$SD
      agr_df$LCL <- agr_df$Mean - agr_df$MOC
      agr_df$LCL <- ifelse(agr_df$LCL <= 0, 0, agr_df$LCL)
      agr_df$UCL <- agr_df$Mean + agr_df$MOC
      #sort columns
      agr_df <- agr_df[, c("time", "agr_m", "agr_sum", "agr_n","SD","N","MOC","Mean","LCL","UCL")]
      #Add in variable on type of control analysis
      agr_df$type <- type
    }
    return(agr_df)
  }
  ###############################
  ## rateSPC for interventions ##
  ###############################
  rateSPCd <- function(x, y, time, data, type, n.equal, intervention) {
    #Remove missing data
    data <- data[complete.cases(data[, which(colnames(data) %in% c(x, y, time, intervention))]), ]
    #Baseline data
    baseline <- rateSPC(x=x, y=y, time=time, data=data[data[, time] < intervention, ],
                        type=type, n.equal=n.equal)
    baseline$intervention <- intervention
    baseline$post <- 0

    #Post-intervention data
    Post <- rateSPC(x=x, y=y, time=time, data=data[data[, time] >= intervention, ],
                    type=type, n.equal=n.equal)
    Post$intervention <- intervention
    Post$post <- 1
    #Merge data back together
    agr_df <- rbind(baseline, Post)
    return(agr_df)
  }

  ####################
  ## Cumulative Sum ##
  ####################
  fncCUSUM <- function(x, group, intervention = NULL, data, slack = NULL,
                       std = NULL) {

    # Single general formula for d2 valid for all n_val >= 2
    get_d2 <- function(n_val) {
      if (n_val < 2) stop("All subgroup sizes must be at least 2.")
      integrate(function(z) 1 - (1 - pnorm(z))^n_val - pnorm(z)^n_val, -Inf, Inf)$value
    }

    # 1. subgroup statistics
    x_bar    <- as.numeric(tapply(data[, x], data[, group], mean, na.rm = TRUE))
    R_i      <- as.numeric(tapply(data[, x], data[, group], function(val) diff(range(val, na.rm = TRUE))))
    n_i      <- as.numeric(tapply(data[, x], data[, group], function(y) sum(!is.na(y))))
    grp_vals <- sort(unique(data[, group]))
    m        <- length(x_bar)

    # Locate the row index matching the intervention group value
    int_idx <- if (!is.null(intervention)) match(intervention, grp_vals) else NA
    if (!is.null(intervention) && is.na(int_idx)) {
      stop("The specified intervention value was not found in the group column.")
    }

    # Split indices into independent phases
    if (is.null(intervention) || int_idx == 1) {
      phases <- list(1:m)
    } else {
      phases <- list(1:(int_idx - 1), int_idx:m)
    }

    # output vectors
    center_vec <- numeric(m)
    se         <- numeric(m)
    z          <- numeric(m)
    C_plus     <- numeric(m)
    C_minus    <- numeric(m)

    k <- slack
    H <- std

    # 2. Calculate independent center, SD, z, and CUSUMs for each phase
    for (idx in phases) {
      c_val  <- weighted.mean(x_bar[idx], w = n_i[idx])
      d2_val <- sapply(n_i[idx], get_d2)
      df_val <- n_i[idx] - 1
      sd_val <- sum((R_i[idx] / d2_val) * df_val) / sum(df_val)

      center_vec[idx] <- c_val
      se[idx]         <- sd_val / sqrt(n_i[idx])
      z[idx]          <- (x_bar[idx] - c_val) / se[idx]

      for (j in seq_along(idx)) {
        i <- idx[j]
        if (j == 1) {
          C_plus[i]  <- max(0, z[i] - k)
          C_minus[i] <- min(0, z[i] + k)
        } else {
          C_plus[i]  <- max(0, C_plus[i - 1] + z[i] - k)
          C_minus[i] <- min(0, C_minus[i - 1] + z[i] + k)
        }
      }
    }

    # 3. output data frame
    cusum_df <- data.frame(group= grp_vals, xbar= x_bar, Center.Value = center_vec,
                           R= R_i, agr_n= n_i, agr_se= se,
                           intervention= if (is.null(intervention)) rep(NA, m) else rep(intervention, m),
                           slack= rep(slack, m), std= rep(std, m), z= z,
                           Mean= rep(0, m), High.Value= C_plus, Low.Value= C_minus,
                           LCL= rep(-H, m), UCL= rep(H, m), type= rep("cs", m) )
    # create and change some column names
    colnames(cusum_df)[which(colnames(cusum_df) == "group")] <- group
    colnames(cusum_df)[which(colnames(cusum_df) == "xbar")]  <- x
    if (any(!is.na(cusum_df$intervention))) {
      cusum_df$post <- ifelse(cusum_df[, 1] >= cusum_df[, "intervention"], 1, 0)
    } else {
      cusum_df$post <- 0
    }

    return(cusum_df)
  }

  ###########################################
  ## Exponentially Weighted Moving Average ##
  ###########################################
  fncEWMA <- function(x, group = NULL, intervention = NULL, data,
                      std = NULL, lambda = NULL) {
    # 1. Input validation and data extraction
    if (!is.data.frame(data)) {
      stop("`data` must be a data frame.")
    }

    if (!is.character(x) || length(x) != 1 || !(x %in% names(data))) {
      stop("`x` must be a character string naming a column in `data`.")
    }

    raw_data <- data[[x]]
    if (!is.numeric(raw_data)) {
      stop("The specified column `x` must be numeric.")
    }

    if (is.null(std)) std <- 3
    if (is.null(lambda)) lambda <- 0.25

    get_d2 <- function(n_val) {
      integrate(function(z) 1 - (1 - pnorm(z))^n_val - pnorm(z)^n_val, -Inf, Inf)$value
    }

    # 2. Aggregate subgroups if `group` is supplied
    if (!is.null(group)) {
      grp_col <- data[[group]]
      if (is.null(grp_col)) {
        stop("The specified `group` column must exist in `data`.")
      }
      process_data <- as.numeric(tapply(raw_data, grp_col, mean, na.rm = TRUE))
      R_i          <- as.numeric(tapply(raw_data, grp_col, function(v) diff(range(v, na.rm = TRUE))))
      n_i          <- as.numeric(tapply(raw_data, grp_col, function(v) sum(!is.na(v))))
      idx_labels   <- sort(unique(grp_col))
    } else {
      process_data <- raw_data
      R_i          <- NULL
      n_i          <- rep(1, length(process_data))
      idx_labels   <- seq_along(process_data)
    }

    n <- length(process_data)

    # 3. Split into Phase I and Phase II at `intervention`
    if (!is.null(intervention)) {
      split_pos <- match(intervention, idx_labels)
      if (is.na(split_pos) || split_pos <= 2 || split_pos > n) {
        stop("`intervention` must match a group/index with at least 2 points before it.")
      }
      phases <- list(1:(split_pos - 1), split_pos:n)
    } else {
      phases <- list(1:n)
    }

    z          <- numeric(n)
    ucl        <- numeric(n)
    lcl        <- numeric(n)
    center_vec <- numeric(n)

    # 4. EWMA parameters and calculations
    for (idx in phases) {
      phase_data <- process_data[idx]

      if (!is.null(group)) {
        center  <- weighted.mean(phase_data, w = n_i[idx])
        d2_vals <- sapply(n_i[idx], get_d2)
        std_dev <- mean(R_i[idx] / d2_vals)
      } else {
        center  <- mean(phase_data)
        std_dev <- mean(abs(diff(phase_data))) / (2 / sqrt(pi))
      }

      center_vec[idx] <- center
      z_prev <- center

      for (j in seq_along(idx)) {
        i <- idx[j]
        z[i]   <- lambda * process_data[i] + (1 - lambda) * z_prev
        z_prev <- z[i]

        se     <- (std_dev / sqrt(n_i[i])) * sqrt((lambda / (2 - lambda)) * (1 - (1 - lambda)^(2 * j)))
        ucl[i] <- center + std * se
        lcl[i] <- center - std * se
      }
    }

    # 5. Return results as a clean data frame
    ewma_df <- data.frame(
      group          = idx_labels,
      z              = z,
      Mean         = center_vec,
      LCL            = lcl,
      UCL            = ucl,
      intervention= if (is.null(intervention)) rep(NA, n) else rep(intervention, n),
      lambda = rep(lambda, n),
      type= rep("e", n)
    )
    # create and change some column names
    colnames(ewma_df)[which(colnames(ewma_df) == "group")] <- group
    colnames(ewma_df)[which(colnames(ewma_df) == "z")]  <- x
    if (any(!is.na(ewma_df$intervention))) {
      ewma_df$post <- ifelse(ewma_df[, 1] >= ewma_df[, "intervention"], 1, 0)
    } else {
      ewma_df$post <- 0
    }

    return(ewma_df)
  }


  #######################
  ## Run SPC functions ##
  #######################
  spc <- switch(contype,
           "x" = contSPC(x=x, time=time, data=data, type=type, n.equal=n.equal),
           "xi" =  contSPCd(x=x, time=time, data=data, type=type,
                            n.equal=n.equal, intervention=intervention),
           "p" = contSPC(x=x, time=time, data=data, type=type, n.equal=n.equal),
           "pi" =  contSPCd(x=x, time=time, data=data, type=type,
                            n.equal=n.equal, intervention=intervention),
           "pd" = rateSPC(x=x, y=y, time=time, data=data, type=type, n.equal=n.equal),
           "pdi" =  rateSPCd(x=x, y=y, time=time, data=data, type=type,
                             n.equal=n.equal, intervention=intervention),
           "ud" = rateSPC(x=x, y=y, time=time, data=data, type=type, n.equal=n.equal),
           "udi" =  rateSPCd(x=x, y=y, time=time, data=data, type=type,
                             n.equal=n.equal, intervention=intervention),
           "cs" =  fncCUSUM(x=x, group=time, intervention=intervention, data=data,
                            slack=slack, std=std),
           "e" =  fncEWMA(x=x, group=time, intervention=intervention, data=data,
                          std=std, lambda=lambda)
    )
  #change column names time and agr_m to actual names
  colnames(spc)[which(colnames(spc) %in% c("time","agr_m"))] <- c(time, x )
  # Assign ham classes
  class(spc) <- c("control","ham", "data.frame")
  #return spc
  return(spc=spc)
}



