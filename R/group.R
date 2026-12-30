#' Group level confidence intervals and between-group variation
#'
#' @param x group predictor variable name.
#' @param y outcome variable name.
#' @param z time period variable name.
#' @param data name of data frame object.
#' @param dist indicate the distribution used for confidence intervals. Options
#' for the t, binomial, and exact Poisson distributions. Options are 't', 'b', and 'p'
#' but only 't' and 'b' for the empirical Bayes shrunk estimates. Default is the 't'.
#' @param conf.int select the confidence interval level. Default is 0.95.
#' @param increment specify the increment in time periods. Selecting 3 if data uses
#' the month as the unit of time will give confidence intervals, each based on 3 months.
#' Default is 1.
#' @param rolling indicate the number of time periods for the 'rolling average'.
#' The rolling average consists of >1 time periods but subsequent point estimate
#' increase by a unit of 1. For example, the common 12-month rolling average is
#' based on months 1-12 of data, followed by the next estimate using months 2-13,
#' 3-14, and so on until the last month in the data has been reached. Default is NULL.
#' @param quarts logical TRUE or FALSE that indicates whether to convert continuous x
#' into 4 groups based on quartiles of x. Default is FALSE.
#' @param cluster logical TRUE or FALSE to generate measures of between-group variation
#' such as the Intra-Class Correlation, Median Odds Ratio, or Design Effect. Default is FALSE.
#' Uses binary outcome formula (between-group variance/(between-group variance + (3.14^2/3)) for ICC
#' in Rabe-Hesketh which may be more appropriate for multilevel models. ICC, MOR, DE may be less
#' reliable for binomial and Poisson distributions, use caution.
#' @param subset an expression defining a subset of the observations to use in the grouping. The default
#' is NULL, thereby using all observations. Specify, for example, data$hospital == "NY" or c(1:100,200:300) respectively to
#' use just those observations.
#' @param asis a logical vector that indicates if data will be processed as having only 1 unique observation per 'x' and 'z' combination
#' (i.e., this is intended for use with aggregated data). Default is FALSE. This will allow the plot function to graph single observation data for groups
#' over time. Only the t distribution is used for the overall trend line and confidence band (works in conjunction with 'ocol' and 'oband').
#' @param dataf not currently used, please use 'data' instead.
#'
#' @return list of confidence intervals for outcomes by groups, over time, empirical Bayes (EB) estimates, and clustering
#' measures. Some values returned in alphabetical and numerical order based on the group. EB estimates are group observed
#' values, adjusted according to the shrinkage factor, and returned only at the group level (e.g., Outcome ~ Group).
#' Therefore, arguments z, increment, rolling, quarts, and asis are not applicable to EB specification.
#'
#' @importFrom stats aov complete.cases na.omit poisson.test qnorm quantile sd binom.test optimize optim dbinom qlogis
#' @export
#'
#' @seealso [plot.group()] for a plot of the 'group' class object.
#'
#' @references
#' Merlo, J. (2006). A brief conceptual tutorial of multilevel analysis in
#' social epidemiology: using measures of clustering in multilevel logistic
#' regression to investigate contextual phenomena. Journal of Epidemiological Health, 60, 4,
#' 290-297. https://doi.org/10.1136/jech.2004.029454.
#'
#' Muthen, B. & Satorra, A. (1995). Complex Sample Data in Structural Equation Modeling.
#' Sociological Methodology, 25, 267-316. https://doi.org/10.2307/271070.
#'
#' Rabe-Hesketh, S. & Skrondal, A. (2008). Multilevel and Longitudinal Modeling Using Stata,
#' Second Edition. ISBN: 978-1-59718-040-5.
#'
#' @examples
#' #default t distribution results
#' group(x="program", y="los", data=hosprog)
#'
#' #Rounding LOS to integers
#' hp2 <- hosprog; hp2$los2 <- round(hp2$los, 0)
#'
#' #Exact Poisson confidence intervals
#' group(x="program", y="los2", data=hp2, dist="p")
#'
#' #Rolling 6-months of data
#' group(x="program", y="los", z="month", data=hosprog, dist="t", rolling=6)
#'
#' #Data returned separately for rolling 6-months of data and 3-month increments (e.g., quarters)
#' group(x="program", y="los", z="month", data=hosprog, dist="t", increment=3, rolling=6)
#'
#' #Quartile groups for continuous risk score and returned clustering info
#' group(x="risk", y="los", data=hosprog, quarts=TRUE, cluster=TRUE)
#'
#' #Binomial distribution with less conservative 90% confidence intervals
#' group(x="risk", y="rdm30", data=hosprog, quarts=TRUE, dist="b", conf.int=0.90)

group <- function(x, y, z = NULL, data, dist = "t", conf.int = 0.95, increment = 1, rolling = NULL, quarts = FALSE, cluster = FALSE, subset = NULL, asis = FALSE, dataf = NULL) {
  if (conf.int <= 0 || conf.int >= 1) {
    stop("Error: Expecting confidence interval level within 0 to 1.")
  }
  if (any(c(increment, rolling) < 1)) {
    stop("Error: Expecting increment or rolling whole numbers >= 1.")
  }
  if (!dist %in% c("b", "t", "p")) {
    stop("Error: Expecting only 'b', 't', or 'p' for binomial, t, or Poisson distributions.")
  }
  if (dist %in% c("b", "p")) {
    if (asis == TRUE) {
      stop("Error: Expecting only the argument dist= 't' when asis= TRUE.")
    }
  }
  if (all(c(cluster, asis) == TRUE)) {
    stop("Error: No clustering results produced when asis= TRUE and cluster= TRUE.")
  }
  if (!is.null(dataf)) {
    warning("Warning: Please use data argument instead of dataf argument.")
  }

  # Replace data with dataf
  if (is.null(data)) {
    if (!is.null(dataf)) {
      data <- dataf
    }
  }

  # Identify all rows to use for subsets
  all_rows <- nrow(data)
  if (!is.null(subset)) {
    subset <- subset
  } else {
    subset <- 1:all_rows
  }

  # Create subset data if needed
  if (!is.null(subset)) {
    data <- eval(substitute(data[subset, ], list(subset = subset)))
  }

  # Make "Increment" object equal to increment
  Increment <- increment

  # Create quartiles of a continuous variable and replace in output
  fncQuarts <- function(data, x) {
    x_labels <- paste0("Q", 1:4)
    quints_ls <- quantile(data[, x], na.rm = TRUE)
    X <- cut(data[, x], breaks = quints_ls, labels = x_labels, right = TRUE, include.lowest = TRUE)
    return(list(X = X, Quartiles = quints_ls))
  }

  if (quarts == TRUE) {
    q_res <- fncQuarts(data = data, x = x)
    X.quartile <- q_res[[1]]
    Quartiles <- q_res[[2]]
    data <- data.frame(data[, -which(colnames(data) == x), drop = FALSE], X.quartile)
    colnames(data)[which(colnames(data) == "X.quartile")] <- x
  } else {
    X.quartile <- NULL
    Quartiles <- NULL
  }

  # Continuous outcomes
  tconf <- function(x, y, data, conf_lev) {
    all_m <- mean(data[, y], na.rm = TRUE)
    all_sd <- sd(data[, y], na.rm = TRUE)
    all_n <- length(na.omit(data[, y]))

    agr_m <- aggregate(data[, y], list(data[, x]), FUN = "mean", na.rm = TRUE)
    agr_sd <- aggregate(data[, y], list(data[, x]), FUN = "sd", na.rm = TRUE)
    agr_n <- aggregate(data[complete.cases(data[, y]), y], list(data[complete.cases(data[, y]), x]), FUN = "length")
    agr_df <- data.frame(x_lev = agr_m[, 1], agr_m = agr_m[, 2], agr_sd = agr_sd[, 2], agr_n = agr_n[, 2])

    all_MOE <- qt((conf_lev / 2) + 0.5, df = all_n - 1) * all_sd / sqrt(all_n)
    all_Lower <- all_m - all_MOE
    all_Upper <- all_m + all_MOE
    adf_all <- data.frame(cbind(PointEst = all_m, Lower = all_Lower, Upper = all_Upper))

    if (asis == TRUE) {
      MOE <- NA
      Lower <- agr_df$agr_m
      Upper <- agr_df$agr_m
    } else {
      MOE <- qt((conf_lev / 2) + 0.5, df = agr_df$agr_n - 1) * agr_df$agr_sd / sqrt(agr_df$agr_n)
      Lower <- agr_df$agr_m - MOE
      Upper <- agr_df$agr_m + MOE
    }

    adf_alpha <- data.frame(Group = agr_df$x_lev, PointEst = agr_df$agr_m, Lower = Lower, Upper = Upper)
    rownames(adf_alpha) <- agr_df$x_lev
    alpha_o <- order(agr_df$x_lev, decreasing = TRUE)
    adf_alpha <- adf_alpha[alpha_o, , drop = FALSE]
    adf_o <- order(adf_alpha[, "PointEst"], decreasing = TRUE)
    adf_numeric <- adf_alpha[adf_o, , drop = FALSE]
    return(list(adf_alpha = adf_alpha, adf_numeric = adf_numeric, adf_all = adf_all))
  }

  ###################
  # Binary outcomes #
  ###################
  binci <- function(x, n, alpha = 0.05) {
    conf_level <- 1 - alpha
    res <- matrix(NA_real_, nrow = length(x), ncol = 3)
    for (i in seq_along(x)) {
      if (!is.na(x[i]) && !is.na(n[i]) && n[i] > 0) {
        bt <- binom.test(x = x[i], n = n[i], conf.level = conf_level)
        res[i, ] <- c(bt$estimate, bt$conf.int[1], bt$conf.int[2])
      }
    }
    ci_df <- as.data.frame(res)
    colnames(ci_df) <- c("PointEst", "Lower", "Upper")
    rownames(ci_df) <- NULL
    return(ci_df)
  }

  bconf <- function(x, y, data, conf_lev) {
    cc <- complete.cases(data[, c(x, y)])
    data_cc <- data[cc, ]
    y_num <- as.numeric(data_cc[, y])

    agr_sum <- aggregate(y_num, list(data_cc[, x]), FUN = "sum")
    agr_n <- aggregate(y_num, list(data_cc[, x]), FUN = "length")
    agr_df <- data.frame(x_lev = agr_sum[, 1], agr_sum = agr_sum[, 2], agr_n = agr_n[, 2])

    adf_alpha <- binci(x = agr_df[, 2], n = agr_df[, 3], alpha = 1 - conf_lev)
    adf_alpha <- data.frame(Group = agr_df$x_lev, adf_alpha)
    adf_all <- binci(x = sum(agr_df[, 2], na.rm = TRUE), n = sum(agr_df[, 3], na.rm = TRUE), alpha = 1 - conf_lev)

    rownames(adf_alpha) <- agr_df$x_lev
    alpha_o <- order(agr_df$x_lev, decreasing = TRUE)
    adf_alpha <- adf_alpha[alpha_o, , drop = FALSE]
    adf_o <- order(adf_alpha[, "PointEst"], decreasing = TRUE)
    adf_numeric <- adf_alpha[adf_o, , drop = FALSE]
    return(list(adf_alpha = adf_alpha, adf_numeric = adf_numeric, adf_all = adf_all))
  }

  #################
  # Exact Poisson #
  #################
  pconf <- function(x, y, data, conf_lev) {
    all_sum <- sum(data[, y], na.rm = TRUE)
    all_n <- length(na.omit(data[, y]))
    adf_all <- unlist(poisson.test(x = all_sum, T = all_n, conf.level = conf_lev)[c("estimate", "conf.int")])
    adf_all <- data.frame(matrix(adf_all, ncol = 3))
    colnames(adf_all) <- c("PointEst", "Lower", "Upper")

    agr_sum <- aggregate(data[, y], list(data[, x]), FUN = "sum", na.rm = TRUE)
    agr_n <- aggregate(data[, y], list(data[, x]), FUN = "length")
    agr_df <- data.frame(x_lev = agr_sum[, 1], agr_sum = agr_sum[, 2], agr_n = agr_n[, 2])

    adf_alpha <- matrix(ncol = 3, nrow = nrow(agr_df), byrow = TRUE)
    for (i in 1:nrow(agr_df)) {
      adf_alpha[i, ] <- unlist(poisson.test(x = agr_df[i, 2], T = agr_df[i, 3], conf.level = conf_lev)[c("estimate", "conf.int")])
    }
    adf_alpha <- data.frame(Group = agr_df$x_lev, adf_alpha)
    colnames(adf_alpha) <- c("Group", "PointEst", "Lower", "Upper")
    rownames(adf_alpha) <- agr_df$x_lev
    alpha_o <- order(agr_df$x_lev, decreasing = TRUE)
    adf_alpha <- adf_alpha[alpha_o, , drop = FALSE]
    adf_o <- order(adf_alpha[, "PointEst"], decreasing = TRUE)
    adf_numeric <- adf_alpha[adf_o, , drop = FALSE]
    return(list(adf_alpha = adf_alpha, adf_numeric = adf_numeric, adf_all = adf_all))
  }

  conf <- function(x, y, data, conf_lev, dist) {
    switch(dist,
           "t" = tconf(x, y, data, conf_lev),
           "b" = bconf(x, y, data, conf_lev),
           "p" = pconf(x, y, data, conf_lev)
    )
  }

  #######################################
  # Graphs for trajectories by time     #
  #######################################
  fbconf <- function(x, xlev = NULL, y, z, data, conf_lev, Increment = 1) {
    if (!is.null(xlev)) {
      data <- data[data[, x] %in% xlev, ]
    }
    cc <- complete.cases(data[, c(x, y, z)])
    data_cc <- data[cc, ]
    y_num <- as.numeric(data_cc[, y])

    if (Increment == 1) {
      agr_sum <- aggregate(y_num, list(data_cc[, x], data_cc[, z]), FUN = "sum")
      agr_n <- aggregate(y_num, list(data_cc[, x], data_cc[, z]), FUN = "length")
    } else {
      agr_sum <- aggregate(y_num, list(data_cc[, x], ceiling(data_cc[, z] / Increment)), FUN = "sum")
      agr_n <- aggregate(y_num, list(data_cc[, x], ceiling(data_cc[, z] / Increment)), FUN = "length")
    }
    agr_df <- data.frame(x_lev = agr_sum[, 1], z_lev = as.integer(c(agr_sum[, 2])), agr_sum = agr_sum[, 3], agr_n = agr_n[, 3])
    agr_df <- cbind(agr_df, binci(x = agr_df[, 3], n = agr_df[, 4], alpha = 1 - conf_lev))
    rownames(agr_df) <- 1:nrow(agr_df)
    return(agr_df)
  }

  ftconf <- function(x, xlev = NULL, y, z, data, conf_lev, Increment = 1, asis) {
    if (!is.null(xlev)) {
      data <- data[data[, x] %in% xlev, ]
    }
    if (Increment == 1) {
      agr_m <- aggregate(data[, y], list(data[, x], data[, z]), FUN = "mean", na.rm = TRUE)
      agr_sd <- aggregate(data[, y], list(data[, x], data[, z]), FUN = "sd", na.rm = TRUE)
      agr_n <- aggregate(data[, y], list(data[, x], data[, z]), FUN = "length")
    } else {
      agr_m <- aggregate(data[, y], list(data[, x], ceiling(data[, z] / Increment)), FUN = "mean", na.rm = TRUE)
      agr_sd <- aggregate(data[, y], list(data[, x], ceiling(data[, z] / Increment)), FUN = "sd", na.rm = TRUE)
      agr_n <- aggregate(data[, y], list(data[, x], ceiling(data[, z] / Increment)), FUN = "length")
    }
    agr_df <- data.frame(x_lev = agr_m[, 1], z_lev = as.integer(c(agr_m[, 2])), agr_m = agr_m[, 3], agr_sd = agr_sd[, 3], agr_n = agr_n[, 3])

    if (asis == TRUE) {
      MOE <- NA
      Lower <- agr_df$agr_m
      Upper <- agr_df$agr_m
    } else {
      MOE <- qt((conf_lev / 2) + 0.5, df = agr_df$agr_n - 1) * agr_df$agr_sd / sqrt(agr_df$agr_n)
      Lower <- agr_df$agr_m - MOE
      Upper <- agr_df$agr_m + MOE
    }
    adf_alpha <- data.frame(cbind(PointEst = agr_df$agr_m, Lower = Lower, Upper = Upper))
    agr_df <- cbind(agr_df, adf_alpha)
    return(agr_df)
  }

  fpconf <- function(x, xlev = NULL, y, z, data, conf_lev, Increment = 1) {
    if (!is.null(xlev)) {
      data <- data[data[, x] %in% xlev, ]
    }
    if (Increment == 1) {
      agr_sum <- aggregate(data[, y] ~ data[, x] + data[, z], FUN = "sum", na.rm = TRUE)
      agr_n <- aggregate(data[, y] ~ data[, x] + data[, z], FUN = "length")
    } else {
      agr_sum <- aggregate(data[, y] ~ data[, x] + ceiling(data[, z] / Increment), FUN = "sum", na.rm = TRUE)
      agr_n <- aggregate(data[, y] ~ data[, x] + ceiling(data[, z] / Increment), FUN = "length")
    }
    agr_df <- data.frame(x_lev = agr_sum[, 1], z_lev = as.integer(c(agr_sum[, 2])), agr_sum = agr_sum[, 3], agr_n = agr_n[, 3])

    adf_alpha <- matrix(ncol = 3, nrow = nrow(agr_df), byrow = TRUE)
    for (i in 1:nrow(agr_df)) {
      adf_alpha[i, ] <- unlist(poisson.test(x = agr_df[i, 3], T = agr_df[i, 4], conf.level = conf_lev)[c("estimate", "conf.int")])
    }
    adf_alpha <- data.frame(adf_alpha)
    colnames(adf_alpha) <- c("PointEst", "Lower", "Upper")
    agr_df <- cbind(agr_df, adf_alpha)
    return(agr_df)
  }

  fconf <- function(x, xlev = NULL, y, z, data, conf_lev, Increment = 1, dist) {
    switch(dist,
           "t" = ftconf(x, xlev, y, z, data, conf_lev, Increment, asis),
           "b" = fbconf(x, xlev, y, z, data, conf_lev, Increment),
           "p" = fpconf(x, xlev, y, z, data, conf_lev, Increment)
    )
  }

  ################################################################################
  # Function to get overall trend confidence intervals, no grouping               #
  ################################################################################
  ftotBconf <- function(y, z, data, conf_lev, Increment) {
    cc <- complete.cases(data[, c(y, z)])
    data_cc <- data[cc, ]
    y_num <- as.numeric(data_cc[, y])

    if (Increment == 1) {
      agr_sum <- aggregate(y_num, list(data_cc[, z]), FUN = "sum")
      agr_n <- aggregate(y_num, list(data_cc[, z]), FUN = "length")
    } else {
      agr_sum <- aggregate(y_num, list(ceiling(data_cc[, z] / Increment)), FUN = "sum")
      agr_n <- aggregate(y_num, list(ceiling(data_cc[, z] / Increment)), FUN = "length")
    }
    agr_df <- data.frame(z_lev = as.integer(c(agr_sum[, 1])), agr_sum = agr_sum[, 2], agr_n = agr_n[, 2])
    agr_df <- cbind(agr_df, binci(x = agr_df[, 2], n = agr_df[, 3], alpha = 1 - conf_lev))
    rownames(agr_df) <- 1:nrow(agr_df)
    return(agr_df)
  }

  ftotTconf <- function(y, z, data, conf_lev, Increment, asis) {
    if (Increment == 1) {
      agr_m <- aggregate(data[, y], list(data[, z]), FUN = "mean", na.rm = TRUE)
      agr_sd <- aggregate(data[, y], list(data[, z]), FUN = "sd", na.rm = TRUE)
      agr_n <- aggregate(data[, y], list(data[, z]), FUN = "length")
    } else {
      agr_m <- aggregate(data[, y], list(ceiling(data[, z] / Increment)), FUN = "mean", na.rm = TRUE)
      agr_sd <- aggregate(data[, y], list(ceiling(data[, z] / Increment)), FUN = "sd", na.rm = TRUE)
      agr_n <- aggregate(data[, y], list(ceiling(data[, z] / Increment)), FUN = "length")
    }
    agr_df <- data.frame(z_lev = as.integer(c(agr_m[, 1])), agr_m = agr_m[, 2], agr_sd = agr_sd[, 2], agr_n = agr_n[, 2])

    MOE <- qt((conf_lev / 2) + 0.5, df = agr_df$agr_n - 1) * agr_df$agr_sd / sqrt(agr_df$agr_n)
    Lower <- agr_df$agr_m - MOE
    Upper <- agr_df$agr_m + MOE
    adf_alpha <- data.frame(cbind(PointEst = agr_df$agr_m, Lower = Lower, Upper = Upper))
    agr_df <- cbind(agr_df, adf_alpha)
    return(agr_df)
  }

  ftotPconf <- function(y, z, data, conf_lev, Increment) {
    if (Increment == 1) {
      agr_sum <- aggregate(data[, y] ~ data[, z], FUN = "sum", na.rm = TRUE)
      agr_n <- aggregate(data[, y] ~ data[, z], FUN = "length")
    } else {
      agr_sum <- aggregate(data[, y] ~ ceiling(data[, z] / Increment), FUN = "sum", na.rm = TRUE)
      agr_n <- aggregate(data[, y] ~ ceiling(data[, z] / Increment), FUN = "length")
    }
    agr_df <- data.frame(z_lev = as.integer(c(agr_sum[, 1])), agr_sum = agr_sum[, 2], agr_n = agr_n[, 2])

    adf_alpha <- matrix(ncol = 3, nrow = nrow(agr_df), byrow = TRUE)
    for (i in 1:nrow(agr_df)) {
      adf_alpha[i, ] <- unlist(poisson.test(x = agr_df[i, 2], T = agr_df[i, 3], conf.level = conf_lev)[c("estimate", "conf.int")])
    }
    adf_alpha <- data.frame(adf_alpha)
    colnames(adf_alpha) <- c("PointEst", "Lower", "Upper")
    agr_df <- cbind(agr_df, adf_alpha)
    return(agr_df)
  }

  ftotconf <- function(y, z, data, conf_lev, Increment, dist) {
    switch(dist,
           "t" = ftotTconf(y, z, data, conf_lev, Increment, asis),
           "b" = ftotBconf(y, z, data, conf_lev, Increment),
           "p" = ftotPconf(y, z, data, conf_lev, Increment)
    )
  }

  if (!is.null(z)) {
    time_confint_all <- ftotconf(y = y, z = z, data = data, conf_lev = conf.int, Increment = Increment, dist = dist)
  } else {
    time_confint_all <- NULL
  }

  # Rolling time
  fncRollTime <- function(data, x, y, z, Increment, dist = "t", conf_lev = 0.95) {
    Time.Period.Length <- length(na.omit(unique(data[, z])))
    Increment.Length <- Time.Period.Length - (Increment - 1)
    Time.Period.Values <- na.omit(unique(data[, z]))
    oTPV <- order(Time.Period.Values)
    Time.Period.Values <- Time.Period.Values[oTPV]

    i <- 1
    Time.Periods <- list()
    while (i <= Increment.Length) {
      Time.Periods[[i]] <- Time.Period.Values[i:(i + (Increment - 1))]
      i <- i + 1
    }

    Time.Start.Label <- lapply(Time.Periods, `[[`, 1)
    Time.Stop.Label <- lapply(Time.Periods, `[[`, Increment)

    AggrY <- list()
    for (i in 1:length(Time.Periods)) {
      switch(dist,
             "t" = AggrY[[i]] <- tconf(x = x, y = y, data = data[data[, z] %in% Time.Periods[[i]], ], conf_lev = conf_lev),
             "b" = AggrY[[i]] <- bconf(x = x, y = y, data = data[data[, z] %in% Time.Periods[[i]], ], conf_lev = conf_lev),
             "p" = AggrY[[i]] <- pconf(x = x, y = y, data = data[data[, z] %in% Time.Periods[[i]], ], conf_lev = conf_lev)
      )
    }

    for (i in 1:length(AggrY)) {
      AggrY[[i]][[1]]$Rolling <- Increment
      AggrY[[i]][[2]]$Rolling <- Increment
      AggrY[[i]][[3]]$Rolling <- Increment
    }
    for (j in 1:length(Time.Periods)) {
      for (i in 1:3) {
        AggrY[[j]][[i]]$Start <- Time.Start.Label[[j]]
        AggrY[[j]][[i]]$Stop <- Time.Stop.Label[[j]]
      }
    }

    roll_alpha <- do.call(rbind.data.frame, lapply(AggrY, `[[`, 1))
    roll_all <- do.call(rbind.data.frame, lapply(AggrY, `[[`, 3))
    return(list("Rolling" = roll_alpha, "Rolling.All" = roll_all))
  }

  if (!is.null(rolling)) {
    roll_confint <- fncRollTime(data = data, x = x, y = y, z = z, Increment = rolling, dist = dist, conf_lev = conf.int)
  } else {
    roll_confint <- NULL
  }

  # Group level clustering ICC, MOR, Design effects
  fncIccMorDe <- function(x, y, data, dist = "t") {
    anova_model <- aov(data[, y] ~ data[, x])
    anova_results <- summary(anova_model)
    ms_bw <- anova_results[[1]]$"Mean Sq"[1]
    ms_wn <- anova_results[[1]]$"Mean Sq"[2]
    k <- length(na.omit(unique(data[, x])))
    kn <- mean(table(data[, x]))

    if (dist %in% c("t", "p")) {
      ICC <- (ms_bw - ms_wn) / (ms_bw + (kn - 1) * ms_wn)
    }
    if (dist == "b") {
      ICC <- ms_bw / (ms_bw + (3.14^2 / 3))
    }
    if (dist == "b") {
      MOR <- exp(sqrt(2 * ICC) * qnorm(0.75))
    } else {
      MOR <- NA
    }
    DE <- 1 + (kn - 1) * ICC
    return(c("Intraclass.Correlation.Coefficient" = ICC, "Median.Odds.Ratio" = MOR, "Dessign.Effect" = DE))
  }

  if (cluster == TRUE) {
    cluster_res <- fncIccMorDe(x = x, y = y, data = data, dist = dist)
  } else {
    cluster_res <- NULL
  }

  main_confint <- conf(x = x, y = y, data = data, conf_lev = conf.int, dist = dist)

  if (!is.null(z)) {
    time_confint <- fconf(x = x, xlev = NULL, y = y, z = z, data, conf_lev = conf.int, Increment = Increment, dist = dist)
  } else {
    time_confint <- NULL
  }

  #####################
  ## Empirical Bayes ##
  #####################
  eb_est_lev2 <- function(x, y, data, dist = c("auto", "b", "t"), conf.int = 0.95, REML = TRUE) {
    dist <- match.arg(dist)

    # 1. Clean missing values
    clean_data <- data[!is.na(data[[x]]) & !is.na(data[[y]]), ]
    y <- clean_data[[y]]
    grp <- as.character(clean_data[[x]])

    # 2. Auto-detect outcome dist
    if (dist == "auto") {
      unique_vals <- unique(y)
      if (is.logical(y) || (is.numeric(y) && all(unique_vals %in% c(0, 1)))) {
        dist <- "b"
      } else if (is.numeric(y)) {
        dist <- "t"
      } else {
        stop("Outcome column must be numeric or logical (0/1 or TRUE/FALSE for binary).")
      }
    }

    if (dist == "b") {
      y <- as.numeric(y)
      if (!all(y %in% c(0, 1))) {
        stop("Binary outcome values must be 0/1 or TRUE/FALSE.")
      }
    }

    # 3. Aggregate flat file (1 row per case) to facility level
    n_vec <- as.numeric(tapply(y, grp, length))
    obs_vec <- as.numeric(tapply(y, grp, mean))
    grp_names <- names(tapply(y, grp, length))
    k <- length(grp_names)
    z <- qnorm(1 - (1 - conf.int) / 2)

    if (dist == "t") {
      if (k < 2 || sum(n_vec - 1) <= 0) {
        warning("Empirical Bayes (dist='t') requires at least 2 groups and repeated observations within groups; returning unshrunk group means with NA intervals.")
        out <- data.frame(
          group = grp_names,
          n = n_vec,
          obs_mean = obs_vec,
          R = rep(NA_real_, k),
          eb_mean = obs_vec,
          eb_lower = rep(NA_real_, k),
          eb_upper = rep(NA_real_, k),
          stringsAsFactors = FALSE
        )
        names(out)[1] <- x
        return(out)
      }

      within_sd <- as.numeric(tapply(y, grp, sd))
      within_sd[is.na(within_sd)] <- 0
      sigma_sq <- sum((n_vec - 1) * (within_sd^2)) / sum(n_vec - 1)
      if (!is.finite(sigma_sq) || sigma_sq <= 0) {
        sigma_sq <- 1e-12
      }
      within_var <- sigma_sq / n_vec

      neg_loglik <- function(log_tau_sq) {
        tau_sq <- exp(log_tau_sq)
        v_i <- tau_sq + within_var
        w_i <- 1 / v_i
        mu_hat <- sum(w_i * obs_vec) / sum(w_i)
        ll <- -0.5 * sum(log(v_i) + ((obs_vec - mu_hat)^2) / v_i)
        if (REML) {
          ll <- ll - 0.5 * log(sum(w_i))
        }
        return(-ll)
      }

      opt <- optimize(neg_loglik, interval = c(-20, 20))
      tau_sq <- if (opt$minimum <= -19.9) 0 else exp(opt$minimum)

      if (tau_sq == 0) {
        warning("Estimated between-group variance (tau^2) is 0; all Empirical Bayes estimates shrink completely to the grand mean.")
      }

      w_i <- 1 / (tau_sq + within_var)
      peer_mean <- sum(w_i * obs_vec) / sum(w_i)

      R_vec <- tau_sq / (tau_sq + within_var)
      eb_est <- (R_vec * obs_vec) + ((1 - R_vec) * peer_mean)
      post_var <- (R_vec * within_var) + ((1 - R_vec)^2 / sum(w_i))
      post_se <- sqrt(post_var)

      out <- data.frame(
        group = grp_names,
        n = n_vec,
        obs_mean = obs_vec,
        R = R_vec,
        eb_mean = eb_est,
        eb_lower = eb_est - (z * post_se),
        eb_upper = eb_est + (z * post_se),
        stringsAsFactors = FALSE
      )
    } else {
      # Binary outcome: Stabilized Laplace-approximated Binomial-Normal on logit scale
      y_sum <- as.numeric(tapply(y, grp, sum))
      tot_events <- sum(y_sum)
      tot_n <- sum(n_vec)

      # Guard against degenerate binary datasets (k < 2 or all 0s / all 1s)
      if (k < 2 || tot_n <= 0 || tot_events == 0 || tot_events == tot_n) {
        warning("Empirical Bayes (dist='b') requires at least 2 groups and variation in binary outcomes (not all 0s or all 1s); returning unshrunk proportions with NA intervals.")
        out <- data.frame(
          group = grp_names,
          n = n_vec,
          obs_mean = obs_vec,
          R = rep(NA_real_, k),
          eb_mean = obs_vec,
          eb_lower = rep(NA_real_, k),
          eb_upper = rep(NA_real_, k),
          stringsAsFactors = FALSE
        )
        names(out)[1] <- x
        return(out)
      }

      solve_modes <- function(mu, tau_sq) {
        if (tau_sq <= 1e-12) return(rep(mu, k))
        eta <- rep(pmin(pmax(mu, -12), 12), k)
        for (iter in 1:30) {
          p <- plogis(eta)
          w <- pmax(n_vec * p * (1 - p), 1e-12)
          grad <- (y_sum - n_vec * p) - (eta - mu) / tau_sq
          hess <- w + 1 / tau_sq
          step <- pmin(pmax(grad / hess, -2), 2)
          eta <- pmin(pmax(eta + step, -15), 15)
          if (max(abs(step)) < 1e-8) break
        }
        return(eta)
      }

      neg_laplace_ll <- function(par) {
        mu <- par[1]
        tau_sq <- exp(par[2])
        eta <- solve_modes(mu, tau_sq)
        p <- pmin(pmax(plogis(eta), 1e-12), 1 - 1e-12)
        w <- n_vec * p * (1 - p)
        log_lik_data <- sum(dbinom(y_sum, size = n_vec, prob = p, log = TRUE))
        log_prior <- -0.5 * sum(log(tau_sq) + ((eta - mu)^2) / tau_sq)
        log_det_hess <- -0.5 * sum(log(w + 1 / tau_sq))
        val <- -(log_lik_data + log_prior + log_det_hess)
        if (!is.finite(val)) return(1e10)
        return(val)
      }

      init_mu <- qlogis(min(max(tot_events / tot_n, 1e-4), 1 - 1e-4))
      opt <- optim(c(init_mu, 0), neg_laplace_ll, method = "L-BFGS-B", lower = c(-12, -15), upper = c(12, 10))
      mu_hat <- opt$par[1]
      tau_sq <- if (opt$par[2] <= -14.9) 0 else exp(opt$par[2])

      if (tau_sq == 0) {
        warning("Estimated between-group variance (tau^2) is 0; all Empirical Bayes estimates shrink completely to the grand mean.")
      }

      eta_hat <- solve_modes(mu_hat, tau_sq)
      eb_est <- plogis(eta_hat)
      within_var_logit <- 1 / pmax(n_vec * eb_est * (1 - eb_est), 1e-12)
      R_vec <- tau_sq / (tau_sq + within_var_logit)

      # Include intercept uncertainty so intervals do not collapse to 0 width when tau_sq == 0
      w_logit <- 1 / (tau_sq + within_var_logit)
      post_var_logit <- (R_vec * within_var_logit) + ((1 - R_vec)^2 / sum(w_logit))
      post_se_logit <- sqrt(post_var_logit)

      out <- data.frame(
        group = grp_names,
        n = n_vec,
        obs_mean = obs_vec,
        R = R_vec,
        eb_mean = eb_est,
        eb_lower = plogis(eta_hat - (z * post_se_logit)),
        eb_upper = plogis(eta_hat + (z * post_se_logit)),
        stringsAsFactors = FALSE
      )
    }

    names(out)[1] <- x
    return(out)
  }

  ## Run empirical Bayes function ##
  eb_alpha <- NULL
  eb_numeric <- NULL
  if (all(!c(asis, quarts)) && dist %in% c("b", "t")) {
    eb_data <- eb_est_lev2(x = x, y = y, data = data, dist = dist, conf.int = conf.int, REML = TRUE)
    eb_alpha <- data.frame(
      Group = eb_data[, 1],
      Observed = eb_data$obs_mean,
      PointEst = eb_data$eb_mean,
      Lower = eb_data$eb_lower,
      Upper = eb_data$eb_upper
    )
    rownames(eb_alpha) <- eb_data[, 1]
    eb_o <- order(eb_data[, 1], decreasing = TRUE)
    eb_alpha <- eb_alpha[eb_o, , drop = FALSE]
    eb_o <- order(eb_alpha[, "PointEst"], decreasing = TRUE)
    eb_numeric <- eb_alpha[eb_o, , drop = FALSE]
  } else {
    eb_data <- NULL
    eb_alpha <- NULL
    eb_numeric <- NULL
  }

  #################
  ## return list ##
  #################
  xyz <- list(
    Group.CI = main_confint,
    Time.CI = list(Group = time_confint, All = time_confint_all),
    Roll.CI = roll_confint,
    EB.CI = list(EB.Alpha = eb_alpha, EB.Numeric = eb_numeric),
    Clustering = cluster_res,
    Quartiles = Quartiles,
    Variables = c(x = x, y = y, z = z),
    CI = conf.int
  )
  class(xyz) <- c("group", "ham", "list")
  return(xyz)
}



